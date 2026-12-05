// Печать презентации в PDF (D102): режим reveal.js ?print-pdf, Chrome DevTools Protocol.
// Нужны: собранный _site/, локальный HTTP-сервер и Chromium с портом отладки, например
//   python3 -m http.server 8765 --bind 127.0.0.1 --directory _site
//   chromium-browser --headless=new --remote-debugging-port=9223 \
//     --user-data-dir=$HOME/snap/chromium/common/md-pdf-profile about:blank
//   node scripts/print_pdf.mjs 9223 "http://127.0.0.1:8765/index.html?print-pdf" _site/missing-data-2026.pdf
// Скрипт ждет раскладку PDF, MathJax, изображения и шрифты, печатает с размером страницы
// из CSS (1600 × 900) и выводит число страниц, ошибки MathJax/JS и переполнения слайдов.
// Node 24: fetch и WebSocket встроены, зависимостей нет.
import { writeFileSync } from 'node:fs';

const [port, url, out] = process.argv.slice(2);
const sleep = (ms) => new Promise((r) => setTimeout(r, ms));

const list = await (await fetch(`http://127.0.0.1:${port}/json/list`)).json();
const page = list.find((t) => t.type === 'page');
const ws = new WebSocket(page.webSocketDebuggerUrl);
await new Promise((r, j) => { ws.onopen = r; ws.onerror = j; });

let id = 0;
const pending = new Map();
const problems = [];
ws.onmessage = (ev) => {
  const msg = JSON.parse(ev.data);
  if (msg.id && pending.has(msg.id)) {
    const { resolve, reject } = pending.get(msg.id);
    pending.delete(msg.id);
    msg.error ? reject(new Error(JSON.stringify(msg.error))) : resolve(msg.result);
  } else if (msg.method === 'Runtime.exceptionThrown') {
    problems.push('exception: ' + msg.params.exceptionDetails.text + ' ' +
      (msg.params.exceptionDetails.exception?.description ?? ''));
  } else if (msg.method === 'Log.entryAdded' && msg.params.entry.level === 'error') {
    problems.push('log: ' + msg.params.entry.text + ' ' + (msg.params.entry.url ?? ''));
  } else if (msg.method === 'Runtime.consoleAPICalled' && msg.params.type === 'error') {
    problems.push('console: ' + msg.params.args.map((a) => a.value ?? a.description).join(' '));
  }
};
const send = (method, params = {}) => new Promise((resolve, reject) => {
  const n = ++id;
  pending.set(n, { resolve, reject });
  ws.send(JSON.stringify({ id: n, method, params }));
});
const evaluate = async (expression) =>
  (await send('Runtime.evaluate', { expression, returnByValue: true, awaitPromise: true })).result.value;

await send('Page.enable'); await send('Network.enable'); await send('Network.setCacheDisabled', { cacheDisabled: true });
await send('Runtime.enable');
await send('Log.enable');
await send('Emulation.setDeviceMetricsOverride', { width: 1600, height: 900, deviceScaleFactor: 1, mobile: false });
await send('Page.navigate', { url });

// Wait for reveal PDF layout, MathJax typesetting, images and fonts.
let last = -1, stable = 0;
for (let i = 0; i < 240; i++) {
  await sleep(500);
  const state = await evaluate(`(async () => {
    const pages = document.querySelectorAll('.pdf-page').length;
    const imgs = [...document.images].filter((im) => !im.complete).length;
    const mj = window.MathJax && MathJax.Hub ? await new Promise((r) => MathJax.Hub.Queue(() => r(true))) : true;
    const fonts = document.fonts ? document.fonts.status : 'loaded';
    return { pages, imgs, mj, fonts, ready: document.readyState };
  })()`).catch(() => null);
  if (!state) continue;
  if (state.pages > 0 && state.imgs === 0 && state.mj && state.fonts === 'loaded' && state.ready === 'complete') {
    stable = state.pages === last ? stable + 1 : 0;
    last = state.pages;
    if (stable >= 4) break;
  }
}
await sleep(1500);

const info = await evaluate(`(() => {
  const pages = [...document.querySelectorAll('.pdf-page')];
  const mjErr = document.querySelectorAll('.MathJax_Error, merror').length;
  const over = pages.map((p, i) => ({ i: i + 1, id: p.querySelector('section')?.id ?? '', h: p.scrollHeight, H: p.clientHeight }))
    .filter((p) => p.h > p.H + 1);
  return { pages: pages.length, ids: pages.map((p) => p.querySelector('section')?.id ?? ''), mjErr, over,
           liveVisible: [...document.querySelectorAll('.widget-live')].filter((e) => e.offsetParent).length };
})()`);

const pdf = await send('Page.printToPDF', {
  printBackground: true,
  preferCSSPageSize: true,
  displayHeaderFooter: false,
  marginTop: 0, marginBottom: 0, marginLeft: 0, marginRight: 0,
  transferMode: 'ReturnAsBase64',
});
writeFileSync(out, Buffer.from(pdf.data, 'base64'));
console.log(JSON.stringify({ ...info, problems }, null, 1));
ws.close();
