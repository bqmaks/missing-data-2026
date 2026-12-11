// Проверка верстки слайдов в браузере (D105): снимки и поиск переполнений при 1600 × 900.
// Нужны: собранный _site/, локальный HTTP-сервер и Chromium с портом отладки, например
//   python3 -m http.server 8765 --bind 127.0.0.1 --directory _site
//   chromium-browser --headless=new --remote-debugging-port=9223 \
//     --user-data-dir=$HOME/snap/chromium/common/md-check-profile --hide-scrollbars about:blank
// Показ (все фрагменты раскрыты, по снимку на экран):
//   node scripts/check_slides.mjs 9223 http://127.0.0.1:8765/index.html OUTDIR [id ...]
// Печать (?print-pdf без создания PDF; снимки страниц в масштабе 0.5):
//   node scripts/check_slides.mjs 9223 http://127.0.0.1:8765/index.html OUTDIR --print [id ...]
// Без списка id проверяются все экраны. Выводится строка на экран (низ и правый край содержимого,
// ошибки MathJax) и в конце сводка: низ > 850 px (колонтитул начинается на 856 px), правый край
// > 1600 px, ошибки MathJax, ошибки JS и загрузки. Низ считается по рамкам всех видимых элементов:
// у старых слайдов с рисунками рамки блоков доходят до 865–869 px при видимом содержимом выше
// колонтитула – смотреть снимок. Ошибки MathJax в режиме печати плавающие (D105): повторить прогон.
// OUTDIR – вне репозитория (временная папка сессии; snap-Chromium сам туда не пишет, пишет Node).
// Node 24: fetch и WebSocket встроены, зависимостей нет.
import { mkdirSync, writeFileSync } from 'node:fs';

const args = process.argv.slice(2);
const [port, base, out] = args;
const print = args.includes('--print');
const only = args.slice(3).filter((a) => a !== '--print');
const sleep = (ms) => new Promise((r) => setTimeout(r, ms));
mkdirSync(out, { recursive: true });

const list = await (await fetch(`http://127.0.0.1:${port}/json/list`)).json();
const ws = new WebSocket(list.find((t) => t.type === 'page').webSocketDebuggerUrl);
await new Promise((r, j) => { ws.onopen = r; ws.onerror = j; });
let id = 0;
const pending = new Map();
const problems = [];
ws.onmessage = (ev) => {
  const m = JSON.parse(ev.data);
  if (m.id && pending.has(m.id)) {
    const p = pending.get(m.id); pending.delete(m.id);
    m.error ? p.reject(new Error(JSON.stringify(m.error))) : p.resolve(m.result);
  } else if (m.method === 'Runtime.exceptionThrown') {
    problems.push('exception: ' + (m.params.exceptionDetails.exception?.description ?? m.params.exceptionDetails.text));
  } else if (m.method === 'Log.entryAdded' && m.params.entry.level === 'error' && !/favicon\.ico/.test(m.params.entry.url ?? '')) {
    problems.push('log: ' + m.params.entry.text + ' ' + (m.params.entry.url ?? ''));
  }
};
ws.onclose = () => { for (const p of pending.values()) p.reject(new Error('CDP closed')); };
const send = (method, params = {}) => new Promise((resolve, reject) => {
  const n = ++id; pending.set(n, { resolve, reject }); ws.send(JSON.stringify({ id: n, method, params }));
});
const ev = async (expression) =>
  (await send('Runtime.evaluate', { expression, awaitPromise: true, returnByValue: true })).result.value;
const mathjaxIdle = `new Promise(r => { if (window.MathJax && MathJax.Hub) MathJax.Hub.Queue(() => r(1)); else r(0); })`;

await send('Runtime.enable'); await send('Log.enable'); await send('Network.enable');
await send('Network.setCacheDisabled', { cacheDisabled: true });   // иначе после пересборки старый CSS
await send('Emulation.setDeviceMetricsOverride', { width: 1600, height: 900, deviceScaleFactor: 1, mobile: false });

const flagged = [];
const flag = (label, r) => {
  const f = [];
  if (r.maxB > 850) f.push(`низ ${r.maxB}`);
  if (r.maxR > 1600) f.push(`правый край ${r.maxR}`);
  if (r.errs) f.push(`MathJax ${r.errs}`);
  if (f.length) flagged.push(`${label}: ${f.join('; ')}`);
};

if (!print) {
  await send('Page.navigate', { url: base });
  await sleep(4000);
  const ids = only.length ? only : await ev(`Reveal.getSlides().map(s => s.id)`);
  for (const sid of ids) {
    await ev(`(() => { const i = Reveal.getIndices(document.getElementById(${JSON.stringify(sid)})); Reveal.slide(i.h, i.v, -1); })()`);
    await sleep(500);
    await ev(`(async () => { let k = 0; while (Reveal.nextFragment() && k < 60) { k++; await new Promise(r => setTimeout(r, 60)); } })()`);
    await ev(mathjaxIdle);
    await sleep(800);
    const r = await ev(`(() => {
      const s = Reveal.getCurrentSlide();
      const errs = s.querySelectorAll('.MathJax_Error, merror').length;
      let maxB = 0, maxR = 0, worst = '';
      for (const el of s.querySelectorAll('*')) {
        if (el.closest('aside.notes, .notes')) continue;
        const cs = getComputedStyle(el);
        if (cs.display === 'none' || cs.visibility === 'hidden' || cs.opacity === '0') continue;
        const b = el.getBoundingClientRect();
        if (!b.width || !b.height) continue;
        if (b.bottom > maxB) { maxB = b.bottom; worst = el.tagName + '.' + (el.className?.baseVal ?? el.className); }
        maxR = Math.max(maxR, b.right);
      }
      return { n: Reveal.getIndices().h + 1, errs, maxB: Math.round(maxB), maxR: Math.round(maxR), worst: String(worst).slice(0, 50) };
    })()`);
    console.log(`${r.n} ${sid}: низ ${r.maxB}, правый край ${r.maxR}, MathJax ${r.errs} (${r.worst})`);
    flag(`${r.n} ${sid}`, r);
    const shot = await send('Page.captureScreenshot', { format: 'png' });
    writeFileSync(`${out}/${String(r.n).padStart(2, '0')}-${sid}.png`, Buffer.from(shot.data, 'base64'));
  }
} else {
  await send('Page.navigate', { url: base + (base.includes('?') ? '&' : '?') + 'print-pdf' });
  let last = -1, stable = 0;   // ждем раскладку страниц, MathJax, изображения и шрифты (как print_pdf.mjs)
  for (let i = 0; i < 240 && stable < 4; i++) {
    await sleep(500);
    const st = await ev(`(async () => ({ pages: document.querySelectorAll('.pdf-page').length,
      imgs: [...document.images].filter(im => !im.complete).length, mj: await ${mathjaxIdle},
      fonts: document.fonts ? document.fonts.status : 'loaded', ready: document.readyState }))()`).catch(() => null);
    if (st && st.pages > 0 && st.imgs === 0 && st.fonts === 'loaded' && st.ready === 'complete') {
      stable = st.pages === last ? stable + 1 : 0; last = st.pages;
    }
  }
  await sleep(1500);
  const pages = await ev(`[...document.querySelectorAll('.pdf-page')].map((p, i) => {
    const r = p.getBoundingClientRect();
    return { n: i + 1, id: p.querySelector('section')?.id ?? '', y: r.top + scrollY, over: p.scrollHeight > p.clientHeight + 1,
             errs: p.querySelectorAll('.MathJax_Error, merror').length };
  })`);
  const live = await ev(`[...document.querySelectorAll('.widget-live')].filter(e => e.offsetParent).length`);
  console.log(`страниц ${pages.length}; видимых живых виджетов ${live}`);
  for (const p of pages) {
    if (p.over) flagged.push(`${p.n} ${p.id}: переполнение страницы`);
    if (p.errs) flagged.push(`${p.n} ${p.id}: MathJax ${p.errs}`);
    if (only.length && !only.includes(p.id)) continue;
    const shot = await send('Page.captureScreenshot', { format: 'png', captureBeyondViewport: true,
      clip: { x: 0, y: p.y, width: 1600, height: 900, scale: 0.5 } });
    writeFileSync(`${out}/p${String(p.n).padStart(2, '0')}-${p.id}.png`, Buffer.from(shot.data, 'base64'));
  }
}

console.log(flagged.length ? 'ВНИМАНИЕ:\n' + flagged.join('\n') : 'Замечаний нет.');
if (problems.length) console.log('Ошибки страницы:\n' + problems.join('\n'));
ws.close();
