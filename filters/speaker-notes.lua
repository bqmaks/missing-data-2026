-- Заметки докладчика (::: {.notes}) в сборку не попадают, пока в метаданных
-- speaker-notes не равно true (D140). Исходник index.qmd заметки сохраняет.
-- Вернуть заметки: speaker-notes: true в _quarto.yml или сборка с профилем
--   quarto preview index.qmd --to material-revealjs --profile notes

local keep = false

local function read_flag(meta)
  keep = meta["speaker-notes"] == true
  return nil
end

local function drop_notes(el)
  if not keep and el.classes:includes("notes") then
    return {}
  end
  return nil
end

return {
  { Meta = read_flag },
  { Div = drop_notes },
}
