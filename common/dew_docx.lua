-- Word only: match headings, captions and table widths to the DEW technical report template.
if not FORMAT:match("docx") then return {} end

-- "# Title {-}" gets the unnumbered style; "## Title {.appendix}" gets A., B., ...
function Header(h)
  local style
  if h.classes:includes("appendix") then style = "Appendix heading"
  elseif h.level == 1 and h.classes:includes("unnumbered") then style = "Heading 1 no number" end
  if style then
    return pandoc.Div({pandoc.Para(h.content)}, pandoc.Attr(h.identifier, {}, {["custom-style"] = style}))
  end
end

-- "Figure 2.1: Caption" becomes "Figure 2.1. Caption"
local function fix_label(inlines)
  for i, el in ipairs(inlines) do
    if i > 4 then break end
    if el.t == "Str" and el.text:match("^%d[%d%.]*:$") then
      el.text = el.text:gsub(":$", ".")
      break
    elseif el.t == "Str" and el.text:match("^[FT]%a+\u{a0}%d[%d%.]*:$") then
      el.text = el.text:gsub(":$", ".")
      break
    end
  end
  return inlines
end

local function fix_caption(el)
  for _, b in ipairs(el.caption.long) do
    if b.content then b.content = fix_label(b.content) end
  end
  return el
end

-- Full-width tables with columns sized to their contents, so words do not split
local function fit_columns(t)
  local n, longest_word, longest_cell = #t.colspecs, {}, {}
  for j = 1, n do longest_word[j], longest_cell[j] = 1, 1 end

  local function measure(rows, scale)
    for _, row in ipairs(rows) do
      if #row.cells ~= n then return false end -- merged cells: leave alone
      for j, cell in ipairs(row.cells) do
        local text = pandoc.utils.stringify(cell.contents)
        longest_cell[j] = math.max(longest_cell[j], scale * (utf8.len(text) or #text))
        for word in text:gmatch("%S+") do
          longest_word[j] = math.max(longest_word[j], scale * (utf8.len(word) or #word))
        end
      end
    end
    return true
  end

  if not measure(t.head.rows, 1.15) then return t end -- header is bold, so wider
  for _, body in ipairs(t.bodies) do
    if not measure(body.body, 1) then return t end
  end

  -- each column gets its longest word, then a share of the space left (about
  -- 90 characters fit across the page)
  local used, wanted = 0, 0
  for j = 1, n do
    used = used + longest_word[j] + 3
    wanted = wanted + longest_cell[j] - longest_word[j]
  end
  local spare = math.max(90 - used, 0)
  local widths, total = {}, 0
  for j = 1, n do
    local share = wanted > 0 and spare * (longest_cell[j] - longest_word[j]) / wanted or 0
    -- never more than the cell needs
    widths[j] = longest_word[j] + 3 + math.min(share, longest_cell[j] - longest_word[j])
    total = total + widths[j]
  end
  for j = 1, n do t.colspecs[j] = {t.colspecs[j][1], widths[j] / total} end
  return t
end

function Table(t) return fit_columns(fix_caption(t)) end
function Figure(f) return fix_caption(f) end
function Image(im) im.caption = fix_label(im.caption); return im end

-- captions of gt tables, written by common/gt_word.R
function Div(d)
  if d.attributes["custom-style"] == "Table caption" then
    for _, b in ipairs(d.content) do
      if b.content then b.content = fix_label(b.content) end
    end
    return d
  end
end
