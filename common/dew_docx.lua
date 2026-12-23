-- Word only: match headings and captions to the DEW technical report template.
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

function Table(t) return fix_caption(t) end
function Figure(f) return fix_caption(f) end
function Image(im) im.caption = fix_label(im.caption); return im end
