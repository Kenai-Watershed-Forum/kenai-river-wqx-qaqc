-- docx only: (1) drop Quarto's title block; index.qmd builds the cover page, photo page and
-- table of contents itself, in that order. (2) Quarto hoists the first heading (Preface) above that
-- front matter, so move it to just after the TOC page break.
function Meta(m)
  if FORMAT:match("docx") then
    m.title = nil
    m.subtitle = nil
    m.author = nil
    m.date = nil
  end
  return m
end

function Pandoc(doc)
  if not FORMAT:match("docx") then return nil end
  local h, toc
  for i, b in ipairs(doc.blocks) do
    if not h and b.t == "Header" and b.level == 1 and b.identifier == "preface" then h = i end
    if not toc and b.t == "RawBlock" and b.text:find("TOC \\o", 1, true) then toc = i end
  end
  if h and toc and h < toc then
    local header = table.remove(doc.blocks, h)
    -- the header was above the TOC, so after removal the TOC block is at toc - 1; insert right after it
    table.insert(doc.blocks, toc, header)
    return doc
  end
end
