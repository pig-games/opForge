-- Keep repository links portable in distributed copies of the reference PDF.
-- The Markdown continues to use checkout-relative paths.
local ref = os.getenv("MANUAL_GITHUB_REF") or "main"

function Link(link)
  local target = link.target
  if target:match("^#") or target:match("^%a[%w+.-]*:") or target:match("^//") then
    return nil
  end

  local path, anchor = target:match("^([^#]*)(.*)$")
  if path == "" then return nil end
  local parts = { "documentation" }
  for part in path:gmatch("[^/]+") do
    if part == ".." then
      if #parts == 0 then return nil end
      table.remove(parts)
    elseif part ~= "." then
      table.insert(parts, part)
    end
  end
  local kind = path:match("/$") and "tree" or "blob"
  link.target = "https://github.com/pig-games/opForge/" .. kind .. "/" .. ref ..
                "/" .. table.concat(parts, "/") .. anchor
  return link
end

-- Inline code may occur in narrow table cells. Permit line breaks without
-- changing the displayed source or identifiers in the Markdown edition.
function Code(code)
  if FORMAT ~= "latex" then return nil end
  local escaped = { ['\\']='\\textbackslash{}', ['{']='\\{', ['}']='\\}',
    ['$']='\\$', ['&']='\\&', ['#']='\\#', ['%']='\\%', ['_']='\\_',
    ['^']='\\textasciicircum{}', ['~']='\\textasciitilde{}' }
  local chars = {}
  for _, point in utf8.codes(code.text) do
    local char = utf8.char(point)
    table.insert(chars, escaped[char] or char)
  end
  return pandoc.RawInline('latex', '\\texttt{' .. table.concat(chars, '\\allowbreak{}') .. '}')
end

function CodeBlock(block)
  if FORMAT ~= "latex" then return nil end
  return pandoc.RawBlock('latex', '\\begin{Verbatim}[breaklines=true,breakanywhere=true,fontsize=\\small]\n' .. block.text .. '\n\\end{Verbatim}')
end

-- Give GFM tables bounded paragraph columns instead of unbounded natural
-- widths, which can run off the printable page in the LaTeX writer.
function Table(tbl)
  if FORMAT ~= 'latex' then return nil end
  local count = #tbl.colspecs
  for i = 1, count do
    tbl.colspecs[i] = { tbl.colspecs[i][1], 1 / count }
  end
  return tbl
end
