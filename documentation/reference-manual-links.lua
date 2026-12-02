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
