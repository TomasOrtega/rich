-- A small module
local M = {}

function M.greet(name)
  local s = string.format("Hello, %s!", name)
  print(s:upper(), #name, math.floor(3.7), mylib.helper(1))
  return s
end

for i, v in ipairs({1, 2, 3}) do
  table.insert(M, v * 2) -- double
end
--[[ long
comment ]]
return setmetatable(M, { __index = os.getenv("HOME") and coroutine.wrap(print) })
