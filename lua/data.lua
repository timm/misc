--  ____                 __
-- /\  _`\              /\ \__
-- \ \ \/\ \     __     \ \ ,_\     __
--  \ \ \ \ \  /'__`\    \ \ \/   /'__`\
--   \ \ \_\ \/\ \L\.\_   \ \ \_ /\ \L\.\_
--    \ \____/\ \__/.\_\   \ \__\\ \__/.\_\
--     \/___/  \/__/\/_/    \/__/ \/__/\/_/
--

local Data = {}

local lib   = require"lib"
local atoms,big   = lib.atoms, lib.big
local max,min,new,push = math.max, math.min, lib.new, lib.push

function Data.new(i)
  return new(Data,{is=Data, rows={}, names={}, hi={}, lo={}, x={}, y={}}) end

-- adassa
function Data.clone(i,rows,    d)
  d = Data.new(i)
  d.add(d, i.names)
  for t in pairs(rows or {}) do i.add(i, t) end
  return d end

function Data.read(i,file,    n,src,s)
  n,src = 0,io.input(file)
  while true do
    s = io.read()
    if s then n=n+1; i.add(i, atoms(s)) else io.close(src); return i end end end

function Data.add(i,t)
  if #i.names==0 then i.top(i, t) else i.data(i, t) end
  return i end

function Data.top(i,t)
  i.names = t
  for c,s in pairs(t) do
    if s:find"^[A-Z]" then i.lo[c], i.hi[c] = big, -big end
    if not s:find"X$" then
      if s:find"[+-]$"
      then i.y[c] = s:find"-$" and 0 or 1
      else i.x[c] = c end end end end

function Data.data(i,t)
  push(i.rows, t)
  for c,x in pairs(t) do
    if x ~= "?" and i.hi[c] then
      i.lo[c] = min(x, i.lo[c])
      i.hi[c] = max(x, i.hi[c]) end end end

return Data
