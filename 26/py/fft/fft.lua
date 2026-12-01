-- fft.lua: fft.py's core, ported line for line, to time it in LuaJIT.
-- Same bins, same tree, same fan, same choice of FFT as fft.py.
-- usage: luajit fft.lua file.csv NTRAIN BINS SCORE [DEPTH [LEAF]]
--   file.csv  x columns then one goal column (the last). Names say
--             the type: upper case first letter = numeric.
--   NTRAIN    the first NTRAIN data rows train; the rest are tested
--   BINS      values a column may be cut on; 0 = every value
--   SCORE     "mixed" (regression) or "lucky" (optimization)
-- Prints its guess for every test row, then "secs" and the CPU seconds
-- to bin, fit and predict.
-- (c) 2026 Tim Menzies <timm@ieee.org>, MIT license
local BIG, NONE = 1e32, {}          -- NONE: the bin of "above every border"
local the = {bins = 16, depth = 5, leaf = 3}

-- ---- tbl ---------------------------------------------------------------
local function csv(file)
  local rows = {}
  for line in io.lines(file) do
    if line:find("%S") then
      local row = {}
      for cell in (line .. ","):gmatch("(.-),") do
        cell = cell:match("^%s*(.-)%s*$")
        row[#row + 1] = tonumber(cell) or cell end
      rows[#rows + 1] = row end end
  return rows end

local function known(rows, at)     -- one column's values, without unknowns
  local out = {}
  for _, row in ipairs(rows) do
    if row[at] ~= "?" then out[#out + 1] = row[at] end end
  return out end

-- ---- bins --------------------------------------------------------------
local function borders(nums)       -- where each equal-sized chunk ends
  local seen, out = {}, {}
  table.sort(nums)
  local n = the.bins > 0 and the.bins or #nums
  for j = 1, n - 1 do
    local v = nums[math.floor(#nums * j / n) + 1]
    if not seen[v] then seen[v] = true; out[#out + 1] = v end end
  table.sort(out)
  return out end

local function commonest(syms)     -- most frequent first; ties: first seen
  local count, first, out = {}, {}, {}
  for j, s in ipairs(syms) do
    if not count[s] then count[s], first[s] = 0, j; out[#out + 1] = s end
    count[s] = count[s] + 1 end
  table.sort(out, function(a, b)
    if count[a] ~= count[b] then return count[a] > count[b] end
    return first[a] < first[b] end)
  for j = #out, (the.bins > 0 and the.bins or #out) + 1, -1 do out[j] = nil end
  return out end

local function binOf(tbl, at, v)   -- the cut value that v falls under
  if v == "?" or not tbl.isnum[at] then return v end
  for _, border in ipairs(tbl.bins[at]) do
    if border >= v then return border end end
  return NONE end

local function bins(tbl, rows)     -- once, before any tree is grown
  tbl.bins = {}
  for _, at in ipairs(tbl.x) do
    local cuts = tbl.isnum[at] and borders or commonest
    tbl.bins[at] = cuts(known(rows, at)) end
  for _, row in ipairs(rows) do
    row.bin = {}
    for _, at in ipairs(tbl.x) do row.bin[at] = binOf(tbl, at, row[at]) end
  end end

-- ---- tree --------------------------------------------------------------
local function has(row, at, lo, hi, isnum)
  local v = row[at]
  if v == "?" then return true end
  if isnum then return lo <= v and v <= hi end
  return v == lo end

local function Sums() return {n = 0, total = 0, squares = 0} end

local function add(s, v)
  s.n, s.total, s.squares = s.n + 1, s.total + v, s.squares + v * v end

local function mix(a, b, sign)
  return {n = a.n + sign * b.n, total = a.total + sign * b.total,
          squares = a.squares + sign * b.squares} end

local function mean(s) return s.total / s.n end

local function var(s) return math.max(0, s.squares / s.n - mean(s) ^ 2) end

local function round12(x)          -- as Python's round(x, 12)
  return tonumber(string.format("%.12f", x)) end

-- Call fn(cut, yes, no) for every cut of every x column.
local function sides(tbl, rows, y, fn)
  local bin, order = {}, {}        -- order: bins as first seen, per column
  for _, at in ipairs(tbl.x) do bin[at], order[at] = {}, {} end
  for _, row in ipairs(rows) do
    local v = y(row)
    for _, at in ipairs(tbl.x) do
      local b = row.bin[at]
      if not bin[at][b] then
        bin[at][b] = Sums(); order[at][#order[at] + 1] = b end
      add(bin[at][b], v) end end
  for _, at in ipairs(tbl.x) do
    local all = Sums()
    for _, b in ipairs(order[at]) do all = mix(all, bin[at][b], 1) end
    local unknown = bin[at]["?"] or Sums()
    local yes = unknown            -- unknowns match every cut
    for _, v in ipairs(tbl.bins[at]) do
      local these, cut = bin[at][v] or Sums()
      if tbl.isnum[at] then yes = mix(yes, these, 1);     cut = {at, -BIG, v}
      else                  yes = mix(unknown, these, 1); cut = {at, v, v} end
      fn(cut, yes, mix(all, yes, -1)) end end end

local function bestCut(tbl, rows, y)
  local best, least = nil, BIG
  sides(tbl, rows, y, function(cut, yes, no)
    if math.min(yes.n, no.n) >= the.leaf then
      local cost = (yes.n * var(yes) + no.n * var(no)) / (yes.n + no.n)
      cost = round12(cost)         -- equal cuts tie; the first wins
      if cost < least then best, least = cut, cost end end end)
  return best end

local function tree(tbl, rows, y, depth)
  depth = depth or 0
  local ys = Sums()
  for _, row in ipairs(rows) do add(ys, y(row)) end
  local t = {mu = mean(ys), var = var(ys), n = ys.n}
  local cut = depth < the.depth and bestCut(tbl, rows, y)
  if cut then
    local yes, no = {}, {}
    t.at, t.lo, t.hi, t.yes = cut[1], cut[2], cut[3], true
    t.isnum = tbl.isnum[t.at]
    for _, row in ipairs(rows) do
      local side = has(row, t.at, t.lo, t.hi, t.isnum) and yes or no
      side[#side + 1] = row end
    t.left  = tree(tbl, yes, y, depth + 1)
    t.right = tree(tbl, no,  y, depth + 1) end
  return t end

local function leaf(t, row)
  while t.at do
    t = (has(row, t.at, t.lo, t.hi, t.isnum) == t.yes) and t.left or t.right
  end
  return t end

local function leaves(t, fn)
  if not t.at then fn(t) else leaves(t.left, fn); leaves(t.right, fn) end end

-- ---- FFTs --------------------------------------------------------------
local function ffts(t, fn)         -- each level, one child exits as a leaf
  if not t.at then return fn(t) end
  for _, yes in ipairs{false, true} do
    local out, on = t.right, t.left
    if yes then out, on = t.left, t.right end
    local exit = {mu = out.mu, var = out.var, n = out.n}
    ffts(on, function(rest)
      fn({at = t.at, lo = t.lo, hi = t.hi, isnum = t.isnum, yes = yes,
          left = exit, right = rest}) end) end end

local function lucky(t)            -- optimization: best leaf's mean y
  local least = BIG
  leaves(t, function(l) if l.mu < least then least = l.mu end end)
  return least end

local function mixed(t)            -- regression: variance left in leaves
  local a, n = 0, 0
  leaves(t, function(l) a = a + l.n * l.var; n = n + l.n end)
  return a / n end

local function fft(t, score)       -- from the fan, the least score
  local best, least
  ffts(t, function(f)
    local s = score(f)
    if not least or s < least then best, least = f, s end end)
  return best end

-- ---- main --------------------------------------------------------------
local raw, ntrain = csv(arg[1]), tonumber(arg[2])
the.bins  = tonumber(arg[3])
the.depth = tonumber(arg[5]) or the.depth
the.leaf  = tonumber(arg[6]) or the.leaf
local names, ycol = raw[1], #raw[1]
local tbl = {x = {}, isnum = {}}
for at = 1, ycol - 1 do
  tbl.x[at] = at
  tbl.isnum[at] = names[at]:sub(1, 1):find("%u") ~= nil end
local y = function(row) return row[ycol] end
local train, guesses = {}, {}
for j = 2, ntrain + 1 do train[#train + 1] = raw[j] end

local t0 = os.clock()
bins(tbl, train)
local f = fft(tree(tbl, train, y), arg[4] == "mixed" and mixed or lucky)
for j = ntrain + 2, #raw do guesses[#guesses + 1] = leaf(f, raw[j]).mu end
local secs = os.clock() - t0
for _, g in ipairs(guesses) do print(string.format("%.17g", g)) end
print("secs " .. secs)
