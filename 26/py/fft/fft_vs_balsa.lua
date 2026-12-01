-- fft_vs_balsa.lua: the balsa arm of fft_vs_balsa.py.
-- usage: luajit fft_vs_balsa.lua BALSA_DIR file.csv NTRAIN TREES
-- file.csv has one goal column, "D-". Fits balsa (TREES trees; column
-- sampling when TREES > 1) on the first NTRAIN data rows, prints its
-- prediction for every later row, then "secs" and the CPU seconds it
-- took to bin, fit and predict.
package.path = arg[1] .. "/?.lua;" .. package.path
local b = require "balsa"
local raw, n, trees = b.csv(arg[2]), tonumber(arg[3]), tonumber(arg[4])
local t0 = os.clock()
local tb = b.Tbl(raw)
local at = tb.cols.y[1].at
local y = function(row) return row[at] end
local train, out = {}, {}
for j = 2, n + 1 do train[#train + 1] = raw[j] end
b.the.trees, b.the.rf = trees, trees > 1
b.srand(b.the.seed)
local f = b.Forest(tb, train, y, b.Col)
for j = n + 2, #raw do out[#out + 1] = f:predict(raw[j]) end
local secs = os.clock() - t0
for _, v in ipairs(out) do print(v) end
print("secs " .. secs)
