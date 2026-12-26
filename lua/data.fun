--  ____                 __
-- /\  _`\              /\ \__
-- \ \ \/\ \     __     \ \ ,_\     __
--  \ \ \ \ \  /'__`\    \ \ \/   /'__`\
--   \ \ \_\ \/\ \L\.\_   \ \ \_ /\ \L\.\_
--    \ \____/\ \__/.\_\   \ \__\\ \__/.\_\
--     \/___/  \/__/\/_/    \/__/ \/__/\/_/
--

Data := {}

lib := require"lib"
atoms,big := lib.atoms, lib.big
max,min,new,push := math.max, math.min, lib.new, lib.push

fn Data.new(i) { new(Data,{is=Data, rows={}, names={}, hi={}, lo={}, x={}, y={}}) }

-- adassa
fn Data.clone(i,rows,    d) {
  d = Data.new(i)
  d.add(d, i.names)
  rows = rows or{}
  for t of rows { d.add(d, t) }
  return d }

fn Data.read(i,file,    n,src,s) {
  n,src = 0,io.input(file)
  while true {
    s = io.read()
    if s { n=n+1; i.add(i, atoms(s)) } else { io.close(src); return i }}}

fn Data.add(i,t) {
  if #i.names==0 { i.top(i, t) } else { i.data(i, t) }
  return i }

fn Data.top(i,t) {
  i.names = t
  for c,s of t {
    if s:find"^[A-Z]" { i.lo[c], i.hi[c] = big, -big }
    if not s:find"X$" {
      if s:find"[+-]$" { i.y[c] = s:find"-$" and 0 or 1 }
      else { i.x[c] = c }}}}

fn Data.data(i,t) {
  push(i.rows, t)
  for c,x of t {
    if x ~= "?" and i.hi[c] {
      i.lo[c] = min(x, i.lo[c])
      i.hi[c] = max(x, i.hi[c]) }}}

return Data
