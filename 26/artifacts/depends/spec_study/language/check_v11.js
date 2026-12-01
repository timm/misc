#!/usr/bin/env node
// Headless check for claim lineage files: node anjo/language/check.js anjo/claims/*.dsl
// Parses each file with the viewer's parser (dsl.js), prints warnings and a per-file summary, exits 1 on warnings.
const fs = require("fs");
const path = require("path");
const DSL = require(path.join(__dirname, "dsl_v11.js"));

const files = process.argv.slice(2);
if (!files.length) { console.error("usage: node check.js <file.dsl> [...]"); process.exit(2); }

let bad = 0;
const papers = files.map((f) => {
  const paper = DSL.parse(fs.readFileSync(f, "utf8"), f);
  let nodes = 0, quant = 0, artifact = 0, conflicts = 0, unquant = 0, gaps = 0;
  const walk = (n) => {
    nodes++;
    if (n.statement.kind === "quant") quant++;
    if (n.conflict) conflicts++;
    const fl = DSL.flags(n);
    if (fl.includes("unquantified")) unquant++;
    if (fl.includes("gap")) gaps++;
    n.details.forEach((d) => { if (d.kind === "artifact") artifact++; if (d.conflict) conflicts++; });
    n.children.forEach(walk);
  };
  paper.roots.forEach(walk);
  console.log(`${f}: ${paper.header.system || "?"} — ${nodes} statements (${quant} quantified), ${artifact} artifact details, ${conflicts} !, ${unquant} unquantified, ${gaps} none, depth ${DSL.depthOf(paper.roots)}`);
  for (const w of paper.warnings) { bad++; console.log(`  ${f}:${w.line}: ${w.msg}`); }
  return paper;
});
const forest = DSL.merge(papers);
const shared = [];
const walk = (m, d) => { if (m.papers.size > 1) shared.push(`${"  ".repeat(d)}${m.statement.raw}  [${[...m.papers].join(", ")}]`); m.children.forEach((c) => walk(c, d + 1)); };
forest.forEach((m) => walk(m, 0));
console.log(`merged forest: ${forest.length} roots, depth ${DSL.depthOf(forest)}; statements shared by more than one paper:`);
shared.forEach((s) => console.log("  " + s));
process.exit(bad ? 1 : 0);
