// Parser, refinement checker and cross-paper merger for the claim lineage DSL (anjo/language/SPEC.md).
// Works in the browser (window.ClaimDSL) and in node (module.exports); no dependencies.
(function (root, factory) {
  if (typeof module === "object" && module.exports) module.exports = factory();
  else root.ClaimDSL = factory();
})(typeof self !== "undefined" ? self : this, function () {
  "use strict";

  // SPEC §3 — measure families; a family name may be used as a measure at the upper levels.
  const FAMILIES = {
    performance: ["latency", "throughput", "iops", "speedup", "bandwidth", "amortization", "slowdown", "overhead"],
    overhead: ["slowdown", "overhead", "latency", "throughput", "iops", "amortization", "space-overhead", "memory"],
    footprint: ["memory", "size", "space-overhead", "tcb", "image-size"],
    correctness: ["regressions", "errors", "crash-consistency", "use-cases", "correctness"],
    safety: ["attacks", "detections", "bugs", "safety"],
    generality: ["support", "hypervisors", "kernels", "platforms"],
    usability: ["effort", "changes", "loc"],
  };
  const VERBS = ["improve", "reduce", "increase", "bound", "preserve", "provide", "enable", "explain", "find"];
  const RELATIONS = ["=", "≈", "<", ">", "≤", "≥", "∈", "∝", "decreasing-in", "increasing-in", "depends-on"];
  const UP = new Set([">", "≥", "increasing-in"]);
  const DOWN = new Set(["<", "≤", "decreasing-in"]);
  const ARTIFACT_CLASSES = ["rule", "script", "test", "bin", "plot", "data", "run", "doc", "ext", "none"];
  const NAME_ROLES = ["system", "baseline", "benchmark", "config", "term"];
  const LOCUS = /^(C\d+|E\d+|§[A-Z]?[\d.]+[a-z]?|fig\d+[a-z]?|table\d+|p\d+(-\d+)?|l\d+(-\d+)?|abstract|A\.\d+(\.\d+)?)$/;
  const SUBJECT = /^([A-Z][A-Za-z0-9]*)(?:\[([^\]]*)\])?$/;

  const allMeasures = new Set(Object.keys(FAMILIES));
  for (const k in FAMILIES) FAMILIES[k].forEach((m) => allMeasures.add(m));

  function splitTop(s, sep) {
    // split on `sep` outside (), [], {}
    const out = [];
    let depth = 0, cur = "";
    for (const ch of s) {
      if ("([{".includes(ch)) depth++;
      if (")]}".includes(ch)) depth--;
      if (ch === sep && depth === 0) { out.push(cur.trim()); cur = ""; } else cur += ch;
    }
    if (cur.trim() !== "" || out.length) out.push(cur.trim());
    return out;
  }

  function parseMexpr(text, warn) {
    const m = /^([a-z][a-z0-9-]*)\((.*)\)$/s.exec(text.trim());
    if (!m) return null;
    const args = m[2].trim() === "" ? [] : splitTop(m[2], ",");
    let system = null, configs = [];
    if (args.length) {
      const last = args[args.length - 1];
      const sm = SUBJECT.exec(last);
      if (sm) { system = sm[1]; configs = sm[2] ? sm[2].split(",").map((x) => x.trim()).filter(Boolean) : []; args.pop(); }
    }
    args.forEach((a, i) => { if (SUBJECT.test(a) && !a.includes("=")) warn(`subject-like name "${a}" is not the last argument`); });
    return { measure: m[1], args, system, configs };
  }

  function parseStatement(text, warn) {
    const raw = text.trim();
    // goal: verb(family) or verb(mexpr)
    let m = /^([a-z]+)\(([a-z][a-z0-9-]*)\)$/.exec(raw);
    if (m && VERBS.includes(m[1])) return { raw, kind: "goal", verb: m[1], measure: m[2], args: [], system: null, configs: [] };
    m = /^([a-z]+)\(([a-z][a-z0-9-]*\(.*\))\)$/s.exec(raw);
    if (m) {
      const inner = parseMexpr(m[2], warn);
      if (inner) {
        if (!VERBS.includes(m[1])) warn(`unknown verb "${m[1]}" (known: ${VERBS.join(", ")})`);
        if (inner.system) warn(`goal statement names a system (${inner.system}); goals are system-free`);
        return Object.assign({ raw, kind: "goal", verb: m[1] }, inner);
      }
    }
    // quantified / unquantified: mexpr rest
    m = /^([a-z][a-z0-9-]*\((?:[^()]|\([^()]*\))*\))\s*(.*)$/s.exec(raw);
    if (!m) { warn(`cannot parse statement "${raw}"`); return { raw, kind: "unparsed" }; }
    const mex = parseMexpr(m[1], warn);
    if (!mex) { warn(`cannot parse measure expression "${m[1]}"`); return { raw, kind: "unparsed" }; }
    let rest = m[2].trim(), baseline = null;
    const vs = /^(.*?)\s+vs\s+([A-Za-z][A-Za-z0-9-]*(?:\[[^\]]*\])?)$/s.exec(rest);
    if (vs) { rest = vs[1].trim(); baseline = vs[2]; }
    if (rest === "?") return Object.assign({ raw, kind: "unquant", baseline }, mex);
    if (rest === "") { warn(`statement without relation or "?": "${raw}"`); return Object.assign({ raw, kind: "unquant", baseline, bare: true }, mex); }
    const rm = new RegExp("^(" + RELATIONS.map((r) => r.replace(/[-]/g, "\\-")).join("|") + ")\\s+(.+)$", "s").exec(rest);
    if (!rm) { warn(`unknown relation in "${rest}"`); return Object.assign({ raw, kind: "unparsed" }, mex); }
    const relation = rm[1];
    let payload = rm[2].trim(), value, unit = null;
    const range = /^(\[[^\]]*\]|\{[^}]*\})\s*(.*)$/.exec(payload);
    if (range) { value = range[1]; unit = range[2].trim() || null; }
    else { const parts = payload.split(/\s+/); value = parts.shift(); unit = parts.join(" ") || null; }
    if (/^[×%]$/.test(value.slice(-1)) && !unit) { unit = value.slice(-1); value = value.slice(0, -1); }
    return Object.assign({ raw, kind: "quant", relation, value, unit, baseline }, mex);
  }

  function parseDetail(text, lineNo, warn) {
    let conflict = false, t = text;
    if (/^!\s+/.test(t)) { conflict = true; t = t.replace(/^!\s+/, ""); }
    let m = /^artifact:\s+(\S+)\s+(\S+)((?:\s+l\d+(?:-\d+)?)*)\s*(?:=\s*([^()]*?))?\s*(?:\((.*)\))?\s*$/.exec(t);
    if (m) {
      if (!ARTIFACT_CLASSES.includes(m[1])) warn(`unknown artifact class "${m[1]}"`);
      return { kind: "artifact", conflict, cls: m[1], path: m[2], lines: m[3].trim() || null, payload: (m[4] || "").trim() || null, note: m[5] || null, line: lineNo };
    }
    m = /^note:\s+(.*)$/.exec(t);
    if (m) return { kind: "note", conflict, text: m[1], line: lineNo };
    return null;
  }

  function parse(text, fileName) {
    const lines = text.split(/\r?\n/);
    const header = { names: [], file: fileName || null };
    const roots = [], warnings = [];
    const stack = []; // {indent, node}
    let inHeader = true;
    lines.forEach((rawLine, i) => {
      const lineNo = i + 1;
      const warn = (msg) => warnings.push({ file: fileName, line: lineNo, msg });
      if (rawLine.trim() === "" || /^\s*#/.test(rawLine)) return;
      const indentSpaces = rawLine.match(/^ */)[0].length;
      const body = rawLine.trim();
      if (inHeader && indentSpaces === 0) {
        const hm = /^([a-z][a-z-]*):\s*(.*)$/.exec(body);
        if (hm && hm[1] !== "artifact") {
          const key = hm[1], val = hm[2].trim();
          if (key === "name") {
            const nm = /^(\w+)\s+(\S+)\s+[—-]+\s+(.*)$/.exec(val);
            if (!nm) warn(`cannot parse name line "${val}" (expected: name: <role> <Name> — gloss)`);
            else { if (!NAME_ROLES.includes(nm[1])) warn(`unknown name role "${nm[1]}"`); header.names.push({ role: nm[1], name: nm[2], gloss: nm[3] }); }
          } else if (key === "note") (header.notes = header.notes || []).push(val);
          else header[key] = val;
          return;
        }
        inHeader = false;
      }
      if (indentSpaces % 2) warn("indentation is not a multiple of two spaces");
      const indent = Math.floor(indentSpaces / 2);
      while (stack.length && stack[stack.length - 1].indent >= indent) stack.pop();
      const parent = stack.length ? stack[stack.length - 1].node : null;
      const detail = parseDetail(body, lineNo, warn);
      if (detail) {
        if (!parent) warn(`${detail.kind} line at top level has no statement to attach to`);
        else parent.details.push(detail);
        return;
      }
      if (parent && indent > stack[stack.length - 1].indent + 1) warn("skips an indentation level");
      let t = body, conflict = false, gloss = null, loci = [];
      if (/^!\s+/.test(t)) { conflict = true; t = t.replace(/^!\s+/, ""); }
      const g = t.split(/\s+--\s+/); if (g.length > 1) { gloss = g.slice(1).join(" -- "); t = g[0]; }
      const at = t.split(/\s+@\s+/); if (at.length > 1) { loci = at.slice(1).join(" ").split(/[\s,]+/).filter(Boolean); t = at[0]; }
      loci.forEach((tok) => { if (!LOCUS.test(tok)) warn(`unknown locus token "${tok}"`); });
      const statement = parseStatement(t, warn);
      const node = { line: lineNo, depth: indent, conflict, gloss, loci, statement, details: [], children: [], paper: header, file: fileName };
      if (parent) { node.parent = parent; parent.children.push(node); } else { if (indent !== 0) warn("root statement is indented"); roots.push(node); }
      stack.push({ indent, node });
    });
    const legend = new Set(header.names.map((n) => n.name));
    if (header.system) legend.add(header.system);
    const paper = { header, roots, warnings, file: fileName };
    check(paper, legend);
    return paper;
  }

  function isSubsequence(a, b) {
    let j = 0;
    for (let i = 0; i < b.length && j < a.length; i++) if (b[i] === a[j]) j++;
    return j === a.length;
  }
  function inFamily(parentMeasure, childMeasure) {
    if (parentMeasure === childMeasure) return true;
    const fam = FAMILIES[parentMeasure];
    return !!(fam && fam.includes(childMeasure));
  }

  // SPEC §5 rules 1–3, plus naming and measure-vocabulary warnings.
  function check(paper, legend) {
    const warn = (node, msg) => paper.warnings.push({ file: paper.file, line: node.line, msg });
    const walk = (node) => {
      const s = node.statement;
      if (s.kind !== "unparsed") {
        if (!allMeasures.has(s.measure)) warn(node, `measure "${s.measure}" is not in the family table (allowed; consider adding it to SPEC §3)`);
        if (s.system && legend && !legend.has(s.system)) warn(node, `system "${s.system}" has no name: line`);
        if (s.baseline && legend && !legend.has(s.baseline.replace(/\[.*$/, ""))) warn(node, `baseline "${s.baseline}" has no name: line`);
        s.configs.forEach((c) => { if (legend && !legend.has(c)) warn(node, `config "${c}" has no name: line`); });
      }
      if (node.parent && !node.conflict) {
        const p = node.parent.statement;
        if (p.kind !== "unparsed" && s.kind !== "unparsed") {
          if (!inFamily(p.measure, s.measure)) warn(node, `measure "${s.measure}" does not refine parent measure "${p.measure}"`);
          if (!isSubsequence(p.args, s.args)) warn(node, `arguments (${s.args.join(", ")}) do not extend the parent's (${p.args.join(", ")})`);
          if (p.kind === "goal" && s.kind === "quant") {
            const negative = /^-/.test(String(s.value));
            if ((p.verb === "reduce" || p.verb === "bound") && UP.has(s.relation) && !negative) warn(node, `"${s.relation}" under a ${p.verb} statement`);
            if (p.verb === "increase" && DOWN.has(s.relation) && !negative) warn(node, `"${s.relation}" under an increase statement`);
          }
          if (p.kind !== "goal" && s.kind === "goal") warn(node, "goal statement nested under a quantified statement");
          if (p.system && s.system && p.system !== s.system) warn(node, `system changes from ${p.system} to ${s.system}`);
        }
      }
      node.children.forEach(walk);
    };
    paper.roots.forEach(walk);
  }

  // SPEC §8 — merge system-free identical statements across papers.
  function mergeKey(node) {
    const s = node.statement;
    if (s.kind === "unparsed" || s.system) return null;
    return s.raw.replace(/\s+/g, " ").trim();
  }
  function merge(papers) {
    const mk = (node) => ({ key: mergeKey(node), statement: node.statement, instances: [], children: [], papers: new Set() });
    const mergeInto = (targetList, nodes) => {
      const byKey = new Map();
      for (const n of nodes) {
        const key = mergeKey(n);
        let m = key ? byKey.get(key) : null;
        if (!m) { m = mk(n); targetList.push(m); if (key) byKey.set(key, m); }
        m.instances.push(n);
        m.papers.add(n.paper.paper || n.file);
      }
      for (const m of targetList) {
        const kids = []; m.instances.forEach((n) => kids.push(...n.children));
        mergeInto(m.children, kids);
        m.children.forEach((c) => c.papers.forEach((p) => m.papers.add(p)));
      }
    };
    const forest = [];
    mergeInto(forest, papers.flatMap((p) => p.roots));
    return forest;
  }

  // Flags read off a tree (SPEC §7).
  function flags(node) {
    const f = [];
    const s = node.statement;
    if (node.conflict) f.push("conflict");
    if (s.kind === "unquant" && !node.children.some((c) => c.statement.kind === "quant")) f.push("unquantified");
    if (s.kind === "quant") {
      const own = (n) => n.details.some((d) => d.kind === "artifact" && d.cls !== "none");
      const below = (n) => own(n) || n.children.some(below);
      let above = false; for (let p = node.parent; p && !above; p = p.parent) above = own(p);
      if (!below(node) && !above) f.push("paper-only");
    }
    if (node.details.some((d) => d.kind === "artifact" && d.cls === "none")) f.push("gap");
    if (node.details.some((d) => d.conflict)) f.push("data-conflict");
    return f;
  }

  function depthOf(forest) {
    let d = 0;
    const walk = (n, k) => { d = Math.max(d, k); n.children.forEach((c) => walk(c, k + 1)); };
    forest.forEach((n) => walk(n, 0));
    return d;
  }

  return { parse, merge, flags, depthOf, FAMILIES, VERBS, RELATIONS, ARTIFACT_CLASSES };
});
