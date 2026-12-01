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
    quality: ["precision", "recall", "f1", "auc", "mcc", "accuracy", "brier"],
    agreement: ["kappa", "alpha", "icc", "percent-agreement"],
    psychometrics: ["cfi", "tli", "rmsea", "srmr", "cronbach", "omega", "ave", "cr", "loading", "htmt"],
    effect: ["beta", "path", "odds", "rrr", "coef", "r2", "f2", "d", "cliffs", "delta"],
    process: ["turnaround", "time-to-first-review", "workload", "participation", "churn", "engagement"],
    prevalence: ["share", "count", "frequency", "rate", "themes", "posts", "diversity", "entropy", "wins"],
    perception: ["attitude", "satisfaction", "burnout", "intention", "enjoyment", "trust"],
    fairness: ["disparity", "parity", "selection-odds", "assignment-risk"],
  };
  const VERBS = ["improve", "reduce", "increase", "bound", "preserve", "provide", "enable", "explain", "find", "characterize", "correlate", "predict", "recommend", "validate", "propose", "replicate", "refute", "novel"];
  const RELATIONS = ["independent-of", "updated-by", "=", "≈", "<", ">", "≤", "≥", "∈", "∝", "decreasing-in", "increasing-in", "depends-on", "correlates-with", "predicts", "no-effect-on", "mediated-by", "moderated-by", "saturating-in", "peaks-at"];
  const UP = new Set([">", "≥", "increasing-in"]);
  const DOWN = new Set(["<", "≤", "decreasing-in"]);
  const ARTIFACT_CLASSES = ["rule", "script", "test", "bin", "plot", "data", "run", "doc", "ext", "none", "transcript", "codebook", "instrument", "prereg", "dataset", "model", "cite", "oracle"];
  const NAME_ROLES = ["system", "baseline", "benchmark", "config", "term", "population", "treatment", "instrument"];
  const LOCUS = /^(C\d+|E\d+|c[12]|§[A-Z]?[\d.]+[a-z]?|fig\d+[a-z]?|table\d+|p\d+(-\d+)?|l\d+(-\d+)?|abstract|A\.\d+(\.\d+)?)$/;
  const SUBJECT = /^([A-Z][A-Za-z0-9]*)(?:\[([^\]]*)\])?$/;
  const SUBJECT_SET = /^\{\s*([A-Z][A-Za-z0-9]*(?:\s*,\s*[A-Z][A-Za-z0-9]*)*)\s*\}$/;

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
      const ss = SUBJECT_SET.exec(last);
      if (sm) { system = sm[1]; configs = sm[2] ? sm[2].split(",").map((x) => x.trim()).filter(Boolean) : []; args.pop(); }
      else if (ss) { system = "{" + ss[1].split(",").map((x) => x.trim()).join(",") + "}"; configs = []; args.pop(); }
    }
    args.forEach((a, i) => { if (SUBJECT.test(a) && !a.includes("=")) warn(`subject-like name "${a}" is not the last argument`); });
    return { measure: m[1], args, system, configs };
  }

  function parseStatement(text, warn) {
    const raw = text.trim();
    // goal: verb(family) or verb(mexpr)
    let m = /^([a-z]+)\(([a-z][a-z0-9-]*)\)$/.exec(raw);
    if (m && VERBS.includes(m[1])) return { raw, kind: "goal", verb: m[1], measure: m[2], args: [], system: null, configs: [] };
    let goalRefs = null;
    { const gv = /^([a-z]+\(.*\))\s+vs\s+(.+)$/s.exec(raw); if (gv && VERBS.includes(raw.split("(")[0])) { const inner = gv[1]; if (/^[a-z]+\((?:[^()]|\((?:[^()]|\([^()]*\))*\))*\)$/.test(inner)) { goalRefs = gv[2].trim(); return Object.assign(parseStatement(inner, warn), { goalRefs, raw }); } } }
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
    const REF = "(?:[a-z][a-z0-9-]*=)?[A-Za-z][A-Za-z0-9-]*(?:\\[[^\\]]*\\])?|(?:max|min)?\\{[^}]*\\}|\\[[0-9][0-9, ]*\\]";
    const vs = new RegExp("^(.*?)\\s+vs\\s+((?:" + REF + ")(?:\\s*,\\s*(?:" + REF + "))*)$", "s").exec(rest);
    if (vs) { rest = vs[1].trim(); baseline = splitTop(vs[2], ",")[0]; }
    if (rest === "?") return Object.assign({ raw, kind: "unquant", baseline }, mex);
    if (rest === "") { warn(`statement without relation or "?": "${raw}"`); return Object.assign({ raw, kind: "unquant", baseline, bare: true }, mex); }
    const rm = new RegExp("^(" + RELATIONS.map((r) => r.replace(/[-]/g, "\\-")).join("|") + ")\\s+(.+)$", "s").exec(rest);
    if (!rm) { warn(`unknown relation in "${rest}"`); return Object.assign({ raw, kind: "unparsed" }, mex); }
    const relation = rm[1];
    let payload = rm[2].trim(), value, unit = null;
    const mv = /^([a-z][a-z0-9-]*\((?:[^()]|\([^()]*\))*\))\s*(.*)$/s.exec(payload);
    if (mv) { const vm = parseMexpr(mv[1], warn); if (vm) return Object.assign({ raw, kind: "quant", relation, value: mv[1], valueMexpr: vm, unit: mv[2].trim() || null, baseline }, mex); }
    const range = /^(\[[^\]]*\]|\{[^}]*\}|"[^"]*"|“[^”]*”)\s*(.*)$/.exec(payload);
    if (range) { value = range[1]; unit = range[2].trim() || null; }
    else { const parts = payload.split(/\s+/); value = parts.shift(); unit = parts.join(" ") || null; }
    if (/^[×%]$/.test(value.slice(-1)) && !unit) { unit = value.slice(-1); value = value.slice(0, -1); }
    const kofn = /^(\d+)\/(\d+)$/.exec(value);
    if (kofn) { if (+kofn[1] > +kofn[2]) warn(`k-of-n value ${value} has k > n`); }
    return Object.assign({ raw, kind: "quant", relation, value, unit, baseline, kofn: !!kofn, shown: value === "shown" }, mex);
  }

  function parseDetail(text, lineNo, warn) {
    let conflict = false, hedged = false, t = text;
    if (/^~\s+/.test(t)) { hedged = true; t = t.replace(/^~\s+/, ""); }
    { const dm = /^defines:\s+(.*)$/.exec(t); if (dm) return { kind: "defines", text: dm[1], line: lineNo }; }
    if (/^!\s+/.test(t)) { conflict = true; t = t.replace(/^!\s+/, ""); }
    let m = /^artifact:\s+(\S+)\s+(\S+)((?:\s+l\d+(?:-\d+)?)*)\s*(?:=\s*([^()]*?))?\s*(?:\((.*)\))?\s*$/.exec(t);
    if (m) {
      if (!ARTIFACT_CLASSES.includes(m[1])) warn(`unknown artifact class "${m[1]}"`);
      return { kind: "artifact", conflict, cls: m[1], path: m[2], lines: m[3].trim() || null, payload: (m[4] || "").trim() || null, note: m[5] || null, line: lineNo };
    }
    m = /^stat:\s+(.*)$/.exec(t);
    if (m) {
      const items = m[1].trim().replace(/\[[^\]]*\]/g, (x) => x.replace(/\s+/g, "")).split(/\s+/);
      items.forEach((it) => { if (!/^(test=\S+|p[<=>]\S+|effect=\S+=\S+|ci=\[[^\]]*\]|n=\S+|fit=\S+=\S+|model=\S+|sd=\S+|iqr=\[[^\]]*\]|median=\S+|mean=\S+|spread=\S+|vs=\S+|correction=\S+|q\d{1,3}=\S+|margin=\S+|level=\S+|pooled=\[[^\]]*\])$/.test(it)) warn(`unknown stat item "${it}"`); });
      return { kind: "stat", conflict, items, line: lineNo };
    }
    m = /^coded:\s+(.*)$/.exec(t);
    if (m) {
      if (!/raters=(\d+|\?)/.test(m[1]) || !/n=\d+/.test(m[1])) warn("coded: line needs raters= and n=");
      return { kind: "coded", conflict, text: m[1], line: lineNo };
    }
    m = /^(because|unless|assume):\s+(.*)$/.exec(t);
    if (m) {
      // v1.2 task2: a causal chain  effect → effect [→ effect] [| cond]   where effect = mexpr [relation value] [@ loci]
      const kind = m[1];
      let body = m[2].trim(), cond = null;
      const bar = body.split(/\s+\|\s+/); if (bar.length > 1) { cond = bar.slice(1).join(" | "); body = bar[0]; }
      const links = body.split(/\s+(?:→|->)\s+/).map((frag) => {
        const at = frag.split(/\s+@\s+/); const loci = at.length > 1 ? at.slice(1).join(" ").split(/[\s,]+/).filter(Boolean) : [];
        const st = parseStatement(at[0], (msg) => warn(`${kind}: ${msg}`));
        if (st.system) warn(`${kind}: link names a system (${st.system}); chain links are system-free`);
        return { statement: st, loci };
      });
      if (kind === "because" && links.length < 2) warn("because: needs at least two links joined by →");
      return { kind, conflict, hedged, links, cond, line: lineNo };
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
          else if (key === "family") {
            const fm = /^([a-z][a-z0-9-]*)\s+[—-]+\s+(.*)$/.exec(val);
            if (!fm) warn(`cannot parse family line "${val}" (expected: family: <name> — m1, m2)`);
            else { const ms = fm[2].split(/\s*,\s*/).filter(Boolean); FAMILIES[fm[1]] = (FAMILIES[fm[1]] || []).concat(ms); allMeasures.add(fm[1]); ms.forEach((x) => allMeasures.add(x)); (header.families = header.families || []).push({ name: fm[1], measures: ms }); }
          } else if (key === "pop") {
            const pm = /^(\S+)\s+[—-]+\s+(.*?)\s+n=(\d+|\?)(?:\s+sampling=(\S+))?$/.exec(val);
            if (!pm) warn(`cannot parse pop line "${val}" (expected: pop: <Name> — text n=<number> [sampling=<word>])`);
            else { (header.pops = header.pops || []).push({ name: pm[1], gloss: pm[2], n: pm[3] === "?" ? null : +pm[3], sampling: pm[4] || null }); header.names.push({ role: "population", name: pm[1], gloss: pm[2] }); }
          }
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
      let hedged = false;
      if (/^!\s+/.test(t)) { conflict = true; t = t.replace(/^!\s+/, ""); }
      if (/^~\s+/.test(t)) { hedged = true; t = t.replace(/^~\s+/, ""); }
      const g = t.split(/\s+--\s+/); if (g.length > 1) { gloss = g.slice(1).join(" -- "); t = g[0]; }
      const at = t.split(/\s+@\s+/); if (at.length > 1) { loci = at.slice(1).join(" ").split(/[\s,]+/).filter(Boolean); t = at[0]; }
      loci.forEach((tok) => { if (!LOCUS.test(tok)) warn(`unknown locus token "${tok}"`); });
      const statement = parseStatement(t, warn);
      const node = { line: lineNo, depth: indent, conflict, hedged, gloss, loci, statement, details: [], children: [], paper: header, file: fileName };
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
    // v1.1: n= args exempt; a parent key=value is satisfied by a child key=value2 with the same key (narrowing)
    a = a.filter((x) => !/^n=/.test(x)); b = b.filter((x) => !/^n=/.test(x));
    let j = 0;
    const same = (pa, ca) => pa === ca || (/^[a-z][a-z0-9-]*$/.test(pa) && ca.startsWith(pa + "=")) || (/^[a-z][a-z0-9-]*=/.test(pa) && /^[a-z][a-z0-9-]*=/.test(ca) && pa.split("=")[0] === ca.split("=")[0]);
    for (let i = 0; i < b.length && j < a.length; i++) if (same(a[j], b[i])) j++;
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
    const baselineNames = new Set(paper.header.names.filter((n) => n.role === "baseline").map((n) => n.name));
    const walk = (node) => {
      const s = node.statement;
      if (s.kind !== "unparsed") {
        if (!allMeasures.has(s.measure)) warn(node, `measure "${s.measure}" is not in the family table (allowed; consider adding it to SPEC §3)`);
        if (s.system && legend && !s.system.startsWith("{") && !legend.has(s.system)) warn(node, `system "${s.system}" has no name: line`);
        if (s.system && s.system.startsWith("{")) s.system.slice(1, -1).split(",").forEach((nm) => { if (legend && !legend.has(nm)) warn(node, `system "${nm}" has no name: line`); });
        if (s.kind === "quant" && s.value === "ns" && !node.details.some((d) => d.kind === "stat")) warn(node, "value ns without a stat: line");
        if (s.kind === "quant" && /^["“]/.test(String(s.value)) && !node.details.some((d) => d.kind === "coded")) warn(node, "coded (quoted) value without a coded: line");
        if (s.baseline && legend && /^[A-Z]/.test(s.baseline) && !legend.has(s.baseline.replace(/\[.*$/, ""))) warn(node, `baseline "${s.baseline}" has no name: line`);
        if (s.baseline && /^[a-z]/.test(s.baseline) && !/^(max|min)\{/.test(s.baseline) && !s.baseline.includes("=") && !s.args.includes(s.baseline) && !s.args.some((a) => a.includes("=")) && !s.configs.length) warn(node, `condition ref "vs ${s.baseline}" names no argument level of this statement (write vs key=level or make the compared level an argument)`);
        if (s.shown && !node.loci.length) warn(node, "value shown needs a locus (the example, figure or quote that shows it)");
        s.configs.forEach((c) => { if (legend && !legend.has(c)) warn(node, `config "${c}" has no name: line`); });
        { const popArg = s.args.find((a) => /^pop=/.test(a)); const nArg = s.args.find((a) => /^n=\d+$/.test(a)); const pop = popArg && (paper.header.pops || []).find((x) => x.name === popArg.slice(4));
          if (popArg && !pop) warn(node, `${popArg} names no pop: header`);
          if (pop && nArg && typeof pop.n === "number" && +nArg.slice(2) > pop.n) warn(node, `${nArg} exceeds the size of ${pop.name} (n=${pop.n})`); }
        // task2: a because: chain must end on the statement it explains (same measure, args extended)
        node.details.filter((d) => d.kind === "because").forEach((d) => {
          const last = d.links[d.links.length - 1].statement;
          if (last.kind === "unparsed") return;
          // the last link generalises the statement: same measure, its args a subsequence of the statement's, direction not opposed
          if (!inFamily(last.measure, s.measure)) warn(node, `because: chain ends on "${last.measure}", not on this statement's measure "${s.measure}"`);
          else if (!isSubsequence(last.args, s.args)) warn(node, `because: last link (${last.args.join(", ")}) is not a generalisation of the statement it explains (${s.args.join(", ")})`);
          const dir = (r) => /^(increasing-in|>|≥)$/.test(r) ? 1 : /^(decreasing-in|<|≤)$/.test(r) ? -1 : 0;
          if (s.kind === "quant" && last.kind === "quant" && dir(last.relation) * dir(s.relation) < 0) warn(node, `because: last link direction "${last.relation}" opposes this statement's "${s.relation}"`);
        });
        node.details.filter((d) => d.kind === "unless" || d.kind === "assume").forEach((d) => {
          const bad = d.links.find((l) => l.statement.kind !== "unparsed" && l.statement.measure === s.measure && JSON.stringify(l.statement.args) === JSON.stringify(s.args));
          if (bad && d.kind === "assume") warn(node, `assume: restates the statement itself; a premise must be a different quantity`);
        });
      }
      if (node.parent && !node.conflict) {
        const p = node.parent.statement;
        if (p.kind !== "unparsed" && s.kind !== "unparsed") {
          const evidenceMeasure = FAMILIES.prevalence.includes(s.measure) && p.kind !== "goal";
          if (!inFamily(p.measure, s.measure) && !evidenceMeasure) warn(node, `measure "${s.measure}" does not refine parent measure "${p.measure}"`);
          if (!isSubsequence(p.args, s.args) && !evidenceMeasure) warn(node, `arguments (${s.args.join(", ")}) do not extend the parent's (${p.args.join(", ")})`);
          if (p.kind === "goal" && s.kind === "quant") {
            const negative = /^-/.test(String(s.value));
            const aboutBaseline = s.system && baselineNames.has(s.system);
            if (aboutBaseline) { /* a bound on the baseline is not a claim about the goal's direction */ } else {
            if ((p.verb === "reduce" || p.verb === "bound") && UP.has(s.relation) && !negative) warn(node, `"${s.relation}" under a ${p.verb} statement`);
            if (p.verb === "increase" && DOWN.has(s.relation) && !negative && !/^\+/.test(String(s.value))) warn(node, `"${s.relation}" under an increase statement`);
            }
          }
          if (p.kind !== "goal" && s.kind === "goal") warn(node, "goal statement nested under a quantified statement");
          if (p.system && s.system && p.system !== s.system) {
            const members = (x) => x.startsWith("{") ? x.slice(1, -1).split(",") : [x];
            const pm = members(p.system), sm = members(s.system);
            const subset = sm.every((x) => pm.includes(x));
            const comparator = p.baseline && sm.length === 1 && sm[0] === p.baseline.replace(/\[.*$/, "");
            if (!subset && !comparator) warn(node, `system changes from ${p.system} to ${s.system}`);
          }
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
    if (node.hedged || node.details.some((d) => d.hedged)) f.push("hedged");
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

  return { parse, merge, flags, depthOf, FAMILIES, VERBS, RELATIONS, ARTIFACT_CLASSES, VERSION: "1.3" };
});
