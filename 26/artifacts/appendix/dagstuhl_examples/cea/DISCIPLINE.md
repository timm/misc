# Claim discipline (v0.1, 15 Sep 2026)

Rules for writing a claim so that two readers of two sources produce comparable atoms.

## 1. Sources and identifiers
- Every paper has one id: `<venue><year>-<slug>` as in `examples.json` (e.g. `eurosys2022-safepm`). Claims cite it, never a title.
- Every claim source has one id: `claim1` = authors' artifact appendix (claim-maps/*.json), `bob` = paper-body reader (cea/*.json), `anjo` = third reader. Claim ids are `<source>:<paper>:<Cn>`.
- Every evidence locus has one id from the paper: `F13`, `T1`, `S6.3`, `E7` (appendix experiment). Same ids across sources.

## 2. Traceability
- `⊢ <locus> @ p<page> l<line>`: printed proceedings page and line from `pdftotext -layout`. Page is mandatory, line when locatable.
- Quote is verbatim, `[...]` for omissions. The atom is a paraphrase; the quote is the evidence that the atom is fair.

## 3. Atoms
An atom is one measurable relation. Grammar:

```
atom     := measure "(" subject ["," baseline]* ")" op value ["|" cond ("," cond)*] "⊢" locus
measure  := registry name           (latency, throughput, overhead, slowdown, size, safety, count, time-to-port ...)
subject  := registry treatment name (from the paper's own naming; e.g. vmsh-blk, qemu-blk, virtine+snap, native)
vs(...)  := comparative subject: vs(a, b) or vs(a, b, c, ...) ; a is the treatment, the rest are baselines
op       := = | < | > | ≤ | ≥ | ≈ | ∈ | ∝ | decreasing-in | increasing-in | ≡ | ∃
value    := number unit | interval | qualitative-token ("reasonable", "no", "same-as(X)")
cond     := key=value  (workload=fio, mode=ioregionfd, image-size=16MB, repeats=n, machine=m)
```
- `vs` is a function, variadic. `throughput(vs(vmsh-blk, qemu-blk)) = -94% | op=write ⊢ F6`.
- One atom per relation. A sentence with two numbers becomes two atoms joined by `∧`.
- Qualitative values are allowed but flagged: `"reasonable"`, `"no overhead"`, `"similar"`. They are the vague atoms that entail nothing.

## 4. Registry (per paper, shared across sources)
- `treatments`: every system, variant, baseline, workload and tool name, spelled exactly as the paper's first definition. One entry per noun; aliases listed under it (`Wasp` ⊃ `virtine`, `vmrun`).
- `measures`: canonical measure names with unit families. `requests per second` → `throughput [req/s]`; `MB/s` → `throughput [MB/s]`; `×`, `%` → `overhead` (ratio) or `slowdown` (ratio, treatment/baseline); `µs`, `ms` → `latency`; `cycles` → `latency [cycles]`.
- `units`: SI symbols; `×` for ratios; `%` for relative change with sign (`-12%` = 12% lower than baseline).
- Nouns must be unique across the registry; a term used for two things gets two entries with qualifiers.

## 5. Scope
Each claim carries `scope ∈ {product, method, law}`:
- product: names a registry treatment.
- method: names a technique class, no product.
- law: no product, conditions kept, falsifiable, ≥2 independent products cited.

## 6. Coverage between sources
For claims a (source A) and b (source B) on the same paper:
- `≡`  same atoms (same measure, subjects, op, value, conditions).
- `b ⊨ a`  b's atoms entail a's (tighter value, extra conditions): `=12% ⊨ <20%`.
- `b ⊭ a`  conflict: values disagree, or a drops a condition b needs, or a has an atom b never states.
- `silent`  no atom in the other source touches this measure/subject pair.
Report per paper: counts of ≡, ⊨, ⊭, silent in both directions, and the list of vague atoms.

## 7. CEA level, kept separate
Level 1–4 per the Dagstuhl spec, recorded after atoms are written; the atom grammar is CEA2 made mechanical, the `⊢` locus is CEA3's first step.
