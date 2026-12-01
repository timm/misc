# Interesting-claims rubric (v0.1)

Goal: for ONE paper, generate the claims worth stating, not the measurements. Use the paper's own numbers as evidence but seek claims MORE GENERAL than the paper. Every claim must obey DISCIPLINE.md (atoms, registry names, ⊢ locus with page and line, scope). Reuse the paper's existing registry.json; add entries if a claim needs a new noun, and say so.

## Generators (apply each; keep only claims that pass the filter)
G1 Stasis. Beyond fact: definition ("what kind of thing is X?"), quality ("is the cost acceptable, for whom?"), policy ("what should practitioners now do?").
G2 Topics. Definition/division (split the cost or property into parts; claim about the part that matters); cause/effect (name the mechanism); contraries (state the condition under which the headline fails); antecedent/consequent (if-then law); a fortiori (hard case implies easy case).
G3 Davis. State the field's default belief the paper denies, then the claim that denies it. Forms: seems-expensive-is-cheap, seems-necessary-is-unnecessary, seems-independent-is-coupled, seems-local-is-general, seems-general-is-local.
G4 Dissoi logoi. Whose prior published claim dies if this paper is right? Name it (registry entry with citation) and state the refuting claim.
G5 Kairos. What changed in the world that makes this claim matter now?
G6 Enthymeme. Surface the unstated premise behind an acceptability judgment; state it as a claim.
G7 Pentad variation. Vary scene (hardware), agency (mechanism), agent (workload), purpose; state what survives and what breaks as a claim with conditions.
G8 Toulmin. Every claim gets a warrant (why the data licence the claim) and, where the paper gives one, a rebuttal condition.

## Filter (a claim is kept only if it scores on >= 1)
- denies a stated default belief (G3), or
- names a cause or mechanism (G2 cause), or
- is an if-then law with conditions (G2 antecedent), or
- refutes a named prior result (G4), or
- carries an explicit rebuttal condition (G8).
Discard: bare measurements ("X = 12%"), design announcements ("we built X"), restatements of the abstract.

## Scope
Each claim: product | method | law. Aim for at least 3 method-or-law claims per paper. A law names no product, keeps conditions, is falsifiable, and cites >= 2 independent instances (use the paper plus prior work it cites; say which).

## Honesty
Mark each claim `stated_by_paper: yes|implied|reader` — yes = the paper says it in words; implied = the paper's data and framing support it but it never says it; reader = your synthesis. Never present a reader claim as the paper's. Give evidence_strength and the CEA level the claim would reach on the paper's evidence.

## Output: two files in the output dir
claims_v2.md — one block per claim:
```
<paper_id>:I3   scope=law   generator=G3(seems-expensive-is-cheap)   stated_by_paper=implied   cea=3
  claim: <one sentence, no product name if scope=law>
  default belief denied / prior refuted: <text + registry citation>
  atoms:
    latency(vs(hw-isolated-context, thread-create)) < 1 | image-size<2MB ⊢ F8 @ p650 l5
    ...
  warrant: <why the atoms licence the claim>
  rebuttal: <condition under which it fails, from the paper or contrary topic>
  instances: <this paper; other papers/systems where the same relation holds, with refs>
  evidence_strength: <...>
```
claims_v2.json — same content as a list of objects with fields: id, scope, generator, stated_by_paper, cea, claim, denies_or_refutes, atoms[], warrant, rebuttal, instances[], evidence_strength, new_registry_entries[].
Also append a short "discarded" list: the trite claims from cea/<paper>.json and claim-maps that failed the filter, with the reason in five words each.
Reply with only: counts by scope and generator, and the list of claim ids with scope.
