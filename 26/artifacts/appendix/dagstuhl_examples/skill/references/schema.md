# Claim map schema — `triple-a/claim-map@1`

One JSON object per paper. `claim_map.py validate` enforces the required fields and all cross-references. Worked examples: `appendix-paper-examples/claim-maps/*.json`.

Conventions: pages are **printed proceedings page numbers** and must fall inside `paper.pages`. IDs match `[A-Za-z0-9][A-Za-z0-9._#-]*` and are unique across claims, experiments and evidence within a map. Quoted fields are verbatim; `[...]` marks an omission.

## Top level

| Field | Type | Notes |
|---|---|---|
| `schema` | string | Always `"triple-a/claim-map@1"`. |
| `example_id` | string | Same as the entry `id` in `examples.json`; also the file name. |
| `paper` | object | See below. |
| `artifact` | object | `doi`, `repository`, optional `commit`, `badges` (`available` / `functional` / `reproduced`), `award`. |
| `appendix` | object | See below. |
| `evidence` | array | Result-bearing figures, tables and sections of the paper. |
| `claims` | array | Major claims from the appendix. |
| `experiments` | array | Experiments from the appendix. |
| `findings` | array | Page-cited review findings. |
| `provenance` | object | `source`, `method`, `date` (ISO). |

`render` adds `derived` (grouped link checks) and `stats` to each map in the page payload; do not write these into the JSON files.

## `paper`

| Field | Required | Notes |
|---|---|---|
| `title`, `short_title`, `venue`, `doi` | yes | `short_title` labels the paper tab. |
| `authors` | yes | Array of names as printed. |
| `pages` | yes | `{ "first": int, "last": int }`. |
| `references_pages` | no | Shaded in the page strip. |
| `local_pdf` | no | Relative to `appendix-paper-examples/`. |
| `testbed` | no | `{ text, section, page }` — the paper's own experimental setup, quoted. |

## `appendix`

| Field | Required | Notes |
|---|---|---|
| `pages` | yes | Printed page range of the appendix. |
| `form` | no | `in-paper` or `separate-file`. |
| `standard` | no | Name of the template followed. |
| `sections` | no | `[{ id, title, present }]` in template order; `present: false` for absent sections. |
| `access`, `hardware`, `software`, `setup`, `reusability` | no | Quoted text, or `null` when the section is absent. |
| `workflow` | no | `{ text, commands: [..], reference_data: string or null }`. |

## `evidence[]`

| Field | Required | Notes |
|---|---|---|
| `id` | yes | `F8`, `T1`, `S6.4` (section), `S6.5-2` (sub-item). |
| `kind` | yes | `figure`, `table` or `section`. |
| `label` | yes | As printed: `Figure 8`, `§6.4 Integration with Library Code`. |
| `caption` | yes | Verbatim caption; for sections, a quoted result sentence or a short neutral description. |
| `section`, `page` | yes | Section number string and printed page. |
| `elided` | no | `{ page, quote }` when the appendix deliberately excludes the result. |

## `claims[]`

| Field | Required | Notes |
|---|---|---|
| `id` | yes | Authors' ID (`C1`). |
| `label` | no | Authors' label (`Performance`) or a two-to-three word handle. |
| `text` | yes | Full claim, verbatim. |
| `page` | yes | Appendix page. |
| `experiments` | yes | Experiment IDs the claim names (may be empty). |
| `cites` | yes | Evidence IDs the claim names (may be empty). |

## `experiments[]`

| Field | Required | Notes |
|---|---|---|
| `id`, `title`, `page` | yes | |
| `time` | yes | `{ text, compute_seconds?, human_seconds? }`; `text` as printed. |
| `description` | yes | Verbatim. |
| `commands` | yes | Exact commands; `[]` if none are given. |
| `outputs` | no | Output files or locations named by the appendix. |
| `expected` | yes | Verbatim expected result, or `null` when not stated. |
| `evidence` | yes | Evidence IDs the experiment names. |
| `evaluates` | no | Claim IDs from a "use this to evaluate claim (C1)" line; checked against `claims[].experiments`. |
| `interactive` | no | `true` for manual, non-scripted experiments. |

## `findings[]`

| Field | Required | Notes |
|---|---|---|
| `id` | yes | Unique per map, e.g. `V-1`. |
| `severity` | yes | `critical`, `warning`, `note`, `strength` — see the review rubric. |
| `category` | yes | Slug from the review rubric. |
| `targets` | yes | Claim, experiment and evidence IDs involved; `[]` for appendix-wide findings. When one finding names both ends of a link, the page draws that link in the finding's severity colour. |
| `summary` | yes | One sentence, your words. |
| `detail` | no | Consequence for an evaluator; prefix uncertain inferences with "Uncertain:". |
| `citations` | yes | `[{ page, quote }]`, quotes verbatim; may be empty only for structural findings. |
