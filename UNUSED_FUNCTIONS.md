# Helper cleanup log

Static usage audit of `code/helpers/` followed by removal of unused functions.

## Result

| Metric                              | Before | After |
|-------------------------------------|-------:|------:|
| Helper files                        |     10 |     9 |
| Function definitions                |    169 |   116 |
| Functions with zero call-sites      |     46 |     0 |

- 48 function definitions removed (46 unique names; `LS_Agg` and `get_long1` were duplicated).
- 1 file deleted: `fhModel_1030.R` (only contained `fhModel_1030`, which was unused).
- 5 additional functions removed in a second pass after cascade re-audit:
  `get_bd`, `get_bd9_combine_complex`, `get_bd9_combine_simple`, `get_bd_R`, `get_bd_combine`.
- All remaining helper files parse cleanly.

## Method

R's parser (`parse(keep.source = TRUE)`) was used to identify top-level
function assignments by name and their exact source-line ranges, so brace
nesting / strings / comments could not confuse the boundaries.

Dynamic-dispatch usages (`do.call`, `match.fun`, `get("name")()`) were checked
beforehand — only `do.call(rbind, ...)` patterns were present, so static grep
was sufficient.

Backup of the original helpers/ directory:
`/tmp/cv_sae_helpers_backup_<timestamp>/`.

## Known remaining issue

`code/helpers/get_bd_in_score_ZM.R` contains top-level demo code
(lines ~158–186) that calls `oraclee1`, `scorewithbd`, ggplot, etc. with
loose variables. Sourcing this helper standalone fails. Either wrap in a
function, guard with `if (FALSE) { ... }`, or move out of `helpers/`.
