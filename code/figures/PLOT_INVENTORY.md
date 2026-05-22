# Plot Code Clean: Plot Inventory

This file lists the plots that can be generated from `code/plotcode_clean`.

## In-use marker

- `[IN USE]` means the plot is saved with `file.path(CONFIG$plot_dir, paste0(...))`.
- `[OTHER SAVE]` means the plot is saved to `CONFIG$plot_dir` but **not** with `paste0(...)`.

## Plot list (by plot name)

| Plot name (output file) | Status | Data used |
|---|---|---|
| `{d}score_scatter_national.pdf` | `[IN USE]` | `S0`, `S1`, `D1`, `L1`, `D2`, `L2` |
| `{d}score_scatter_national_cluster.pdf` | `[IN USE]` | `S0`, `S1`, `D1`, `L1`, `D2`, `L2` |
| `{d}score_scatter_national_2f.pdf` | `[IN USE]` | `S0`, `S1`, `D1`, `L1`, `D3`, `L3` |
| `{d}OR_com_cvcluster.pdf` | `[IN USE]` | `S0`, `S1`, `D1`, `L1`, `D2`, `L2` |
| `{d}OR_com_cvhousehold.pdf` | `[IN USE]` | `S0`, `S1`, `D1`, `L1`, `D2`, `L2` |
| `{d}bd_diff_nntl.pdf` | `[IN USE]` | `S0`, `S1`, `D1`, `L1`, `D2`, `L2`, `D3`, `L3`, `LVAR`, `Lvarcov` |
| `{d}bd_diff_nntl_cluster.pdf` | `[IN USE]` | `S0`, `S1`, `D1`, `L1`, `D2`, `L2`, `LVAR`, `Lvarcov` |
| `{d}bd_diff_subntl.pdf` | `[IN USE]` | `S0`, `S1`, `D1`, `L1`, `D2`, `L2`, `LVAR`, `Lvarcov` |
| `{d}bd_diff_subntl_cluster.pdf` | `[IN USE]` | `S0`, `S1`, `D1`, `L1`, `D2`, `L2`, `LVAR`, `Lvarcov` |
| `{d}score_hist_sub_cluster.pdf` | `[IN USE]` | `S0`, `S1`, `D1`, `L1`, `D2`, `L2` |
| `{d}theo3_national.pdf` | `[IN USE]` | `S0`, `S1`, `D1`, `L1`, `D2`, `L2`, `O1`, `O10`, `LVAR`, `Lvarcov` |
| `{d}theo3_national_cluster.pdf` | `[IN USE]` | `S0`, `S1`, `D1`, `L1`, `D2`, `L2`, `O1`, `O10`, `LVAR`, `Lvarcov` |
| `theo3_national.pdf` | `[OTHER SAVE]` | `S0`, `S1`, `D1`, `L1`, `D2`, `L2`, `O1`, `O10`, `LVAR`, `Lvarcov` |
| `loao.pdf` | `[OTHER SAVE]` | `O1`, `D1`, `D3` |

## Notes

- `plot_path.R` sets paths/config (including `CONFIG$plot_dir`) and does not create plot files directly.
- `real_data_zm_ad2_simple.R` is data-prep/analysis code and does not call `ggsave()` in this folder.
- `{d}` is the run/date prefix variable used in scripts (for example: `"LIT-3050"`).
