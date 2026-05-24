
### Figures

Every script in `code/figures/{reusable,one_off,real_data}/` starts with
`source(here::here("code", "figures", "_setup.R"))` and a `PRE-SPECIFICATION`
block. Set `d` and any other knobs at the top, then `Rscript` the file.
Rendered PDFs / PNGs go to `plot/`.


## Manuscript figure cross-reference

| § | Fig | Topic | Script | d / arg | Output |
|---|---|---|---|---|---|
| Main §4.1 | — | Literacy map | `figures/real_data/map_ad1_ad2.R` | — | `zm_ad1ad2map.png` |
| Main §4.2 | — | Sim intervals | `figures/one_off/zm_ad1_int_sim.R` | LIT-3050 | `zm_ad1_int_sim.pdf` |
| Main §4.2 | — | bd-diff national | `figures/reusable/bd_diff_nntl.R` | LIT-3050 | `LIT-3050bd_diff_nntl.pdf` |
| Main §4.2 | — | bd-diff subnational | `figures/reusable/bd_diff_subntl.R` | LIT-3050 | `LIT-3050bd_diff_subntl.pdf` |
| Main §4.2 | Fig 5 | LOAO comparison | `figures/one_off/loao.R` | LIT-3050 | `loao.pdf` |
| Main §4.3 | — | Province real-data | `figures/real_data/real_data_zm_simple_plot_only.R` | — | `int_real6.pdf`, `final_plot_real1.pdf` |
| Supp §S2 | S1 | Province bias maps | — | LIT-3050 | `map1_diff.pdf` *(gap)* |
| Supp §S2 | S2 | Score scatter vs oracle | `figures/reusable/score_scatter.R` | LIT-3050 | `LIT-3050score_scatter_national.pdf` |
| Supp §S2 | S3 | Error bound distribution | `figures/one_off/theo3_national_new.R` | LIT-3050 | `theo3_national_new.pdf` |
| Supp §S2 | S4 | Area CV score histograms | `figures/reusable/score_hist_sub.R` | LIT-3050 | `LIT-3050score_hist_sub.pdf` |
| Supp §S3 | S5 | Naive-CV score bound | `figures/one_off/bd_plot.R` | LIT-3050 | `bd_plot.pdf` |
| Supp §S4 | S6 | CV-PSU bd-diff | `figures/reusable/bd_diff_nntl_cluster.R` | LIT-3050 | `LIT-3050bd_diff_nntl_cluster.pdf` |
| Supp §S4 | S7 | Oracle MSE comparison | `figures/one_off/OR_com.R` | LIT-3050 | `LIT-3050OR_com_cv{cluster,household}.pdf` |
| Supp §S4 | S8 | Score scatter CV-PSU 50cl | `figures/reusable/score_scatter_cluster.R` | LIT-3050 | `LIT-3050score_scatter_national_cluster.pdf` |
| Supp §S4 | S9 | Score scatter CV-PSU 40cl | `figures/reusable/score_scatter_cluster.R` | LIT-3040 | `LIT-3040score_scatter_national_cluster.pdf` |
| Supp §S4 | S10 | Score scatter CV-SSU 40cl | `figures/reusable/score_scatter.R` | LIT-3040 | `LIT-3040score_scatter_national.pdf` |
| Supp §S5 | S11 | 2-fold resplit | `figures/reusable/score_scatter_2f.R` | LIT-3050 + LIT-3040 | `<d>score_scatter_national_2f.pdf` |
| Supp §S6.1 | S12 | District-level maps | — | LIT-3060-ad2 | *(gap)* |
| Supp §S6.1 | S13 | Ad2 CV-SSU bd-diff | `figures/one_off/fig_13_agg_cv.R` | LIT-3060-ad2 | `fig_13_agg_cv_{oracle,groupA}.pdf` |
| Supp §S6.2 | S14 | District real-data intervals | `figures/real_data/real_data_zm_simple_plot_only.R` | — | `int_real6_ad2.pdf` |
| Supp §S6.2 | S15 | District CV comparison | `figures/real_data/real_data_zm_simple_plot_only.R` | — | `final_plot_real1_ad2.pdf` |
| Supp §S7 | S16 | LOAO province IID | `figures/real_data/loao_real_int.R` | — | `zm_ad1_int.png` |
| Supp §S7 | S17 | LOAO district BYM2 | — | — | `bym2_ad2_loao_int.pdf` *(gap)* |

