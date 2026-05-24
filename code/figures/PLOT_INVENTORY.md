### Figures

Every script in `code/figures/{reusable,one_off,real_data}/` starts with
`source(here::here("code", "figures", "_setup.R"))` and a `PRE-SPECIFICATION`
block. Set `d` and any other knobs at the top, then `Rscript` the file.
Rendered PDFs / PNGs go to `plot/`.


## Manuscript figure cross-reference

| § | Topic | Script | d / arg | Output |
|---|---|---|---|---|
| Main §4.1 | Literacy map | `figures/real_data/map_ad1_ad2.R` | — | `zm_ad1ad2map.png` |
| Main §4.2 | Sim 50×30 intervals | `figures/one_off/zm_ad1_int_sim.R` | LIT-3050 | `zm_ad1_int_sim.pdf` |
| Main §4.2 | Sim 50×30 bd-diff nat'l | `figures/reusable/bd_diff_nntl.R` | LIT-3050 | `LIT-3050bd_diff_nntl.pdf` |
| Main §4.2 | Sim 50×30 bd-diff sub | `figures/reusable/bd_diff_subntl.R` | LIT-3050 | `LIT-3050bd_diff_subntl.pdf` |
| Main §4.2 | Sim 50×30 LOAO | `figures/one_off/loao.R` | LIT-3050 | `loao.pdf` |
| Main §4.3 | Real-data analysis | `figures/real_data/real_data_zm_simple_plot_only.R` | — | `int_real6.pdf`, `final_plot_real1.pdf` |
| Supp §S2 sc1 | score scatter | `figures/reusable/score_scatter.R` | LIT-3050 | `LIT-3050score_scatter_national.pdf` |
| Supp §S2 sc1 | theo3 bound | `figures/one_off/theo3_national_new.R` | LIT-3050 | `theo3_national_new.pdf` |
| Supp §S3 sc2 | naive-CV bound | `figures/one_off/bd_plot.R` | LIT-3050 | `bd_plot.pdf` |
| Supp §S4 sc3 | bd-diff cluster | `figures/reusable/bd_diff_nntl_cluster.R` | LIT-3050 | `LIT-3050bd_diff_nntl_cluster.pdf` |
| Supp §S4 sc3 | OR comparison | `figures/one_off/OR_com.R` | LIT-3050 | `LIT-3050OR_com_cv{cluster,household}.pdf` |
| Supp §S4 sc3 | score sc cluster | `figures/reusable/score_scatter_cluster.R` | LIT-3050 | `LIT-3050score_scatter_national_cluster.pdf` |
| Supp §S4 sc4 | score sc cluster | `figures/reusable/score_scatter_cluster.R` | LIT-3040 | `LIT-3040score_scatter_national_cluster.pdf` |
| Supp §S4 sc4 | score sc SSU | `figures/reusable/score_scatter.R` | LIT-3040 | `LIT-3040score_scatter_national.pdf` |
| Supp §S5 sc5 | 2-fold resplit | `figures/reusable/score_scatter_2f.R` | LIT-3050 + LIT-3040 | `<d>score_scatter_national_2f.pdf` |
| Supp §S6 sc6 | ad2 bd-diff w | `figures/one_off/fig_13_agg_cv.R` | LIT-3060-ad2 | `fig_13_agg_cv_{oracle,groupA}.pdf` |
| Supp §S6 sc6 | ad2 real intervals + diff | `figures/real_data/real_data_zm_simple_plot_only.R` | — | `int_real6_ad2.pdf`, `final_plot_real1_ad2.pdf` |
| Supp §S7 sc7 | LOAO ad1 IID | `figures/real_data/loao_real_int.R` | — | `zm_ad1_int.png` |
