# install_github("richardli/surveyPrev", force = TRUE)
# install_github("richardli/SUMMER")


library(surveyPrev)
library(SUMMER)
library(patchwork)
library(ggplot2)
library(tidyr)
library(dplyr)
library(purrr)
library(here)


# ── Paths ────────────────────────────────────────────────────────────────────
main_path <- here::here()
data_path <- here("Zambia_data")
res_path  <- here("Zambia_results")


# ── Load data ────────────────────────────────────────────────────────────────
pop_cluster_set <- readRDS(here(data_path, "pop_cluster_set.rds"))
load(here(data_path, "poly.adm.RData"))


# Load GATES basic.Rdata for XX and other objects
source_path <- "/Users/qianyudong/Dropbox/binary_code/pcg/GATES"
results_path <- file.path(source_path, "Gates-results/Results", "Zambia", 2024)
load(file.path(results_path, "basic.Rdata"))


# ── Source helpers ───────────────────────────────────────────────────────────
source(here("code","helpers", "helper.R"))


# ── DHSFACT for Zambia (from get_worldpop_base_ZM.R) ────────────────────────
DHSEA_zm22 <- data.frame(
  admin1.name = c(
    "Central","Copperbelt","Eastern","Luapula","Lusaka",
    "Muchinga","Northern","North-Western","Southern","Western"
  ),
  EA_DHS = c(4264, 4433, 4796, 3225, 4919, 2298, 3246, 2098, 4221, 3270),
  row.names = NULL
)


DHSPOP_zm22 <- data.frame(
  admin1.name = c("Central","Copperbelt","Eastern","Luapula","Lusaka",
                  "Muchinga","Northern","North-Western","Southern","Western"),
  pop_DHS     = c(145260, 483324,  92843,  77356, 622792,
                  51128,  79137, 115835, 165803,  64412)
)


DHSFACT <- left_join(DHSEA_zm22, DHSPOP_zm22, by = "admin1.name")


pop_filtered <- pop_cluster_set[pop_cluster_set$population > 1, ]

# ── Set dataset version ──────────────────────────────────────────────────────
d <- "LIT-3050"
dir.create(here(data_path, d), recursive = TRUE)
dir.create(here(res_path,  d), recursive = TRUE)


# ── Filter and select clusters ───────────────────────────────────────────────


res  <- select_top_clusters_by_EA_DHS(pop_filtered, DHSFACT)
temp <- res$kept


# ── Quick summaries ──────────────────────────────────────────────────────────
length(unique(temp$NAME_1))
length(unique(temp$admin2.name.full))
hist(temp$population, breaks = 100)




# ── Build admin info (initial, for FH model) ─────────────────────────────────
load(here(data_path, "poly.adm.RData"))
admin.info1 <- adminInfo(poly.adm = poly.adm1, admin = 1, by.adm = "NAME_1")
admin.info2 <- adminInfo(poly.adm = poly.adm2, admin = 2,
                         by.adm = "NAME_2", by.adm.upper = "NAME_1")


cluster.info <- surveyPrev::clusterInfo(geo=geo,
                                        poly.adm1=poly.adm1,
                                        poly.adm2=poly.adm2)


# ── Load one indicator from GATES and fit admin-2 FH model ──────────────────
indicator <-"ED_LITR_W_LIT" #"RH_DELA_C_SKP"
qfile <- file.path(results_path, paste0(indicator, ".qs"))
ind_data <- qs::qread(qfile)
ind_data <- ind_data[rowSums(is.na(ind_data)) == 0, ]


fh_ad1 <- fhModel(
  data         = ind_data,
  cluster.info = cluster.info,
  admin.info   = admin.info1,
  admin        = 1,
  model        = "bym2",
  aggregation  = FALSE,
  var.fix      = TRUE
)





# ── Extract admin-2 prevalences as p.eta for truth generation ────────────────


fh_ad2 <- fhModel(
  data         = ind_data,
  cluster.info = cluster.info,
  admin.info   = admin.info2,
  admin        = 2,
  model        = "iid",
  aggregation  = FALSE,
  var.fix      = TRUE
)



p.eta_d <- fh_ad2$res.admin2 %>%
  dplyr::select(admin2.name.full, p.eta = mean) %>%
  tidyr::separate(admin2.name.full,
                  into = c("NAME_1", "NAME_2"),
                  sep = "_", extra = "merge", fill = "right")



full <- getFull2(temp = temp, p.eta = p.eta_d, rho = 0.00001,
                 population = 100) #
full_betabino <- getBernoulli(full = full)
truth <- getTruth(full = full)






# ── Generate truth via BYM2 simulation ───────────────────────────────────────
admin.info1 <- adminInfo(poly.adm = poly.adm1, admin = 1, by.adm = "NAME_1")
admin.info2 <- adminInfo(poly.adm = poly.adm2, admin = 2,
                         by.adm = "NAME_2", by.adm.upper = "NAME_1")

# Admin-2 spatial random effects
p.eta <- getBYM2_rst(ifelse(admin.info2$mat == 0, 0, 1), tau = 8, phi = 4/5)$b
p.eta_d <- data.frame(NAME_1 = colnames(p.eta), p.eta = p.eta[1, ])
p.eta_d <- p.eta_d %>%
  separate(NAME_1, into = c("NAME_1", "NAME_2"), sep = "_", extra = "merge", fill = "right")

# Admin-1 spatial random effects
p.eta1 <- getBYM2_rst(ifelse(admin.info1$mat == 0, 0, 1), tau = 2, phi = 4/5)$b
p.eta_d1 <- data.frame(NAME_1 = colnames(p.eta1), p.eta1 = p.eta1[1, ])

p.eta_d <- p.eta_d %>%
  left_join(p.eta_d1, by = "NAME_1") %>%
  mutate(p.eta = expit(p.eta + p.eta1))

full <- getFull2(temp = temp, p.eta = p.eta_d, rho = 0.00001,
                 population = round(temp$population))
full_betabino <- getBernoulli(full = full)
truth <- getTruth(full = full)




# ── Extract admin-1 prevalences as p.eta for truth generation ────────────────
p.eta_d <- fh_ad1$res.admin1 %>%
  dplyr::select(NAME_1=admin1.name, p.eta = mean)


full <- getFull(temp = temp, p.eta = p.eta_d, rho = 0.00001,
                 population = 100) #
full_betabino <- getBernoulli(full = full)
truth <- getTruth(full = full)






# ── Admin info with population weights ───────────────────────────────────────
admin1_pop <- full %>%
  dplyr::select(admin1.name = "NAME_1", population = eh) %>%
  distinct()


admin2_pop <- full %>%
  dplyr::select(admin1.name = "NAME_1", admin2.name = "NAME_2", population = eh2) %>%
  distinct()
admin2_pop$admin2.name.full <- paste0(admin2_pop$admin1.name, "_", admin2_pop$admin2.name)


admin.info1 <- adminInfo(poly.adm = poly.adm1, admin = 1,
                         by.adm = "NAME_1", agg.pop = admin1_pop)


admin.info2 <- adminInfo(poly.adm = poly.adm2, admin = 2,
                         by.adm = "NAME_2", by.adm.upper = "NAME_1",
                         agg.pop = admin2_pop)




# ── Save ─────────────────────────────────────────────────────────────────────
save(temp, poly.adm1, poly.adm2, full, truth, p.eta_d,
     admin.info1, admin.info2, file = here(data_path, d, "basic.RData"))
