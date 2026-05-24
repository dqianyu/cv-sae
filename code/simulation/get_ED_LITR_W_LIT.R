# =============================================================================
# get_ED_LITR_W_LIT.R — reproduce Zambia 2024 DHS real-data inputs from scratch.
#
# Downloads the 2024 Zambia DHS via the DHS API (`rdhs`), processes the
# `ED_LITR_W_LIT` indicator (proportion of women who are literate), and
# builds the cluster info + admin info objects that the real-data analysis
# scripts expect.
#
# Writes (one-time):
#   Zambia_data/ED_LITR_W_LIT/2024/basic.Rdata        (geo, polygons, admin/cluster info)
#   Zambia_data/ED_LITR_W_LIT/2024/ED_LITR_W_LIT.qs   (processed indicator data)
#
# Prerequisites
#   1. Register at https://dhsprogram.com, create a project, and request
#      access to the *2024 Zambia DHS*. Approval typically takes 1–2 days.
#   2. Fill in DHS_EMAIL and DHS_PROJECT below.
#   3. Packages: rdhs, surveyPrev (richardli/surveyPrev), SUMMER, qs, here
#
# Usage
#   Rscript code/simulation/get_ED_LITR_W_LIT.R
# =============================================================================

library(rdhs)
library(surveyPrev)
library(SUMMER)
library(qs)
library(here)

# -----------------------------------------------------------------------------
# USER CONFIG — fill in your DHS credentials
# -----------------------------------------------------------------------------
DHS_EMAIL   <- "your.email@example.com"
DHS_PROJECT <- "Your DHS Project Name"          # exact name as registered at DHS
CACHE_DIR   <- here::here("Zambia_data", "_dhs_cache")

country     <- "Zambia"
year        <- 2024
indicator   <- "ED_LITR_W_LIT"                  # women's literacy

out_dir <- here::here("Zambia_data", indicator, as.character(year))
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)
dir.create(CACHE_DIR, showWarnings = FALSE, recursive = TRUE)

# -----------------------------------------------------------------------------
# 1. DHS API credentials (run once per machine)
# -----------------------------------------------------------------------------

rdhs::set_rdhs_config(email = DHS_EMAIL,
                      project = DHS_PROJECT)
# -----------------------------------------------------------------------------
# 2. Download survey + process indicator
#    surveyPrev::getDHSdata pulls the Women's individual recode (IR) file;
#    getDHSindicator extracts the literacy outcome with strata, weights, etc.
# -----------------------------------------------------------------------------
dhsData <- surveyPrev::getDHSdata(
  country   = country,
  indicator = indicator,
  year      = year
)

data <- surveyPrev::getDHSindicator(
  Rdata     = dhsData,
  indicator = indicator
)
# `data` is a long data frame: cluster, strata, value (0/1), weight, etc.

# -----------------------------------------------------------------------------
# 3. Cluster GPS 
# -----------------------------------------------------------------------------

geo <- getDHSgeo(country = country, year = year)

# -----------------------------------------------------------------------------
# 4. Admin polygons
#    Prefer the pre-saved Zambia_data/poly.adm.RData (province + district
#    boundaries from the 2022 Zambia census); otherwise fall back to GADM
#    via the `geodata` package.
# -----------------------------------------------------------------------------
poly_file <- here::here("Zambia_data", "poly.adm.RData")
if (file.exists(poly_file)) {
  load(poly_file)                # supplies: poly.adm1, poly.adm2
  message("Loaded polygons from ", poly_file)
} else {
  if (!requireNamespace("geodata", quietly = TRUE))
    stop("Install `geodata` or provide Zambia_data/poly.adm.RData manually.")
  poly.adm1 <- sf::st_as_sf(geodata::gadm(country = "ZMB", level = 1, path = tempdir()))
  poly.adm2 <- sf::st_as_sf(geodata::gadm(country = "ZMB", level = 2, path = tempdir()))
}

# -----------------------------------------------------------------------------
# 5. Cluster info + admin info via surveyPrev helpers
# -----------------------------------------------------------------------------
cluster.info <- surveyPrev::clusterInfo(
  geo       = geo,
  poly.adm1 = poly.adm1,
  poly.adm2 = poly.adm2
)

admin.info1 <- surveyPrev::adminInfo(
  poly.adm = poly.adm1,
  admin    = 1,
  by.adm   = "NAME_1"
)

admin.info2 <- surveyPrev::adminInfo(
  poly.adm     = poly.adm2,
  admin        = 2,
  by.adm       = "NAME_2",
  by.adm.upper = "NAME_1"
)

# -----------------------------------------------------------------------------
# 6. Save
# -----------------------------------------------------------------------------
save(
  geo,
  poly.adm1, poly.adm2,
  cluster.info,
  admin.info1, admin.info2,
  file = file.path(out_dir, "basic.Rdata")
)

qs::qsave(data, file.path(out_dir, paste0(indicator, ".qs")))

cat(
  "Wrote:\n",
  "  ", file.path(out_dir, "basic.Rdata"), "\n",
  "  ", file.path(out_dir, paste0(indicator, ".qs")), "\n",
  sep = ""
)
