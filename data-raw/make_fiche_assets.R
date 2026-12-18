# data-raw/make_fiche_assets.R
#
# Bundles the offline assets used by inst/extdata/indica_fi_5.Rmd:
#   * Chart.js (inlined into the HTML so fiches work offline / when moved)
#   * simplified NUTS boundaries (1:60M, EPSG:3035) for the quintile maps
#
# Run once from the package root, then commit the files in inst/extdata.
# Without these files the fiche still works: it downloads them on first use
# and caches them in tools::R_user_dir("convergEU", "cache").
#
# Add to .Rbuildignore:  ^data-raw$
# Suggested DESCRIPTION additions (Suggests): sf, ggiraph, jsonlite, htmltools, rmarkdown

out_dir <- file.path("inst", "extdata")
stopifnot(dir.exists(out_dir))

# ---- Chart.js (MIT licence: keep the header comment) -----------------------
chartjs_version <- "4.4.1"
utils::download.file(
  sprintf("https://cdnjs.cloudflare.com/ajax/libs/Chart.js/%s/chart.umd.min.js", chartjs_version),
  file.path(out_dir, "chart.umd.min.js"), mode = "wb")

# ---- NUTS boundaries ---------------------------------------------------------
# Same preparation as prep_geo() in the Rmd: columns code, name, geometry; EPSG:3035.
prep_geo <- function(g) {
  id <- if ("NUTS_ID" %in% names(g)) g$NUTS_ID else g$geo
  nm <- if ("NAME_LATN" %in% names(g)) g$NAME_LATN else id
  g  <- sf::st_sf(code = as.character(id), name = as.character(nm), geometry = sf::st_geometry(g))
  g  <- sf::st_transform(g, 3035)
  suppressWarnings(sf::st_make_valid(g))
}

geo_sets <- list(
  list(level = 0, year = 2016),   # countries: 2016 still includes the UK (EU28 fiches)
  list(level = 2, year = 2021),   # memStates = 'NUTS2_2021'
  list(level = 2, year = 2024)    # memStates = 'NUTS2_2024'
)

for (gs in geo_sets) {
  g <- eurostat::get_eurostat_geospatial(output_class = "sf", resolution = "60",
                                         nuts_level = gs$level, year = as.character(gs$year))
  g <- prep_geo(g)
  fn <- file.path(out_dir, sprintf("geo_nuts%d_%d_60M.rds", gs$level, gs$year))
  saveRDS(g, fn, compress = "xz")
  message(sprintf("%s: %d units, %.0f KB", basename(fn), nrow(g), file.info(fn)$size / 1024))
}

# Check total size against CRAN's 5 MB guidance
message(sprintf("inst/extdata total: %.1f MB",
                sum(file.info(list.files(out_dir, full.names = TRUE))$size) / 1024^2))
