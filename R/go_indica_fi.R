#' Create an indicator fiche for a given aggregation of countries.
#'
#' An auxiliary function to compile a rmarkdown file to produce the indicator fiche in
#' html format within the output directory.
#'
#' Note that most of function arguments are passed as strings of characters
#' instead of object names. For example, if the object of a dataset
#' in the workspace is myTB, the parameter is set like  workDF='myTB'
#' instead of workDF=myTB as one may expect.
#' Furthermore, the dataset must be complete, that is without missing values
#' (a column 'EU27_2020' with the weighted EU average, shown for context only,
#' may have gaps).
#' The redesigned fiche (\code{memStates = 'quintiles_2026'}) is a single self-contained
#' HTML file that works offline once rendered; older templates may need an Internet
#' connection to render maps. The fiches have been tested with the browsers
#' Mozilla Firefox and Google Chrome.
#'
#' @param time_0 starting time.
#' @param time_t ending time.
#' @param timeName name of the variable containing times (years).
#' @param workDF name (string) of the dataset in the global environment containing
#'                    all countries contributing to average.
#' @param indicaT name of the  considered indicator.
#' @param indiType type of indicator "lowBest" or "highBest" (default).
#' @param seleMeasure set of measures of convergence; this is a
#'            subset of the following collection of strings: "beta","delta",
#'             "gamma","sigma"; "all" is a shortcut for the whole set.
#' @param seleAggre  selection of member states, default 'EU27' ('custom'
#'                    if not pre-coded).
#' @param x_angle axis orientation for time labels, default 45.
#' @param data_res_download  should data and results be written for analysts, default FALSE.
#'        Used by the redesigned fiche: when TRUE, a folder
#'        \code{<outFile>_outputs} is created in \code{outDir} with all tables (CSV and
#'        Excel, coloured pattern sheet if 'openxlsx' is installed), the maps and the
#'        dynamics, summary and boxplot charts (PNG, and SVG if 'svglite' is installed),
#'        plus \code{<outFile>-workspace.RData} containing \code{out_packed_list}
#'        (parameters, results, tables and ggplot objects). When FALSE only the HTML
#'        fiche is written, which suits interactive uses such as a Shiny app.
#'        Older templates ignore this argument.
#' @param auth  author of this report, default 'Eurofound'.
#' @param dataNow date of production of this country fiche, default is
#'                 current time.
#' @param outFile name of the output file (without path), without extension.
#' @param outDir  output directory, eventually not existing (only one level allowed).
#' @param workTB   a tibble containing data.
#' @param selfContained  TRUE for one self-contained HTML file, FALSE for an HTML file
#'        plus supporting files. NA (default) lets the template decide: the
#'        redesigned fiche is self-contained, older templates are not (as before).
#' @param eige_layout TRUE if the EIGE layout is desired
#' @param memStates fiche template: 'quintiles_2026' (default, redesigned fiche),
#'        'quintiles', 'default', 'custom', 'NUTS2_2021' or 'NUTS2_2024'.
#' @return a list with the usual three components: \code{res}, the path of the rendered
#'   HTML file; \code{msg}; and \code{err}, NULL on success or a string describing the
#'   problem. The function does not stop on errors, so it can be called safely from a
#'   Shiny app: check \code{is.null(result$err)}.
#'
#' @references{\url{https://www.eurofound.europa.eu/system/files/2022-04/introduction-to-the-convergeu-package-0.6.4-tutorial-v2-apr2022.pdf}}
#'
#' @export
#'
go_indica_fi <-  function(
  time_0 = NA,
  time_t = NA,
  timeName = NA,
  workDF = NA ,
  indicaT = NA, # 'emp_20_64_MS'
  indiType = c('highBest','lowBest')[1],
  seleMeasure = "all",
  seleAggre = 'EU27',
  x_angle =  45,
  data_res_download =  FALSE,
  auth = 'Eurofound',
  dataNow =  Sys.time(),
  outFile = NA,
  outDir = NA,
  workTB = NULL,
  selfContained = NA,
  eige_layout = FALSE,
  memStates = 'quintiles_2026'
){
  # errors are returned in $err (convergEU convention) instead of stopping,
  # so that interactive callers such as a Shiny app keep running
  fail <- function(msg) {
    obj_out <- convergEU_glb()$tmpl_out
    obj_out$err <- msg
    obj_out
  }
  if(is.na(workDF) & (!is.null(workTB))){
    curTB <-  workTB
  }else if(!is.na(workDF) & is.null(workTB)){
    if (!exists(workDF, envir = .GlobalEnv)) {
      return(fail(paste0("Error: dataset '", workDF, "' not found in the global environment.")))
    }
    curTB <- get(workDF,envir = .GlobalEnv)
    workTB <- curTB
  }else{
    return(fail("Error while specifying data: give either workDF (a name) or workTB (a tibble), not both."))
  }
  # check missing values only where they matter: the weighted EU average (EU27_2020),
  # shown in the fiche for context only, may have gaps
  na_check_cols <- setdiff(names(curTB), "EU27_2020")
  if( any(!stats::complete.cases(curTB[, na_check_cols, drop = FALSE]))){
    return(fail(paste("Error: one or more missing values (NAs) in the dataframe. ",
                      "Please perform imputation of missing values (NA) before making fiches.")))
  }
  #
  # ---- choose the template --------------------------------------------------
  EUst <- c('EU27_2020', 'EU27', 'EU28', 'EU27_2019', 'EU25', 'EA19', 'EU12', 'EU15')
  template <- if (eige_layout) {
    "indica_fi_2_eige.Rmd"
  } else {
    switch(memStates,
           quintiles_2026 = if (seleAggre %in% EUst) "indica_fi_EU27.Rmd" else NA,
           #quintiles      = if (seleAggre %in% EUst) "indica_fi_3.Rmd" else NA,
           #default        = if (seleAggre %in% EUst) "indica_fi_21.Rmd" else NA,
           custom         = "indica_fi_4.Rmd",
           NUTS2_2021     = "indica_fi_4.Rmd",
           NUTS2_2024     = "indica_fi_NUTS2_2024.Rmd",
           NA)
  }
  if (is.na(template)) {
    return(fail(paste0("Error: no fiche template for memStates = '", memStates, "' with seleAggre = '",
                       seleAggre, "'. Use one of ", paste(EUst, collapse = ", "), " or memStates = 'custom'.")))
  }
  sourceFile1 <- system.file("extdata", template, package = "convergEU")
  if (!nzchar(sourceFile1)) {
    return(fail(paste0("Error: template '", template, "' not found in the installed convergEU package.")))
  }
  new_fiche <- template == "indica_fi_EU27.Rmd"
  #
  # ---- output names and folder ---------------------------------------------------
  if (is.na(outFile)) {
    outFile <- paste0("indica-fi-", seleAggre, "-", indicaT, "-", time_0, "-", time_t)
  }
  outFile2 <- paste0(outFile, ".html")
  if (is.na(outDir)) {
    outDir <- file.path(getwd(), "out_dir_counvergEU")
  }
  if (!dir.exists(outDir) && !dir.create(outDir, showWarnings = FALSE)) {
    return(fail(paste0("Error: the output directory '", outDir, "' could not be created.")))
  }
  outPF <- file.path(outDir, outFile2)
  #
  # ---- copy the template (rendered from outDir) ----------------------------------
  sourcePF1 <- file.path(outDir, template)
  file.copy(from = sourceFile1, to = sourcePF1, overwrite = TRUE,
            recursive = FALSE, copy.mode = TRUE, copy.date = FALSE)
  #
  # ---- supporting files: only the older templates need them next to the Rmd -------
  # (the redesigned fiche finds its logo, pattern pictures, Chart.js and map
  #  boundaries in the installed package by itself)
  if (!new_fiche) {
    support <- c("EUF.css", "eurofound.jpg",
                 "beta_convergence.png", "coef_of_variation.png", "delta_convergence.png",
                 "standard_deviation.png", "legend.png",
                 "gg_patt_conv_annotated.png", "gg_patt_div_annotated.png", "gg_patt_same_annotated.png",
                 "eige_logo-share.jpg", "white_rectangle.png",
                 "indica_fi_2_sigma.Rmd", "indica_fi_2_beta.Rmd", "indica_fi_2_nobeta.Rmd",
                 "indica_fi_2_delta.Rmd", "indica_fi_2_gamma.Rmd")
    for (f in support) {
      src <- system.file("extdata", f, package = "convergEU")
      if (nzchar(src)) {
        file.copy(from = src, to = file.path(outDir, f), overwrite = TRUE,
                  recursive = FALSE, copy.mode = TRUE, copy.date = FALSE)
      }
    }
  }
  #
  # ---- output options -----------------------------------------------------------
  # NA: the redesigned fiche keeps its own settings (self-contained, no MathJax);
  #     older templates keep the previous default (not self-contained).
  if (is.na(selfContained)) selfContained <- if (new_fiche) NA else FALSE
  myOutOpt <- if (is.na(selfContained)) {
    NULL
  } else if (new_fiche) {
    list(self_contained = selfContained)
  } else if (selfContained) {
    list(self_contained = TRUE, mathjax = "default")
  } else {
    list(self_contained = FALSE, mathjax = "local")
  }
  #
  # ---- render -------------------------------------------------------------------
  # errors raised while the fiche is computed (e.g. a year missing from the data)
  # are caught and returned in $err
  res <- tryCatch(rmarkdown::render(sourcePF1,
                    params = list(
                      dataNow = dataNow,
                      workingDF = workDF,
                      time_0 = time_0,
                      time_t = time_t,
                      timeName = timeName,
                      indiType = indiType,
                      indicaT = indicaT,
                      seleMeasure = seleMeasure,
                      seleAggre = seleAggre,
                      x_angle =  x_angle,
                      data_res_download =  data_res_download,
                      auth = auth,
                      outFile = outFile,
                      outDir = outDir,
                      workTB = workTB,
                      memStates = memStates
                    ),
                    output_options = myOutOpt,
                    output_file = outPF,
                    encoding = "UTF-8",
                    quiet = TRUE),
    error = function(e) e)
  if (inherits(res, "error")) {
    return(fail(paste("Error while rendering the fiche:", conditionMessage(res))))
  }
  obj_out <- convergEU_glb()$tmpl_out
  obj_out$res <- res
  obj_out
}
