# 1) Roda os testes do proprio preventr para estimate_risk, sem alterar nada.
# 2) Roda de novo anotando cada conta que eles pedem (entrada -> saida), para o JavaScript repetir.
# Uso: Rscript prevent-upstream.R <pasta do preventr> <saida.json>
args <- commandArgs(trailingOnly = TRUE)
raiz <- normalizePath(if (length(args) >= 1) args[[1]] else ".")
saida <- if (length(args) >= 2) args[[2]] else "prevent-upstream.json"
arquivo <- file.path(raiz, "tests", "testthat", "test-estimate_risk.R")

originais <- as.data.frame(testthat::test_local(raiz, filter = "^estimate_risk$", reporter = "summary", stop_on_failure = FALSE))
originais <- originais[, c("test", "nb", "failed", "skipped", "error")]

suppressMessages(pkgload::load_all(raiz, quiet = TRUE))
ns <- asNamespace("preventr")
reg <- new.env()
reg$casos <- list()
reg$vistos <- new.env()
reg$teste <- ""

troca <- function(nome, f) {
  unlockBinding(nome, ns)
  assign(nome, f, envir = ns)
  lockBinding(nome, ns)
}
orig_prep <- get("prep_terms", ns)
orig_run <- get("run_models", ns)

troca("prep_terms", function(dat, model, units = "mg/dL") {
  termos <- orig_prep(dat, model, units)
  reg$entrada <- c(as.list(as.data.frame(dat)[1, ]), list(chol_unit = units))
  reg$termos <- termos
  termos
})
troca("run_models", function(model, sex, time, pred_vals, dp = 3) {
  res <- orig_run(model, sex, time, pred_vals, dp)
  if (identical(pred_vals, reg$termos)) {
    caso <- list(
      entrada = reg$entrada, modelo = model, tempo = time,
      saida = as.list(as.data.frame(res)[1, c("total_cvd", "ascvd", "heart_failure", "chd", "stroke")])
    )
    chave <- as.character(jsonlite::toJSON(caso, auto_unbox = TRUE, digits = NA, na = "null"))
    if (is.null(reg$vistos[[chave]])) {
      reg$vistos[[chave]] <- TRUE
      reg$casos[[length(reg$casos) + 1]] <- c(list(teste = reg$teste), caso)
    }
  }
  res
})

Anota <- R6::R6Class("Anota", inherit = testthat::SilentReporter, public = list(
  start_test = function(context, test) reg$teste <- test
))
invisible(testthat::test_file(arquivo, reporter = Anota$new(), package = "preventr", load_package = "none", stop_on_failure = FALSE))

jsonlite::write_json(
  list(
    preventr = as.character(read.dcf(file.path(raiz, "DESCRIPTION"))[1, "Version"]),
    r = R.version.string,
    testes_originais = originais,
    casos = reg$casos
  ),
  saida, digits = NA, auto_unbox = TRUE, na = "null", pretty = FALSE
)
cat("testes originais:", sum(originais$nb), "expectativas,", sum(originais$failed), "falhas; contas anotadas:", length(reg$casos), "\n")
