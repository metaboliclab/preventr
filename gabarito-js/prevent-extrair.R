# Gera prevent-coef.json a partir de R/sysdata.rda do pacote preventr (Martin Mayer, licenca MIT).
# Nenhum coeficiente e digitado a mao. Uso:
#   Rscript prevent-extrair.R <pasta do preventr> <saida.json>
args <- commandArgs(trailingOnly = TRUE)
raiz <- if (length(args) >= 1) args[[1]] else "."
saida <- if (length(args) >= 2) args[[2]] else "prevent-coef.json"

suppressMessages(pkgload::load_all(raiz, quiet = TRUE))

rda <- file.path(raiz, "R", "sysdata.rda")
tabelas <- new.env()
load(rda, envir = tabelas)

versao <- as.character(read.dcf(file.path(raiz, "DESCRIPTION"))[1, "Version"])
sha <- strsplit(system2("sha256sum", shQuote(rda), stdout = TRUE), " ")[[1]][1]

# Nomes e ORDEM dos termos que o R multiplica, posicao a posicao, pelas linhas de cada tabela.
termos_de <- function(modelo, tempo) {
  dat <- dplyr::tibble(
    age = 50, total_c = 200, hdl_c = 45, statin = FALSE, sbp = 130, bp_tx = FALSE, dm = FALSE,
    smoking = FALSE, egfr = 90, bmi = 25, sex = "female", hba1c = 5.5, uacr = 10, zip = NA_character_
  )
  termos <- names(prep_terms(dat, modelo, "mg/dL"))
  if (tempo == "10yr") termos <- setdiff(termos, "age_squared")
  termos
}

desfechos <- c("total_cvd", "ascvd", "heart_failure", "chd", "stroke")
modelos <- list()

for (modelo in c("base", "uacr", "hba1c", "full")) {
  modelos[[modelo]] <- list()
  for (tempo in c("10yr", "30yr")) {
    tab <- as.data.frame(get(paste0(modelo, "_", tempo), envir = tabelas))
    termos <- termos_de(modelo, tempo)
    stopifnot(nrow(tab) == length(termos))

    rotulo <- setdiff(names(tab), grep("^(female|male)_", names(tab), value = TRUE))
    bloco <- list(termos = termos)
    if (length(rotulo) >= 1) bloco$rotulos <- as.character(tab[[rotulo[1]]])

    for (sexo in c("female", "male")) {
      colunas <- paste0(sexo, "_", desfechos)
      # A mesma selecao do R (starts_with(sexo)): se aparecer coluna a mais ou a menos, para aqui.
      stopifnot(identical(grep(paste0("^", sexo), names(tab), value = TRUE), colunas))
      bloco[[sexo]] <- setNames(lapply(colunas, function(cl) as.numeric(tab[[cl]])), desfechos)
    }
    modelos[[modelo]][[tempo]] <- bloco
  }
}

jsonlite::write_json(
  list(
    fonte = list(
      pacote = "preventr", autor = "Martin Mayer", licenca = "MIT", versao = versao,
      commit = Sys.getenv("PREVENTR_COMMIT"), sha256_sysdata = sha
    ),
    modelos = modelos
  ),
  saida, digits = NA, auto_unbox = TRUE, pretty = TRUE
)
cat("coeficientes:", saida, "preventr", versao, "sha256", sha, "\n")
