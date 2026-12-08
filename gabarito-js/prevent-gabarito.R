# Gabarito: roda o proprio preventr sobre perfis SINTETICOS (ficticios, sorteados com semente fixa).
# O porte em JavaScript tem de bater em todos. Uso:
#   Rscript prevent-gabarito.R <pasta do preventr> <saida.json>
args <- commandArgs(trailingOnly = TRUE)
raiz <- if (length(args) >= 1) args[[1]] else "."
saida <- if (length(args) >= 2) args[[2]] else "prevent-gabarito.json"

suppressMessages(pkgload::load_all(raiz, quiet = TRUE))
set.seed(20261208)

perfil <- function(...) {
  p <- list(
    age = 50, sex = "female", sbp = 130, bp_tx = FALSE, total_c = 200, hdl_c = 45, statin = FALSE,
    dm = FALSE, smoking = FALSE, egfr = 90, bmi = 27, hba1c = NULL, uacr = NULL, chol_unit = "mg/dL"
  )
  novo <- list(...)
  for (n in names(novo)) p[n] <- novo[n]
  p
}

sorteado <- function(sexo, idade, com_hba1c, com_uacr) {
  perfil(
    age = idade, sex = sexo,
    sbp = sample(90:180, 1), bp_tx = sample(c(TRUE, FALSE), 1),
    total_c = sample(130:320, 1), hdl_c = sample(20:100, 1), statin = sample(c(TRUE, FALSE), 1),
    dm = sample(c(TRUE, FALSE), 1), smoking = sample(c(TRUE, FALSE), 1),
    egfr = sample(15:140, 1), bmi = sample(185:399, 1) / 10,
    hba1c = if (com_hba1c) sample(45:150, 1) / 10 else NULL,
    uacr = if (com_uacr) max(0.1, round(exp(runif(1, log(0.1), log(25000))), 1)) else NULL
  )
}

perfis <- list()
junta <- function(grupo, p) perfis[[length(perfis) + 1]] <<- list(grupo = grupo, p = p)

# 4 modelos x 2 sexos x cada idade de 30 a 79.
for (com_hba1c in c(FALSE, TRUE)) for (com_uacr in c(FALSE, TRUE)) for (sexo in c("female", "male")) {
  for (idade in 30:79) junta("sorteado", sorteado(sexo, idade, com_hba1c, com_uacr))
}

# Joelhos das splines e limites das faixas.
bordas <- list(
  age = c(30, 59, 60, 79), sbp = c(90, 109, 110, 111, 180), bmi = c(18.5, 29.9, 30, 30.1, 39.9),
  egfr = c(15, 59, 60, 61, 140), total_c = c(130, 320), hdl_c = c(20, 100)
)
for (sexo in c("female", "male")) {
  for (v in names(bordas)) for (x in bordas[[v]]) {
    p <- perfil(sex = sexo, bp_tx = TRUE, dm = TRUE, hba1c = 7.1, uacr = 45)
    p[v] <- list(x)
    junta("borda", p)
  }
  for (x in c(4.5, 15)) junta("borda", perfil(sex = sexo, dm = TRUE, hba1c = x))
  for (x in c(0.1, 25000)) junta("borda", perfil(sex = sexo, uacr = x))
}

# Obrigatorio fora da faixa: sem resultado.
fora <- list(
  age = c(29, 80), sbp = c(89, 181), bmi = c(18.4, 40), egfr = c(14, 141),
  total_c = c(129, 321), hdl_c = c(19, 101)
)
for (v in names(fora)) for (x in fora[[v]]) {
  p <- perfil()
  p[v] <- list(x)
  junta("fora_obrigatorio", p)
}

# Opcional fora da faixa: ignorado, e o modelo muda.
for (x in c(4.4, 15.1)) {
  junta("fora_opcional", perfil(hba1c = x))
  junta("fora_opcional", perfil(sex = "male", hba1c = x, uacr = 30))
}
for (x in c(0, 25001)) {
  junta("fora_opcional", perfil(uacr = x))
  junta("fora_opcional", perfil(sex = "male", uacr = x, hba1c = 6.4))
}

# Colesterol em mmol/L.
for (sexo in c("female", "male")) {
  junta("mmol", perfil(sex = sexo, chol_unit = "mmol/L", total_c = 5.2, hdl_c = 1.2, statin = TRUE))
  junta("mmol", perfil(sex = sexo, chol_unit = "mmol/L", total_c = 3.36, hdl_c = 2.59, uacr = 12, hba1c = 5.9))
}

desfechos <- c("total_cvd", "ascvd", "heart_failure", "chd", "stroke")
linha <- function(t) as.list(as.data.frame(t)[1, desfechos])

casos <- lapply(perfis, function(item) {
  p <- item$p
  res <- estimate_risk(
    age = p$age, sex = p$sex, sbp = p$sbp, bp_tx = p$bp_tx, total_c = p$total_c, hdl_c = p$hdl_c,
    statin = p$statin, dm = p$dm, smoking = p$smoking, egfr = p$egfr, bmi = p$bmi,
    hba1c = p$hba1c, uacr = p$uacr, time = "both", chol_unit = p$chol_unit, quiet = TRUE
  )
  list(
    grupo = item$grupo,
    entrada = p[!vapply(p, is.null, logical(1))],
    modelo = as.character(res$risk_est_10yr$model[1]),
    r10 = linha(res$risk_est_10yr),
    r30 = linha(res$risk_est_30yr),
    problemas = as.character(res$risk_est_10yr$input_problems[1])
  )
})

# TFGe e IMC calculados pelo preventr, para conferir as contas que o sistema ja tem.
tfge <- lapply(seq_len(300), function(i) {
  cr <- sample(20:1200, 1) / 100
  idade <- sample(18:90, 1)
  sexo <- sample(c("female", "male"), 1)
  list(cr = cr, age = idade, sex = sexo, egfr = calculate_ckd_epi(cr, "mg/dL", idade, sexo, quiet = TRUE))
})
imc <- lapply(seq_len(300), function(i) {
  peso <- sample(400:1800, 1) / 10
  altura <- sample(140:200, 1)
  list(peso = peso, altura = altura, bmi = calculate_bmi(peso, altura, "metric", quiet = TRUE))
})

jsonlite::write_json(
  list(
    aviso = "Perfis SINTETICOS (ficticios), sorteados com semente fixa. Nenhum dado de paciente.",
    preventr = as.character(read.dcf(file.path(raiz, "DESCRIPTION"))[1, "Version"]),
    r = R.version.string,
    casos = casos, tfge = tfge, imc = imc
  ),
  saida, digits = NA, auto_unbox = TRUE, na = "null", pretty = FALSE
)
cat("gabarito:", length(casos), "perfis em", saida, "\n")
