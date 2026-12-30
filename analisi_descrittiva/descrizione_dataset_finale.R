# Scheda delle variabili del dataset preparato: tipo, valori osservati nei
# questionari e indici leciti. Eseguire dopo data_quality.R.
if (!requireNamespace("here", quietly = TRUE)) {
  install.packages("here", repos = "https://cloud.r-project.org")
}
source(here::here("analisi_descrittiva", "setup.R"))

df <- load_features()
quest <- df[df$origine == "questionario", ]

cat("\nRighe per origine e target\n")
print(addmargins(table(df$origine, target = df$target)))

descrizioni <- c(
  Gender = "sesso", Age = "età (anni)", Height = "altezza (m)", Weight = "peso (kg)",
  BMI = "indice di massa corporea (kg/m²), derivato", family_history_with_overweight =
    "familiari in sovrappeso", FAVC = "consumo frequente di cibi ipercalorici",
  FCVC = "frequenza di consumo di verdure", NCP = "numero di pasti principali",
  CAEC = "cibo fuori pasto", SMOKE = "fumo", CH2O = "acqua bevuta al giorno",
  SCC = "monitoraggio delle calorie", FAF = "frequenza di attività fisica",
  TUE = "tempo davanti a dispositivi elettronici", CALC_gruppo = "consumo di alcol (accorpato)",
  MTRANS_gruppo = "mezzo di trasporto (accorpato)", target = "obesità di tipo II"
)
tipo <- function(v) {
  if (v %in% get_quantitative_vars()) return("quantitativa continua")
  if (v %in% get_ordinal_vars()) return("qualitativa ordinale")
  if (nlevels(quest[[v]]) == 2) "qualitativa nominale binaria" else "qualitativa nominale"
}
indici_leciti <- c("quantitativa continua" = "media, mediana, varianza, quantili, forma",
                   "qualitativa ordinale" = "moda, mediana, quantili",
                   "qualitativa nominale binaria" = "moda", "qualitativa nominale" = "moda")
valori <- function(v) {
  x <- quest[[v]]
  if (v %in% get_quantitative_vars()) return(paste(round(min(x), 2), "–", round(max(x), 2)))
  paste(names(table(x))[table(x) > 0], collapse = ", ")
}

scheda <- data.frame(
  variabile = names(descrizioni), descrizione = unname(descrizioni),
  tipo = sapply(names(descrizioni), tipo),
  valori_nei_questionari = sapply(names(descrizioni), valori), row.names = NULL
)
scheda$indici_leciti <- unname(indici_leciti[scheda$tipo])
cat("\nScheda delle variabili\n")
print(scheda, right = FALSE)
save_processed(scheda, "scheda_variabili")
