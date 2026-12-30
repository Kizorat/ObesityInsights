# Prima ispezione del file grezzo, prima di qualunque trasformazione.
# Ordine degli script: ispezione_iniziale.R -> origine_dati.R -> data_quality.R ->
# descrizione_dataset_finale.R -> statistiche_descrittive.R -> analisi_dipendenza.R
# Qui emergono le incoerenze fra il tipo delle variabili e i valori osservati che portano
# a chiedersi da dove vengano i dati (verifica in origine_dati.R).
if (!requireNamespace("here", quietly = TRUE)) {
  install.packages("here", repos = "https://cloud.r-project.org")
}
source(here::here("analisi_descrittiva", "setup.R"))

df_raw <- load_raw_data()
dir_fig <- here::here("output", "figures", "ispezione")

dim(df_raw) # numero di righe e colonne
str(df_raw) # tipo di ciascuna colonna
head(df_raw, 3) # prime 3 righe
# Ultime 3 righe: a differenza delle prime, hanno valori con molte cifre decimali.
# Le stampo come data frame a piena precisione, perché la stampa di una tibble arrotonda e li nasconderebbe
print(as.data.frame(tail(df_raw, 3)), digits = 10)
dplyr::glimpse(df_raw) # anteprima compatta di tutte le colonne

# Coerenza fra il tipo delle variabili e i valori osservati.
# FCVC, NCP, CH2O, FAF e TUE sono domande del questionario a risposta chiusa: per tipo
# sono variabili discrete ordinali, quindi la loro tabella di frequenze dovrebbe avere 3 o 4 modalità
scale_q <- get_questionnaire_scales()

cat("\nScale del questionario: modalità attese contro valori distinti osservati\n")
print(data.frame(
  variabile = names(scale_q),
  modalita_attese = lengths(scale_q),
  valori_distinti = sapply(names(scale_q), function(v) length(unique(df_raw[[v]]))),
  pct_non_interi = sapply(names(scale_q), function(v) pct_non_integer(df_raw[[v]])),
  row.names = NULL
))

# Per risposte discrete anche i quartili dovrebbero cadere su valori interi
cat("\nQuartili delle scale del questionario\n")
print(round(t(sapply(df_raw[names(scale_q)], quantile, probs = c(0.25, 0.5, 0.75))), 3))

# Altezza e peso dichiarati da chi compila hanno al più 2 decimali (metri) e 1 decimale (kg)
cat("\nCifre decimali di Height\n")
print(table(cifre_decimali = count_decimals(df_raw$Height)))
cat("\nCifre decimali di Weight\n")
print(table(cifre_decimali = count_decimals(df_raw$Weight)))

# Istogrammi delle scale sul file grezzo: picchi sui valori interi e, fra un intero e l'altro,
# un tappeto di valori intermedi che una domanda a risposta chiusa non può produrre
for (v in names(scale_q)) {
  salva_png(paste0("istogramma_grezzo_", v, ".png"), dir = dir_fig, disegna = function() {
    hist(df_raw[[v]], breaks = 40, col = colori["blu"], border = "white",
         main = paste("Valori di", v, "nel file grezzo"), xlab = v, ylab = "frequenza assoluta")
  })
}
