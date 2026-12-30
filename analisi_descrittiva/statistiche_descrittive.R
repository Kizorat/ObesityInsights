if (!requireNamespace("here", quietly = TRUE)) {
  install.packages("here", repos = "https://cloud.r-project.org")
}
source(here::here("analisi_descrittiva", "setup.R"))

# Import e prima ispezione del dataset grezzo 
df_raw <- load_raw_data()

dim(df_raw) # numero di righe e colonne
str(df_raw) # tipo di ciascuna colonna
head(df_raw, 3) # prime 3 righe
# Ultime 3 righe: a differenza delle prime, hanno valori con molte cifre decimali.
# Le stampo come data frame a piena precisione, perché la stampa di una tibble arrotonda e li nasconderebbe
print(as.data.frame(tail(df_raw, 3)), digits = 10)
dplyr::glimpse(df_raw) # anteprima compatta di tutte le colonne

# Coerenza fra il tipo delle variabili e i valori osservati.
# FCVC, NCP, CH2O, FAF e TUE sono domande del questionario a risposta chiusa: per tipo (dispensa 2.1)
# sono variabili discrete ordinali, quindi la loro tabella di frequenze (2.2) dovrebbe avere 3 o 4 modalità
scale_q <- get_questionnaire_scales()

cat("\nScale del questionario: modalità attese contro valori distinti osservati\n")
print(data.frame(
  variabile = names(scale_q),
  modalita_attese = lengths(scale_q),
  valori_distinti = sapply(names(scale_q), function(v) length(unique(df_raw[[v]]))),
  pct_non_interi = sapply(names(scale_q), function(v) pct_non_integer(df_raw[[v]])),
  row.names = NULL
))

# Per risposte discrete anche i quartili (4.4) dovrebbero cadere su valori interi
cat("\nQuartili delle scale del questionario\n")
print(round(t(sapply(df_raw[names(scale_q)], quantile, probs = c(0.25, 0.5, 0.75))), 3))

# Altezza e peso dichiarati da chi compila hanno al più 2 decimali (metri) e 1 decimale (kg)
cat("\nCifre decimali di Height\n")
print(table(cifre_decimali = count_decimals(df_raw$Height)))
cat("\nCifre decimali di Weight\n")
print(table(cifre_decimali = count_decimals(df_raw$Weight)))

# Ricarico il dataset e aggiungo il BMI, serve solo per i grafici di questo script
df <- load_raw_data()
df$BMI <- df$Weight / (df$Height^2)

# Istogramma per ogni variabile continua (piu' il BMI)
for (v in c(get_continuous_vars(), "BMI")) {
  salva_png(paste0("hist_", v, ".png"), disegna = function() {
    hist(df[[v]], main = paste("Distribuzione di", v), xlab = v,
         col = "#2a78d6", border = "white")
  })
}

# Grafico di frequenza per ogni variabile categorica: pie chart se ha meno di 4 categorie, barplot altrimenti
for (v in get_categorical_predictors()) {
  prefisso <- if (length(unique(na.omit(df[[v]]))) >= 4) "bar_" else "pie_"
  salva_png(paste0(prefisso, v, ".png"), disegna = function() {
    plot_categorical(df[[v]], main = paste("Frequenze di", v))
  })
}


# Statistiche descrittive
cat("\nStatistiche descrittive — variabili continue\n")
print(describe_continuous(df))

# Frequenze per le variabili categoriche
cat("\nFrequenze — variabili categoriche\n")
for (v in get_categorical_vars()) {
  cat("\n", v, "\n")
  print(table(df[[v]]))
  print(round(prop.table(table(df[[v]])) * 100, 1))
}

# Bilanciamento del target
cat("\nBilanciamento del target\n")
print(table(df$target))
print(round(prop.table(table(df$target)) * 100, 1))


# Screening bivariato esplorativo su dati ancora grezzi: confronta ogni variabile continua tra i due gruppi target No/Yes
cat("\nScreening bivariato — continue vs target\n")
screening_cont <- do.call(rbind, lapply(get_continuous_vars(), function(v) {
  res <- compare_continuous_by_group(df[[v]], df$target)
  cbind(variabile = v, res)
}))
print(screening_cont[order(screening_cont$wilcoxon_p), ])


# Testa l'associazione di ogni variabile categorica con il target
cat("\nScreening bivariato — categoriche vs target\n")
screening_cat <- do.call(rbind, lapply(get_categorical_predictors(), function(v) {
  res <- screen_categorical(df[[v]], df$target)
  cbind(variabile = v, res)
}))
print(screening_cat[order(-screening_cat$cramer_v), ])
