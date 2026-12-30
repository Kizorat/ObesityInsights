# Preparazione dei dati: origine delle righe, controlli di qualità sui questionari, tipi delle
# variabili. Le analisi sulle persone si fanno sui questionari; le righe SMOTE restano nel file,
# marcate, per il confronto fra dati reali e dati generati (cap. 15 di SAD_full).
if (!requireNamespace("here", quietly = TRUE)) {
  install.packages("here", repos = "https://cloud.r-project.org")
}
source(here::here("analisi_descrittiva", "setup.R"))

df_raw <- load_raw_data()
df <- engineer_features(df_raw)
quest <- df[df$origine == "questionario", ]

cat("\nOrigine delle righe (criterio in utils.R, verifiche in origine_dati.R)\n")
print(table(df$origine))
cat("target nei questionari:\n")
print(table(quest$target))

# Valori mancanti
cat("\nValori mancanti per colonna\n")
print(colSums(is.na(df)))

# Duplicati. Nei questionari risposte identiche sono plausibili: le variabili hanno poche
# modalità e altezza e peso sono arrotondati. Li tengo e ne riporto il numero
cat("\nRighe duplicate: nei questionari", sum(duplicated(quest)), ", nell'intero file",
    sum(duplicated(df_raw)), "\n")

# Dominio delle scale: nei questionari ogni risposta deve essere una delle modalità previste
cat("\nScale del questionario: risposte fuori dalle modalità previste, nei questionari\n")
scale_q <- get_questionnaire_scales()
print(sapply(names(scale_q), function(v) sum(!quest[[v]] %in% scale_q[[v]])))
cat("Modalità osservate di NCP nei questionari (la scala ne prevede fino a 4):",
    sort(unique(quest$NCP)), "\n")

# Valori impossibili: fuori dai limiti di plausibilità fisiologica
cat("\nValori fuori dai limiti di plausibilità, nei questionari\n")
limiti <- get_plausible_ranges()
print(sapply(names(limiti), function(v) {
  sum(quest[[v]] < limiti[[v]][1] | quest[[v]] > limiti[[v]][2])
}))

# Valori anomali con la regola del boxplot, sui questionari. Non li elimino: sono valori
# plausibili (età più alte in un campione di studenti, persone molto alte o molto pesanti),
# non errori. Li documento perché pesano su media, deviazione standard e correlazione
cat("\nValori anomali secondo la regola del boxplot, nei questionari\n")
anomali <- t(sapply(quest[c("Age", "Height", "Weight", "BMI")], boxplot_rule))
print(round(anomali, 2))
save_processed(data.frame(variabile = rownames(anomali), round(anomali, 3), row.names = NULL),
               "anomali_questionari")

# Categorie rare: meno di 5 casi nei questionari. Il criterio del chi-quadrato chiede frequenze
# attese di almeno 5 (cap. 14), e su pochi casi le frequenze condizionate non sono affidabili
cat("\nCategorie con meno di 5 casi nei questionari\n")
for (v in c("Gender", "family_history_with_overweight", "FAVC", "CAEC", "SMOKE", "SCC",
            "CALC", "MTRANS", "CALC_gruppo", "MTRANS_gruppo")) {
  f <- table(quest[[v]])
  if (any(f < 5)) {
    cat(v, ": ")
    print(f[f < 5])
  }
}
cat("Dopo l'accorpamento:\n")
print(table(quest$CALC_gruppo))
print(table(quest$MTRANS_gruppo))

cat("\nStruttura del dataset preparato\n")
str(df)

# Salvo tutte le righe con la colonna origine: chi rilegge il file deve usare load_features(),
# che riassegna i tipi e l'ordine delle modalità
save_processed(df, "df_features")
