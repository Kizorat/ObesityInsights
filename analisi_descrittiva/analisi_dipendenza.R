# Descrittiva bivariata sui 498 questionari. Eseguire dopo data_quality.R.
# Solo strumenti descrittivi: covarianza e correlazione fra quantitative, confronto del BMI fra
# le modalità di ciascuna abitudine, tabelle di contingenza confrontate con l'indipendenza.
# Le conclusioni inferenziali vengono più avanti, con intervalli di confidenza e test.
if (!requireNamespace("here", quietly = TRUE)) {
  install.packages("here", repos = "https://cloud.r-project.org")
}
source(here::here("analisi_descrittiva", "setup.R"))

df <- load_features()
quest <- df[df$origine == "questionario", ]
dir_fig <- here::here("output", "figures", "dipendenza")
quant <- get_quantitative_vars()

# --- Variabili quantitative: covarianza e correlazione -----------------------------------
# La correlazione di Pearson si calcola solo fra variabili quantitative: le scale del questionario
# sono ordinali e restano fuori
cat("\nMatrice di covarianza\n")
print(round(cov(quest[quant]), 3))
R <- cor(quest[quant])
cat("\nMatrice di correlazione di Pearson\n")
print(round(R, 3))
save_processed(data.frame(variabile = quant, round(R, 4), row.names = NULL), "dipendenza_correlazioni")

salva_png("correlazioni.png", larghezza = 650, altezza = 650, dir = dir_fig, disegna = function() {
  corrplot::corrplot(R, method = "ellipse", type = "upper", addCoef.col = "black",
                     tl.col = "black", title = "Correlazioni fra le variabili quantitative",
                     mar = c(0, 0, 2, 0))
})
salva_png("scatterplot_coppie.png", larghezza = 900, altezza = 900, dir = dir_fig, disegna = function() {
  pairs(quest[quant], col = ifelse(quest$Gender == "Male", colori["blu"], colori["arancio"]),
        pch = 19, cex = 0.6, main = "Coppie di variabili quantitative (blu: maschi, arancio: femmine)")
})

# r è sensibile ai valori anomali: ricalcolo le correlazioni dell'età senza i suoi anomali
lim <- boxplot_rule(quest$Age)
senza <- quest$Age >= lim["limite_inf"] & quest$Age <= lim["limite_sup"]
cat("\nCorrelazioni dell'età con e senza i", sum(!senza), "valori anomali\n")
print(data.frame(coppia = paste("Age -", c("Height", "Weight", "BMI")),
                 tutti = sapply(c("Height", "Weight", "BMI"), function(v) cor(quest$Age, quest[[v]])),
                 senza_anomali = sapply(c("Height", "Weight", "BMI"),
                                        function(v) cor(quest$Age[senza], quest[[v]][senza])),
                 row.names = NULL), digits = 3, row.names = FALSE)

# --- BMI per modalità dei fattori non modificabili e delle abitudini -----------------
# Confronto le distribuzioni con boxplot ad intaglio e con mediana e IQR per gruppo. Se gli intagli
# di due gruppi non si sovrappongono le mediane sono diverse (indicazione grafica, non un test)
gruppi <- c("Gender", "family_history_with_overweight", get_habit_vars())
righe <- list()
for (v in gruppi) {
  g <- factor(quest[[v]])
  righe[[v]] <- data.frame(variabile = v, modalita = levels(g),
                           n = as.vector(table(g)),
                           mediana_BMI = as.vector(tapply(quest$BMI, g, median)),
                           IQR_BMI = as.vector(tapply(quest$BMI, g, IQR)),
                           media_BMI = as.vector(tapply(quest$BMI, g, mean)))
  salva_png(paste0("bmi_per_", v, ".png"), larghezza = 800, altezza = 600, dir = dir_fig,
            disegna = function() {
              suppressWarnings(boxplot(quest$BMI ~ g, notch = TRUE, col = colori["blu"],
                                       main = paste("BMI per modalità di", v), xlab = v,
                                       ylab = "BMI (kg/m²)", las = 1))
              abline(h = median(quest$BMI), lty = 2, col = colori["grigio"])
            })
}
bmi_gruppi <- do.call(rbind, righe)
cat("\nBMI per modalità di ciascuna variabile\n")
print(format(bmi_gruppi, digits = 3), row.names = FALSE)
save_processed(bmi_gruppi, "dipendenza_bmi_per_gruppo")

# Altezza e peso per sesso: le due distribuzioni sono diverse, e se ne terrà conto nei modelli
cat("\nAltezza e peso per sesso (mediana e IQR)\n")
for (v in c("Height", "Weight")) {
  cat(v, ": mediane", round(tapply(quest[[v]], quest$Gender, median), 2),
      " IQR", round(tapply(quest[[v]], quest$Gender, IQR), 2), "\n")
}
salva_png("altezza_per_sesso.png", dir = dir_fig, disegna = function() {
  par_leggibile()
  boxplot(Height ~ Gender, data = quest, notch = TRUE, col = colori[c("arancio", "blu")],
          main = "Altezza per sesso", xlab = "sesso", ylab = "altezza (m)")
})
salva_png("peso_per_sesso.png", dir = dir_fig, disegna = function() {
  par_leggibile()
  boxplot(Weight ~ Gender, data = quest, notch = TRUE, col = colori[c("arancio", "blu")],
          main = "Peso per sesso", xlab = "sesso", ylab = "peso (kg)")
})

# --- Tabelle di contingenza: sesso e abitudini -------------------------------------------
# Il sesso può spiegare differenze attribuite alle abitudini. Per ogni abitudine qualitativa confronto
# le frequenze condizionate f(abitudine | sesso) con la marginale: con l'indipendenza coinciderebbero.
# Misuro lo scostamento come massima differenza assoluta fra condizionate e marginale
qualitative <- c("family_history_with_overweight", "FAVC", "CAEC", "SMOKE", "SCC", "CALC_gruppo",
                 "MTRANS_gruppo")
scost <- list()
for (v in qualitative) {
  Z <- table(Gender = quest$Gender, quest[[v]])
  attese <- outer(rowSums(Z), colSums(Z)) / sum(Z)
  cond <- prop.table(Z, 1)
  marg <- colSums(Z) / sum(Z)
  cat("\n", v, "per sesso: frequenze osservate, attese con l'indipendenza, condizionate per riga\n")
  print(Z)
  print(round(attese, 1))
  print(round(cond, 3))
  scost[[v]] <- data.frame(variabile = v, scarto_max_condizionate = max(abs(sweep(cond, 2, marg))))
  salva_png(paste0("sesso_", v, ".png"), larghezza = 800, altezza = 550, dir = dir_fig, disegna = function() {
    barplot(t(cond), beside = TRUE, col = hcl.colors(ncol(cond), "Blues 3"), ylim = c(0, 1),
            legend.text = colnames(cond), args.legend = list(x = "topright", bty = "n"),
            main = paste(v, "condizionata al sesso"), ylab = "frequenza relativa condizionata")
  })
}
scost <- do.call(rbind, scost)
scost <- scost[order(-scost$scarto_max_condizionate), ]
cat("\nDistanza dall'indipendenza fra sesso e abitudini, in ordine decrescente\n")
print(scost, digits = 3, row.names = FALSE)
save_processed(scost, "dipendenza_sesso_abitudini")

# --- Il target nei questionari -------------------------------------------------------------------
# Solo 11 casi: le tabelle si leggono caso per caso, non come proporzioni stabili
cat("\nTarget nei questionari per sesso e familiarità\n")
print(addmargins(table(quest$Gender, target = quest$target)))
print(addmargins(table(quest$family_history_with_overweight, target = quest$target)))
cat("BMI dei casi con target = Yes:", round(sort(quest$BMI[quest$target == "Yes"]), 1), "\n")
cat("\nFigure salvate in", dir_fig, "\n")
