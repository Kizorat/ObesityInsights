# Descrittiva univariata sui 498 questionari.
# Eseguire dopo data_quality.R. Per ogni variabile uso solo gli indici leciti per il suo tipo:
# media, varianza e forma per le quantitative; frequenze, cumulate, moda e mediana
# per le ordinali; frequenze e moda per le nominali.
if (!requireNamespace("here", quietly = TRUE)) {
  install.packages("here", repos = "https://cloud.r-project.org")
}
source(here::here("analisi_descrittiva", "setup.R"))

df <- load_features()
quest <- df[df$origine == "questionario", ]
dir_fig <- here::here("output", "figures", "descrittiva")
cat("\nQuestionari analizzati:", nrow(quest), "\n")

# --- Variabili quantitative: Age, Height, Weight, BMI -------------------------------------------
indici <- describe_quantitative(quest)
cat("\nIndici di sintesi delle variabili quantitative\n")
print(format(indici, digits = 3), row.names = FALSE)
save_processed(data.frame(variabile = indici$variabile, round(indici[-1], 4)), "descrittiva_quantitative")

unita <- c(Age = "anni", Height = "m", Weight = "kg", BMI = "kg/m²")
for (v in get_quantitative_vars()) {
  salva_png(paste0("quantitativa_", v, ".png"), larghezza = 1300, altezza = 430, dir = dir_fig,
            disegna = function() plot_quantitative(quest[[v]], v, unita[[v]]))
}

# La media è sensibile ai valori estremi, la mediana no: per l'età, la variabile
# con più valori anomali, confronto gli indici con e senza i valori oltre i limiti del boxplot
lim <- boxplot_rule(quest$Age)
senza <- quest$Age >= lim["limite_inf"] & quest$Age <= lim["limite_sup"]
cat("\nEtà: effetto dei", sum(!senza), "valori anomali (oltre", lim["limite_sup"], "anni)\n")
print(data.frame(campione = c("tutti i questionari", "senza valori anomali"),
                 n = c(nrow(quest), sum(senza)),
                 media = c(mean(quest$Age), mean(quest$Age[senza])),
                 mediana = c(median(quest$Age), median(quest$Age[senza])),
                 dev_std = c(sd(quest$Age), sd(quest$Age[senza])),
                 IQR = c(IQR(quest$Age), IQR(quest$Age[senza]))), digits = 3, row.names = FALSE)

# --- Variabili ordinali: le scale del questionario, CAEC e CALC -----------------------------------
# Frequenze con le cumulate, moda e mediana. Per le scale il grafico è a bastoncini, affiancato
# dalla funzione di distribuzione empirica, che per una variabile discreta è a gradini
cat("\nVariabili ordinali\n")
tab_qual <- list()
for (v in get_ordinal_vars()) {
  ft <- frequency_table(quest[[v]], cumulate = TRUE)
  cat("\n", v, "- moda:", moda(quest[[v]]), "- mediana:", mediana_ordinale(quest[[v]]), "\n")
  print(format(ft, digits = 3), row.names = FALSE)
  tab_qual[[v]] <- data.frame(variabile = v, tipo = "ordinale", ft[1:3])
  if (is.numeric(quest[[v]])) {
    salva_png(paste0("ordinale_", v, ".png"), larghezza = 1000, altezza = 430, dir = dir_fig,
              disegna = function() {
                par(mfrow = c(1, 2))
                plot(table(quest[[v]]), type = "h", lwd = 8, col = colori["blu"],
                     main = paste("Frequenze di", v), xlab = v, ylab = "frequenza assoluta")
                plot(ecdf(quest[[v]]), verticals = FALSE, col = colori["blu"], lwd = 2,
                     main = paste("Funzione di distribuzione empirica di", v), xlab = v, ylab = "F(x)")
              })
  } else {
    salva_png(paste0("ordinale_", v, ".png"), dir = dir_fig, disegna = function() {
      plot_qualitative(quest[[v]], main = paste("Frequenze di", v))
    })
  }
}

# --- Variabili nominali ---------------------------------------------------------------------------
cat("\nVariabili nominali\n")
for (v in get_nominal_vars()) {
  ft <- frequency_table(quest[[v]])
  cat("\n", v, "- moda:", moda(quest[[v]]), "\n")
  print(format(ft, digits = 3), row.names = FALSE)
  tab_qual[[v]] <- data.frame(variabile = v, tipo = "nominale", ft)
  salva_png(paste0("nominale_", v, ".png"), dir = dir_fig, disegna = function() {
    plot_qualitative(quest[[v]], main = paste("Frequenze di", v))
  })
}
save_processed(do.call(rbind, tab_qual), "descrittiva_qualitative")

# Mezzo di trasporto con le cinque modalità originali: diagramma di Pareto
salva_png("pareto_MTRANS.png", larghezza = 900, altezza = 600, dir = dir_fig, disegna = function() {
  plot_pareto(quest$MTRANS, main = "Diagramma di Pareto del mezzo di trasporto")
})

# Il target nei questionari: la classe di interesse è rarissima
cat("\nTarget (obesità di tipo II) nei questionari:", sum(quest$target == "Yes"), "casi su",
    nrow(quest), "=", round(100 * mean(quest$target == "Yes"), 1), "%\n")
cat("Figure salvate in", dir_fig, "\n")
