# Modelli di probabilità per le variabili dei 498 questionari.
# Eseguire dopo gli script di analisi_descrittiva (serve data/processed/df_features.csv).
# Per ogni modello: stima dei parametri, intervalli di confidenza e verifica dell'adattamento con il
# criterio del chi-quadrato bilaterale, al livello alpha = 0,05.
if (!requireNamespace("here", quietly = TRUE)) {
  install.packages("here", repos = "https://cloud.r-project.org")
}
source(here::here("analisi_descrittiva", "setup.R"))

df <- load_features()
quest <- df[df$origine == "questionario", ]
dir_fig <- here::here("output", "figures", "inferenza")
alpha <- 0.05

# --- Altezza: popolazione normale, separata per sesso --------------------------------------------
# Uomini e donne hanno altezze diverse: mescolati darebbero una distribuzione a due gobbe, quindi il
# modello normale si verifica in ciascun sesso. Media e varianza si stimano con la media campionaria
# e con la varianza campionaria (stimatore corretto)
cat("\n=== Altezza per sesso: modello normale ===\n")
# L'altezza è dichiarata da chi compila, e chi la dichiara tende ad arrotondare: se la scelta del
# centimetro fosse indifferente, circa il 20% dei valori cadrebbe su un multiplo di 5 cm
cat("Altezze dichiarate su un multiplo di 5 cm:\n")
print(round(100 * tapply(round(quest$Height * 100) %% 5 == 0, quest$Gender, mean), 1))

# Per questo le classi del chi-quadrato sono larghe 5 cm e centrate sui multipli di 5: ogni valore
# arrotondato cade al centro della propria classe e non sul confine fra due classi. Le classi con
# frequenza attesa sotto 5 si accorpano alle vicine
estremi <- seq(1.375, 2.025, by = 0.05)
da <- c("-∞", format(estremi, nsmall = 3))
a <- c(format(estremi, nsmall = 3), "+∞")
r_eq <- 10
righe_altezza <- list()
for (s in levels(quest$Gender)) {
  x <- quest$Height[quest$Gender == s]
  n <- length(x)
  m <- ic_media(x)
  v <- ic_varianza(x)
  osservate <- as.vector(table(cut(x, breaks = c(-Inf, estremi, Inf), right = FALSE)))
  attese <- n * diff(pnorm(c(-Inf, estremi, Inf), mean = mean(x), sd = sd(x)))
  cl <- accorpa_classi(osservate, attese, da, a, intervalli = TRUE)
  gof <- chi2_adattamento(cl$osservate, cl$attese, k_stimati = 2, alpha = alpha)
  # Per confronto, le classi equiprobabili: i loro estremi cadono fra i centimetri a caso, e gli
  # arrotondamenti spostano interi gruppi di persone da una classe all'altra
  eq <- qnorm(seq_len(r_eq - 1) / r_eq, mean = mean(x), sd = sd(x))
  gof_eq <- chi2_adattamento(as.vector(table(cut(x, c(-Inf, eq, Inf)))), rep(n / r_eq, r_eq), 2, alpha)

  cat("\n", s, ": n =", n, "\n")
  cat("  media stimata", round(m["stima"], 4), "m, IC 95% (", round(m["inf"], 4), ";", round(m["sup"], 4), ")\n")
  cat("  deviazione standard stimata", round(sqrt(v["stima"]), 4), "m, IC 95% per la varianza (",
      signif(v["inf"], 4), ";", signif(v["sup"], 4), ")\n")
  print(data.frame(classe = cl$etichette, osservate = cl$osservate, attese = round(cl$attese, 1)),
        row.names = FALSE)
  cat("  classi di 5 cm: chi-quadrato =", round(gof$statistica, 2), "con", gof$gradi_liberta,
      "gradi di libertà; regione di accettazione (", round(gof$accettazione[1], 3), ";",
      round(gof$accettazione[2], 2), "); p-value", signif(gof$p_value, 3), "->", gof$decisione, "\n")
  cat("  classi equiprobabili (per confronto): chi-quadrato =", round(gof_eq$statistica, 2), "con",
      gof_eq$gradi_liberta, "gradi di libertà; p-value", signif(gof_eq$p_value, 3), "->", gof_eq$decisione, "\n")
  righe_altezza[[s]] <- data.frame(sesso = s, n = n, media = m[["stima"]], media_inf = m[["inf"]],
                                   media_sup = m[["sup"]], varianza = v[["stima"]], var_inf = v[["inf"]],
                                   var_sup = v[["sup"]], classi = length(cl$osservate), chi2 = gof$statistica,
                                   gl = gof$gradi_liberta, acc_inf = gof$accettazione[1],
                                   acc_sup = gof$accettazione[2], p_value = gof$p_value,
                                   decisione = gof$decisione, chi2_equiprobabili = gof_eq$statistica,
                                   p_value_equiprobabili = gof_eq$p_value)
  salva_png(paste0("altezza_normale_", s, ".png"), larghezza = 1200, altezza = 500, dir = dir_fig,
            disegna = function() {
              par(mfrow = c(1, 2), mar = c(8, 5, 4, 1))
              rotture <- estremi[estremi >= min(x) - 0.05 & estremi <= max(x) + 0.05]
              picco <- max(hist(x, breaks = rotture, plot = FALSE)$density,
                           dnorm(m[["stima"]], m[["stima"]], sqrt(v[["stima"]])))
              hist(x, freq = FALSE, breaks = rotture, ylim = c(0, picco * 1.05),
                   col = colori["blu"], border = "white", main = paste("Altezza,", s),
                   xlab = "altezza (m), classi di 5 cm", ylab = "densità")
              curve(dnorm(x, m[["stima"]], sqrt(v[["stima"]])), add = TRUE, col = colori["arancio"], lwd = 2)
              barplot(rbind(cl$osservate, cl$attese), beside = TRUE, col = colori[c("blu", "arancio")],
                      border = "white", names.arg = cl$etichette, las = 2, cex.names = 0.8,
                      ylab = "frequenza assoluta", main = "Frequenze osservate e attese con la normale",
                      legend.text = c("osservate", "attese"), args.legend = list(bty = "n"))
            })
}
save_processed(do.call(rbind, righe_altezza), "inferenza_altezza_normale")

# --- Scale del questionario: popolazione binomiale ------------------------------------------------
# Una scala con valori 0, 1, ..., m si può leggere come numero di "successi" su m prove: X ~ Bin(m, p).
# FCVC e CH2O vanno da 1 a 3, quindi si usa X = valore - 1 con m = 2; TUE va da 0 a 2 (m = 2);
# FAF da 0 a 3 (m = 3). Lo stimatore di p (momenti e massima verosimiglianza coincidono) è media / m.
# NCP resta fuori: nei questionari assume solo i valori 1, 3 e 4, che sono classi di risposta
# ("1-2 pasti", "3", "più di 3") e non un conteggio di prove
cat("\n=== Scale del questionario: modello binomiale ===\n")
scale_binomiali <- list(FCVC = c(spostamento = 1, m = 2), CH2O = c(spostamento = 1, m = 2),
                        TUE = c(spostamento = 0, m = 2), FAF = c(spostamento = 0, m = 3))
righe_binom <- list()
for (v in names(scale_binomiali)) {
  par_v <- scale_binomiali[[v]]
  x <- quest[[v]] - par_v[["spostamento"]]
  n <- length(x)
  mm <- par_v[["m"]]
  p <- ic_bernoulli(c(rep(1, sum(x)), rep(0, n * mm - sum(x))))  # n * m prove di Bernoulli
  valori <- 0:mm
  osservate <- as.vector(table(factor(x, levels = valori)))
  attese <- n * dbinom(valori, size = mm, prob = p[["stima"]])
  cl <- accorpa_classi(osservate, attese, as.character(valori))
  gof <- chi2_adattamento(cl$osservate, cl$attese, k_stimati = 1, alpha = alpha)
  cat("\n", v, ": X ~ Bin(", mm, ", p), p stimato", round(p["stima"], 4), "IC 95% (",
      round(p["inf"], 4), ";", round(p["sup"], 4), ")\n")
  print(data.frame(classe = cl$etichette, osservate = cl$osservate, attese = round(cl$attese, 1)),
        row.names = FALSE)
  cat("  chi-quadrato =", round(gof$statistica, 2), "con", gof$gradi_liberta, "gradi di libertà;",
      "regione di accettazione (", round(gof$accettazione[1], 3), ";", round(gof$accettazione[2], 2), ");",
      "p-value", signif(gof$p_value, 3), "->", gof$decisione, "\n")
  righe_binom[[v]] <- data.frame(variabile = v, m = mm, p = p[["stima"]], p_inf = p[["inf"]],
                                 p_sup = p[["sup"]], classi = length(cl$osservate), chi2 = gof$statistica,
                                 gl = gof$gradi_liberta, acc_inf = gof$accettazione[1],
                                 acc_sup = gof$accettazione[2], p_value = gof$p_value,
                                 decisione = gof$decisione)
  salva_png(paste0("binomiale_", v, ".png"), larghezza = 700, altezza = 500, dir = dir_fig,
            disegna = function() {
              barplot(rbind(osservate, attese), beside = TRUE, col = colori[c("blu", "arancio")],
                      border = "white", names.arg = valori + par_v[["spostamento"]], xlab = v,
                      ylab = "frequenza assoluta", main = paste(v, ": frequenze osservate e binomiali attese"),
                      legend.text = c("osservate", "attese con Bin"), args.legend = list(bty = "n"))
            })
}
save_processed(do.call(rbind, righe_binom), "inferenza_scale_binomiali")
cat("\nFigure salvate in", dir_fig, "\n")
