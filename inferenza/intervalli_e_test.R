# Intervalli di confidenza e test sui 498 questionari, al livello di fiducia del 95%.
# Eseguire dopo gli script di analisi_descrittiva. Trasforma in conclusioni sulla popolazione le
# differenze viste nella descrittiva: le proporzioni, le differenze di BMI fra gruppi, tre test.
if (!requireNamespace("here", quietly = TRUE)) {
  install.packages("here", repos = "https://cloud.r-project.org")
}
source(here::here("analisi_descrittiva", "setup.R"))

df <- load_features()
quest <- df[df$origine == "questionario", ]
dir_fig <- here::here("output", "figures", "inferenza")
livello <- 0.95
quest$sovrappeso <- as.numeric(quest$BMI >= 25)   # sovrappeso o obesità secondo la soglia OMS
quest$obeso <- as.numeric(quest$BMI >= 30)

# --- Intervalli per proporzioni (popolazioni di Bernoulli, grandi campioni) -----------------------
cat("\n=== Intervalli di confidenza al 95% per le proporzioni ===\n")
caratteristiche <- list(
  "maschi" = quest$Gender == "Male",
  "familiari in sovrappeso" = quest$family_history_with_overweight == "yes",
  "cibi ipercalorici frequenti" = quest$FAVC == "yes",
  "fumatori" = quest$SMOKE == "yes",
  "controllano le calorie" = quest$SCC == "yes",
  "sovrappeso o obesità (BMI >= 25)" = quest$sovrappeso == 1,
  "obesità (BMI >= 30)" = quest$obeso == 1,
  "obesità di tipo II (target)" = quest$target == "Yes"
)
prop <- do.call(rbind, lapply(names(caratteristiche), function(k) {
  x <- as.numeric(caratteristiche[[k]])
  ic <- ic_bernoulli(x, livello)
  data.frame(caratteristica = k, casi = sum(x), n = length(x), stima = ic[["stima"]],
             inf = ic[["inf"]], sup = ic[["sup"]])
}))
print(format(prop, digits = 3), row.names = FALSE)
# L'approssimazione per grandi campioni richiede abbastanza casi in entrambe le modalità: con 11 casi
# l'intervallo del target va letto come indicativo
cat("Nota: per il target i casi sono solo", sum(quest$target == "Yes"), ", l'intervallo è indicativo\n")
save_processed(prop, "inferenza_proporzioni")

# --- Differenze di BMI medio fra le modalità di ciascuna variabile -------------------------------
# Per ogni variabile confronto ogni modalità con la più frequente, presa come riferimento:
# intervallo per mu1 - mu2 con varianze non note, valido per grandi campioni. Uso solo i gruppi con
# almeno 30 persone. Regola dei segni: estremi entrambi positivi = BMI medio più alto nel gruppo,
# entrambi negativi = più basso, intervallo che contiene lo zero = differenza non dimostrata
cat("\n=== Differenza di BMI medio rispetto alla modalità più frequente (IC 95%) ===\n")
variabili <- c("Gender", "family_history_with_overweight", get_habit_vars())
confronti <- list()
for (v in variabili) {
  g <- factor(quest[[v]])
  numerosita <- table(g)
  riferimento <- names(which.max(numerosita))
  for (liv in setdiff(levels(g), riferimento)) {
    if (numerosita[[liv]] < 30) {
      cat("  ", v, "=", liv, ": solo", numerosita[[liv]], "persone, confronto non eseguito\n")
      next
    }
    ic <- ic_diff_medie(quest$BMI[g == liv], quest$BMI[g == riferimento], livello)
    confronti[[paste(v, liv)]] <- data.frame(
      variabile = v, modalita = liv, riferimento = riferimento, n = numerosita[[liv]],
      n_rif = numerosita[[riferimento]], differenza = ic[["stima"]], inf = ic[["inf"]], sup = ic[["sup"]],
      esito = if (ic[["inf"]] > 0) "BMI più alto" else if (ic[["sup"]] < 0) "BMI più basso" else "contiene lo zero")
  }
}
confronti <- do.call(rbind, confronti)
print(format(confronti, digits = 3), row.names = FALSE)
# Con molti intervalli al 95%, in media uno su venti escluderebbe lo zero anche se le medie fossero
# tutte uguali: un singolo intervallo che lo esclude di poco va letto con prudenza
cat("\nIntervalli calcolati:", nrow(confronti), "- ne escluderebbero lo zero per caso circa",
    round(0.05 * nrow(confronti), 1), "\n")
cat("Intervalli che escludono lo zero:", sum(confronti$esito != "contiene lo zero"), "\n")
save_processed(confronti, "inferenza_differenze_bmi")

salva_png("differenze_bmi.png", larghezza = 1000, altezza = 750, dir = dir_fig, disegna = function() {
  k <- nrow(confronti)
  par(mar = c(5, 22, 4, 2))
  colore <- ifelse(confronti$esito == "contiene lo zero", colori["grigio"],
                   ifelse(confronti$esito == "BMI più alto", colori["arancio"], colori["blu"]))
  plot(confronti$differenza, k:1, xlim = range(c(confronti$inf, confronti$sup)), pch = 19, col = colore,
       yaxt = "n", ylab = "", xlab = "differenza di BMI medio (kg/m²) con IC 95%",
       main = "BMI medio di ogni modalità rispetto alla più frequente")
  segments(confronti$inf, k:1, confronti$sup, k:1, col = colore, lwd = 2)
  abline(v = 0, lty = 2)
  axis(2, at = k:1, las = 1, cex.axis = 0.85,
       labels = paste0(confronti$variabile, " = ", confronti$modalita, "  (rif. ", confronti$riferimento, ")"))
})

# --- Differenze nella quota di persone in sovrappeso, per le variabili binarie --------------------
cat("\n=== Differenza nella quota di sovrappeso o obesità (BMI >= 25), IC 95% ===\n")
binarie <- c("Gender", "family_history_with_overweight", "FAVC", "SMOKE", "SCC")
diff_prop <- do.call(rbind, lapply(binarie, function(v) {
  g <- quest[[v]]
  livelli <- levels(g)
  ic <- ic_diff_proporzioni(quest$sovrappeso[g == livelli[2]], quest$sovrappeso[g == livelli[1]], livello)
  data.frame(variabile = v, confronto = paste(livelli[2], "-", livelli[1]),
             quota_1 = mean(quest$sovrappeso[g == livelli[2]]), quota_2 = mean(quest$sovrappeso[g == livelli[1]]),
             differenza = ic[["stima"]], inf = ic[["inf"]], sup = ic[["sup"]],
             esito = if (ic[["inf"]] > 0) "quota più alta" else if (ic[["sup"]] < 0) "quota più bassa" else "contiene lo zero")
}))
print(format(diff_prop, digits = 3), row.names = FALSE)
save_processed(diff_prop, "inferenza_differenze_sovrappeso")

# --- Tre test su una popolazione, al livello alpha = 0,05 -----------------------------------------
stampa_test <- function(titolo, h0, h1, ris) {
  cat("\n", titolo, "\n  H0:", h0, "  H1:", h1,
      "\n  statistica osservata", round(ris$statistica, 3), "; regione di accettazione (",
      round(ris$accettazione[1], 3), ";", round(ris$accettazione[2], 3), "); p-value",
      signif(ris$p_value, 3), "->", ris$decisione, "\n")
  data.frame(test = titolo, H0 = h0, H1 = h1, statistica = ris$statistica,
             acc_inf = ris$accettazione[1], acc_sup = ris$accettazione[2], p_value = ris$p_value,
             decisione = ris$decisione)
}
cat("\n=== Test ===\n")
test <- rbind(
  # Il campione è bilanciato per sesso? Test bilaterale sulla proporzione di maschi
  stampa_test("Proporzione di maschi", "p = 0,5", "p != 0,5",
              test_bernoulli(as.numeric(quest$Gender == "Male"), 0.5, "bilaterale")),
  # In media i questionari sono sotto la soglia del sovrappeso? Il BMI non è normale, ma con 498
  # osservazioni la media campionaria è approssimativamente normale (teorema centrale)
  stampa_test("BMI medio", "mu >= 25", "mu < 25", test_media(quest$BMI, 25, "minore")),
  # Meno della metà dei questionari è in sovrappeso o obesità?
  stampa_test("Quota di sovrappeso o obesità", "p >= 0,5", "p < 0,5",
              test_bernoulli(quest$sovrappeso, 0.5, "minore"))
)
save_processed(test, "inferenza_test")
cat("\nFigure salvate in", dir_fig, "\n")
