# RQ1 - Le differenze di BMI legate alle abitudini reggono dentro ciascun sesso?
# Il sesso è associato sia al BMI sia ad alcune abitudini, quindi una differenza fra gruppi potrebbe
# riflettere solo una diversa composizione per sesso. Ripeto gli intervalli di confidenza al 95% per la
# differenza di BMI medio (grandi campioni, varianze non note) separatamente per donne e uomini.
# Eseguire dopo gli script di analisi_descrittiva.
if (!requireNamespace("here", quietly = TRUE)) {
  install.packages("here", repos = "https://cloud.r-project.org")
}
source(here::here("analisi_descrittiva", "setup.R"))

df <- load_features()
quest <- df[df$origine == "questionario", ]
dir_fig <- here::here("output", "figures", "rq1")
livello <- 0.95
minimo <- 30   # numerosità minima di ciascun gruppo perché l'approssimazione per grandi campioni regga

# Stessi riferimenti della regressione: "no" per le binarie, la modalità più frequente per le altre
riferimenti <- c(family_history_with_overweight = "no", FAVC = "no", FCVC = "2", NCP = "3",
                 CAEC = "Sometimes", SMOKE = "no", CH2O = "2", SCC = "no", FAF = "0", TUE = "0",
                 CALC_gruppo = "Sometimes", MTRANS_gruppo = "Trasporto_pubblico")

righe <- list()
for (v in names(riferimenti)) {
  for (liv in setdiff(levels(factor(quest[[v]])), riferimenti[[v]])) {
    for (s in c("tutti", levels(quest$Gender))) {
      sotto <- if (s == "tutti") quest else quest[quest$Gender == s, ]
      a <- sotto$BMI[as.character(sotto[[v]]) == liv]
      b <- sotto$BMI[as.character(sotto[[v]]) == riferimenti[[v]]]
      riga <- data.frame(variabile = v, modalita = liv, riferimento = riferimenti[[v]], sesso = s,
                         n = length(a), n_rif = length(b), differenza = NA, inf = NA, sup = NA,
                         esito = "gruppo troppo piccolo")
      if (length(a) >= minimo && length(b) >= minimo) {
        ic <- ic_diff_medie(a, b, livello)
        riga[c("differenza", "inf", "sup")] <- ic
        riga$esito <- if (ic[["inf"]] > 0) "BMI più alto" else if (ic[["sup"]] < 0) "BMI più basso" else "contiene lo zero"
      }
      righe[[length(righe) + 1]] <- riga
    }
  }
}
confronti <- do.call(rbind, righe)
cat("\nDifferenza di BMI medio rispetto al riferimento, IC 95%, in tutti i questionari e per sesso\n")
print(format(confronti, digits = 3), row.names = FALSE)
save_processed(confronti, "rq1_confronti_per_sesso")

# Sintesi: per ogni confronto che esclude lo zero su tutti i questionari, che cosa succede in ciascun sesso
sintesi <- do.call(rbind, lapply(split(confronti, paste(confronti$variabile, confronti$modalita)), function(g) {
  data.frame(confronto = paste0(g$variabile[1], " = ", g$modalita[1], " (rif. ", g$riferimento[1], ")"),
             tutti = g$esito[g$sesso == "tutti"], donne = g$esito[g$sesso == "Female"],
             uomini = g$esito[g$sesso == "Male"])
}))
sintesi <- sintesi[sintesi$tutti %in% c("BMI più alto", "BMI più basso"), ]
cat("\nConfronti che escludono lo zero su tutti i questionari, letti dentro ciascun sesso\n")
print(sintesi, row.names = FALSE, right = FALSE)
save_processed(sintesi, "rq1_sintesi_per_sesso")

# Figura: gli intervalli calcolati in entrambi i sessi, affiancati
fig <- confronti[confronti$sesso != "tutti" & !is.na(confronti$differenza), ]
etichette <- unique(paste0(fig$variabile, " = ", fig$modalita, " (rif. ", fig$riferimento, ")"))
salva_png("confronti_per_sesso.png", larghezza = 1000, altezza = 750, dir = dir_fig, disegna = function() {
  k <- length(etichette)
  posizione <- match(paste0(fig$variabile, " = ", fig$modalita, " (rif. ", fig$riferimento, ")"), etichette)
  y <- (k:1)[posizione] + ifelse(fig$sesso == "Male", 0.15, -0.15)
  colore <- ifelse(fig$sesso == "Male", colori["blu"], colori["arancio"])
  par(mar = c(5, 22, 4, 2))
  plot(fig$differenza, y, pch = 19, col = colore, xlim = range(c(fig$inf, fig$sup)), yaxt = "n", ylab = "",
       xlab = "differenza di BMI medio (kg/m²) con IC 95%", main = "Differenze di BMI dentro ciascun sesso")
  segments(fig$inf, y, fig$sup, y, col = colore, lwd = 2)
  abline(v = 0, lty = 2)
  axis(2, at = k:1, labels = etichette, las = 1, cex.axis = 0.85)
  legend("bottomright", c("uomini", "donne"), col = colori[c("blu", "arancio")], lwd = 2, pch = 19, bty = "n")
})
cat("\nFigure salvate in", dir_fig, "\n")
