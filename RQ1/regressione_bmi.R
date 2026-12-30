# RQ1 - Quali abitudini di vita sono associate al BMI, a parità di sesso, età e familiarità?
# Regressione lineare multipla sui 498 questionari, stimata con i minimi quadrati.
# Eseguire dopo gli script di analisi_descrittiva e inferenza.
if (!requireNamespace("here", quietly = TRUE)) {
  install.packages("here", repos = "https://cloud.r-project.org")
}
source(here::here("analisi_descrittiva", "setup.R"))

df <- load_features()
quest <- df[df$origine == "questionario", ]
dir_fig <- here::here("output", "figures", "rq1")
y <- quest$BMI

# --- Regressori ------------------------------------------------------------------------------------
# Ogni modalità di una variabile qualitativa o ordinale diventa un indicatore 0/1, confrontato con
# una modalità di riferimento: il coefficiente è la differenza di BMI medio rispetto al riferimento,
# tenendo costanti gli altri regressori. Così le scale ordinali non vengono trattate come numeri
# continui. Riferimento: "no" per le binarie, la modalità più frequente per le altre
indicatori <- function(x, riferimento, nome) {
  livelli <- setdiff(levels(factor(x)), riferimento)
  m <- sapply(livelli, function(l) as.numeric(as.character(x) == l))
  m <- matrix(m, nrow = length(x), dimnames = list(NULL, paste0(nome, "=", livelli)))
  m
}

# L'età entra centrata sulla media: il termine quadratico descrive una relazione curva
# (modello linearizzabile) e, centrando, età ed età al quadrato sono molto meno correlate
eta_c <- quest$Age - mean(quest$Age)
base <- cbind(maschio = as.numeric(quest$Gender == "Male"), eta = eta_c, eta2 = eta_c^2,
              familiarita = as.numeric(quest$family_history_with_overweight == "yes"))

abitudini <- list(
  FAVC = indicatori(quest$FAVC, "no", "FAVC"),
  FCVC = indicatori(quest$FCVC, "2", "FCVC"),
  NCP = indicatori(quest$NCP, "3", "NCP"),
  CAEC = indicatori(quest$CAEC, "Sometimes", "CAEC"),
  SMOKE = indicatori(quest$SMOKE, "no", "SMOKE"),
  CH2O = indicatori(quest$CH2O, "2", "CH2O"),
  SCC = indicatori(quest$SCC, "no", "SCC"),
  FAF = indicatori(quest$FAF, "0", "FAF"),
  TUE = indicatori(quest$TUE, "0", "TUE"),
  CALC = indicatori(quest$CALC_gruppo, "Sometimes", "CALC"),
  MTRANS = indicatori(quest$MTRANS_gruppo, "Trasporto_pubblico", "MTRANS")
)
X_abitudini <- do.call(cbind, abitudini)

# Coefficiente di determinazione D2 = 1 - SSE / SST: quota della variabilità del BMI spiegata
D2 <- function(fit) 1 - sum(residuals(fit)^2) / sum((y - mean(y))^2)
stima <- function(X) lm(y ~ ., data = data.frame(y = y, X, check.names = FALSE))

# --- Età: relazione lineare o curva? --------------------------------------------------------------
fit_lin <- lm(y ~ quest$Age)
fit_quad <- lm(y ~ quest$Age + I(quest$Age^2))
cat("\nBMI in funzione della sola età: D2 retta", round(D2(fit_lin), 4),
    "- D2 parabola", round(D2(fit_quad), 4), "\n")
salva_png("bmi_eta.png", larghezza = 800, altezza = 600, dir = dir_fig, disegna = function() {
  plot(quest$Age, y, pch = 19, cex = 0.6, col = colori["blu"], xlab = "età (anni)", ylab = "BMI (kg/m²)",
       main = "BMI ed età: retta e parabola dei minimi quadrati")
  griglia <- seq(min(quest$Age), max(quest$Age), length.out = 200)
  lines(griglia, coef(fit_lin)[1] + coef(fit_lin)[2] * griglia, col = colori["grigio"], lwd = 2, lty = 2)
  lines(griglia, coef(fit_quad)[1] + coef(fit_quad)[2] * griglia + coef(fit_quad)[3] * griglia^2,
        col = colori["arancio"], lwd = 2)
  legend("topright", c(paste("retta, D2 =", round(D2(fit_lin), 3)), paste("parabola, D2 =", round(D2(fit_quad), 3))),
         col = colori[c("grigio", "arancio")], lty = c(2, 1), lwd = 2, bty = "n")
})

# --- Correlazione fra i regressori ----------------------------------------------------------------
# Se due regressori sono molto correlati il modello non riesce a separare i loro effetti e i
# coefficienti diventano instabili: controllo le coppie più correlate
X_tutti <- cbind(base, X_abitudini)
R <- cor(X_tutti)
coppie <- which(upper.tri(R), arr.ind = TRUE)
coppie <- data.frame(regressore_1 = colnames(R)[coppie[, 1]], regressore_2 = colnames(R)[coppie[, 2]],
                     r = R[coppie])
coppie <- coppie[order(-abs(coppie$r)), ]
cat("\nLe cinque coppie di regressori più correlate\n")
print(head(coppie, 5), digits = 3, row.names = FALSE)

# --- Modello base e modello completo --------------------------------------------------------------
fit_base <- stima(base)
fit_compl <- stima(X_tutti)
cat("\nD2 del modello con i soli fattori non modificabili (sesso, età, familiarità):", round(D2(fit_base), 4))
cat("\nD2 del modello con anche le abitudini:", round(D2(fit_compl), 4))
cat("\nQuota di variabilità del BMI spiegata in più dalle abitudini:", round(D2(fit_compl) - D2(fit_base), 4), "\n")

# Contributo di ciascuna abitudine: quanto D2 aggiunge da sola ai fattori non modificabili, e quanto
# se ne perde togliendola dal modello completo (la parte che nessun'altra variabile spiega al suo posto)
contributi <- do.call(rbind, lapply(names(abitudini), function(h) {
  data.frame(abitudine = h, regressori = ncol(abitudini[[h]]),
             aggiunta_alla_base = D2(stima(cbind(base, abitudini[[h]]))) - D2(fit_base),
             persa_togliendola = D2(fit_compl) - D2(stima(cbind(base, do.call(cbind, abitudini[names(abitudini) != h])))))
}))
contributi <- contributi[order(-contributi$persa_togliendola), ]
cat("\nContributo di ciascuna abitudine al D2\n")
print(contributi, digits = 3, row.names = FALSE)
save_processed(contributi, "rq1_contributi")

# --- Coefficienti del modello completo, confrontati con le differenze grezze ----------------------
# La differenza grezza è la differenza di BMI medio fra chi ha la modalità e il riferimento, senza
# tenere conto di nient'altro: se il coefficiente aggiustato è molto diverso, una parte della
# differenza grezza dipendeva dagli altri regressori (per esempio dal sesso o dall'età)
blocchi <- c(list(maschio = base[, "maschio", drop = FALSE],
                   familiarita = base[, "familiarita", drop = FALSE]), abitudini)
grezza <- function(col) {
  if (col %in% c("eta", "eta2")) return(NA)
  blocco <- blocchi[[which(sapply(blocchi, function(b) col %in% colnames(b)))]]
  # il riferimento sono le persone che hanno tutti gli indicatori della variabile a 0
  mean(y[X_tutti[, col] == 1]) - mean(y[rowSums(blocco) == 0])
}
coefficienti <- data.frame(regressore = colnames(X_tutti), n_con_modalita = colSums(X_tutti == 1),
                           differenza_grezza = sapply(colnames(X_tutti), grezza),
                           coefficiente = unname(coef(fit_compl)[-1]), row.names = NULL)
coefficienti$n_con_modalita[coefficienti$regressore %in% c("eta", "eta2")] <- NA
cat("\nIntercetta (BMI medio stimato per una donna di età media, senza familiarità, con tutte le",
    "abitudini al riferimento):", round(coef(fit_compl)[1], 2), "\n")
cat("Coefficienti del modello completo (kg/m²)\n")
print(coefficienti, digits = 3, row.names = FALSE)
save_processed(data.frame(modello = c("fattori non modificabili", "con le abitudini"),
                          regressori = c(ncol(base), ncol(X_tutti)),
                          D2 = c(D2(fit_base), D2(fit_compl))), "rq1_confronto_modelli")

# --- Residui --------------------------------------------------------------------------------------
# Residui standardizzati E_i / s_E: valori oltre 2 in valore assoluto indicano persone che il modello
# descrive male. Se il modello è adeguato non devono mostrare andamenti rispetto ai valori stimati
E <- residuals(fit_compl)
Es <- E / sd(E)
cat("\nResidui standardizzati oltre 2 in valore assoluto:", sum(abs(Es) > 2), "su", length(Es),
    "; oltre 3:", sum(abs(Es) > 3), "\n")
cat("I residui più grandi:\n")
print(data.frame(riga = which(abs(Es) > 3), BMI = round(y[abs(Es) > 3], 1),
                 stimato = round(fitted(fit_compl)[abs(Es) > 3], 1), residuo_std = round(Es[abs(Es) > 3], 2),
                 sesso = quest$Gender[abs(Es) > 3], eta = quest$Age[abs(Es) > 3]), row.names = FALSE)
cat("Asimmetria dei residui:", round(skewness_manual(E), 3), "\n")
# Il BMI ha una coda a destra e i residui la ereditano. Con il modello semi-logaritmico, cioè log(BMI)
# come risposta, l'asimmetria si riduce; resto sulla scala originale perché i coefficienti in kg/m²
# si leggono direttamente, e il D2 delle due scale non è confrontabile
fit_log <- lm(log(y) ~ ., data = data.frame(X_tutti, check.names = FALSE))
cat("Asimmetria dei residui con log(BMI) come risposta:", round(skewness_manual(residuals(fit_log)), 3), "\n")

# Sensibilità ai valori anomali: sono persone reali, non errori, quindi restano nel modello; controllo
# però quanto cambierebbero i risultati senza le persone con residuo standardizzato oltre 3
tieni <- abs(Es) <= 3
fit_senza <- lm(y[tieni] ~ ., data = data.frame(X_tutti[tieni, ], check.names = FALSE))
D2_senza <- 1 - sum(residuals(fit_senza)^2) / sum((y[tieni] - mean(y[tieni]))^2)
variazione <- abs(coef(fit_senza)[-1] - coef(fit_compl)[-1])
cat("\nSenza le", sum(!tieni), "persone con residuo oltre 3: D2", round(D2_senza, 4), "invece di",
    round(D2(fit_compl), 4), "; varianza dei residui", round(var(residuals(fit_senza)), 2), "invece di",
    round(var(E), 2), "\n")
cat("Coefficienti che cambiano di più di 0,5 kg/m²:",
    if (any(variazione > 0.5)) paste(names(variazione)[variazione > 0.5], collapse = ", ") else "nessuno", "\n")
coefficienti$coefficiente_senza_anomali <- unname(coef(fit_senza)[-1])
save_processed(coefficienti, "rq1_coefficienti")

# Le tre figure dei residui, ciascuna in un file
salva_png("residui_valori_stimati.png", dir = dir_fig, disegna = function() {
  par_leggibile()
  plot(fitted(fit_compl), Es, pch = 19, cex = 0.8, col = ifelse(abs(Es) > 2, colori["arancio"], colori["blu"]),
       xlab = "BMI stimato (kg/m²)", ylab = "residuo standardizzato",
       main = "Residui standardizzati e valori stimati")
  abline(h = c(-2, 0, 2), lty = c(2, 1, 2), col = colori["grigio"], lwd = 2)
})
salva_png("residui_eta.png", dir = dir_fig, disegna = function() {
  par_leggibile()
  plot(quest$Age, Es, pch = 19, cex = 0.8, col = colori["blu"], xlab = "età (anni)",
       ylab = "residuo standardizzato", main = "Residui standardizzati ed età")
  abline(h = 0, col = colori["grigio"], lwd = 2)
})
salva_png("residui_distribuzione.png", dir = dir_fig, disegna = function() {
  par_leggibile()
  hist(Es, breaks = 30, freq = FALSE, col = colori["blu"], border = "white", xlab = "residuo standardizzato",
       ylab = "densità", main = "Distribuzione dei residui standardizzati")
  curve(dnorm(x), add = TRUE, col = colori["arancio"], lwd = 3)
  legend("topright", "normale standard", col = colori["arancio"], lwd = 3, bty = "n", cex = 1.2)
})

salva_png("coefficienti.png", larghezza = 1000, altezza = 800, dir = dir_fig, disegna = function() {
  cf <- coefficienti[!coefficienti$regressore %in% c("eta", "eta2"), ]
  k <- nrow(cf)
  par(mar = c(5, 16, 4, 2))
  plot(cf$coefficiente, k:1, pch = 19, col = colori["blu"], yaxt = "n", ylab = "",
       xlim = range(c(cf$coefficiente, cf$differenza_grezza), na.rm = TRUE),
       xlab = "differenza di BMI rispetto al riferimento (kg/m²)",
       main = "Coefficienti aggiustati (blu) e differenze grezze (arancio)")
  points(cf$differenza_grezza, k:1, pch = 1, col = colori["arancio"], lwd = 2)
  segments(cf$differenza_grezza, k:1, cf$coefficiente, k:1, col = colori["grigio"])
  abline(v = 0, lty = 2)
  axis(2, at = k:1, labels = cf$regressore, las = 1, cex.axis = 0.85)
})
cat("\nFigure salvate in", dir_fig, "\n")
