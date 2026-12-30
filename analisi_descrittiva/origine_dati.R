# Origine delle righe: quali sono questionari e quali sono state generate con SMOTE.
# La documentazione UCI dichiara che il 77% dei dati è stato generato con il filtro SMOTE di Weka
# e il 23% raccolto con un questionario. Questo script individua le righe generate e verifica
# il criterio con gli strumenti del corso (riferimenti a SAD_full).
if (!requireNamespace("here", quietly = TRUE)) {
  install.packages("here", repos = "https://cloud.r-project.org")
}
source(here::here("analisi_descrittiva", "setup.R"))

df_raw <- as.data.frame(load_raw_data())
N <- nrow(df_raw)
dir_fig <- here::here("output", "figures", "origine")
scale_q <- names(get_questionnaire_scales())

# Criterio. SMOTE crea x_nuovo = (1 - lambda) x_i + lambda x_vicino con lambda ~ U(0,1)
# (def. 15.3.3, eq. 15.4). Se x_i e x_vicino sono interi diversi, x_nuovo è intero solo per un numero
# finito di valori di lambda, che per una variabile continua ha probabilità zero (cap. 9).
# Età e scale sono intere per natura (risposte a domande chiuse): una riga con decimali è generata.
intera <- rowSums(sapply(df_raw[c("Age", scale_q)], function(x) x != round(x))) == 0
origine <- identify_origin(df_raw)
n_quest <- sum(origine == "questionario")
cat("\nRighe con età e scale tutte intere:", sum(intera), "su", N, "\n")
cat("Blocco iniziale di righe intere: righe 1 -", n_quest, "=", round(100 * n_quest / N, 1),
    "% del file (UCI dichiara il 23% di questionari)\n")
print(table(origine))

# --- Verifica 1: le righe intere sono raccolte all'inizio del file (barplot, cap. 2) ---------------
blocco <- cut(seq_len(N), breaks = c(seq(0, 2100, by = 100), N), labels = FALSE)
quota <- tapply(intera, blocco, mean)
etichette <- paste0((seq_along(quota) - 1) * 100 + 1, "–", pmin(seq_along(quota) * 100, N))
salva_png("posizione_righe.png", larghezza = 900, altezza = 500, dir = dir_fig, disegna = function() {
  par(mar = c(7, 5, 4, 1))
  barplot(100 * quota, names.arg = etichette, las = 2, col = "#2a78d6", border = "white",
          ylim = c(0, 100), cex.names = 0.8, ylab = "% di righe con età e scale intere",
          main = "Righe con valori interi, per blocchi di 100 righe del file")
  abline(h = 100 * mean(intera), lty = 2)
})

# Test con l'ipergeometrica (cap. 8). H0: le righe intere sono sparse a caso nel file.
# Prendo le prime n righe, con n = numero di righe intere: sotto H0 il numero X di righe intere
# fra esse è un'estrazione senza reinserimento da un'urna con K intere e N - K non intere.
# La binomiale non va bene perché n/N supera il 10%.
K <- sum(intera)
n <- K
X <- sum(intera[1:n])
attesa <- n * K / N
dev_std <- sqrt(n * (K / N) * (1 - K / N) * (N - n) / (N - 1))
log10_p <- phyper(X - 1, K, N - K, n, lower.tail = FALSE, log.p = TRUE) / log(10)
cat("\nVerifica 1 - posizione nel file (ipergeometrica)\n")
cat("righe intere fra le prime", n, ": osservate", X, ", attese sotto H0", round(attesa, 1),
    "con deviazione standard", round(dev_std, 2), "\n")
cat("p-value = P(X >=", X, ") = 10^", round(log10_p, 1), ": H0 rifiutata\n")

# --- Verifica 2: funzione di distribuzione empirica (cap. 4) --------------------------------------
# Per una variabile discreta la FDE è a gradini: lo è nei questionari, non nelle righe generate
salva_png("fde_fcvc_faf.png", larghezza = 1000, altezza = 480, dir = dir_fig, disegna = function() {
  par(mfrow = c(1, 2))
  for (v in c("FCVC", "FAF")) {
    plot(ecdf(df_raw[[v]][origine == "SMOTE"]), do.points = FALSE, verticals = TRUE,
         col = "#eb6834", lwd = 2, main = paste("Funzione di distribuzione empirica di", v),
         xlab = v, ylab = "F(x)")
    plot(ecdf(df_raw[[v]][origine == "questionario"]), do.points = FALSE, verticals = TRUE,
         col = "#2a78d6", lwd = 2, add = TRUE)
    legend("bottomright", c("questionari (a gradini)", "righe generate"),
           col = c("#2a78d6", "#eb6834"), lwd = 2, bty = "n")
  }
})

# --- Verifica 3: diagramma a bastoncini di NCP (cap. 2) -------------------------------------------
cat("\nVerifica 3 - valori di NCP nei questionari\n")
print(table(df_raw$NCP[origine == "questionario"]))
salva_png("ncp_bastoncini.png", larghezza = 1000, altezza = 480, dir = dir_fig, disegna = function() {
  par(mfrow = c(1, 2))
  plot(table(df_raw$NCP[origine == "questionario"]), type = "h", lwd = 6, col = "#2a78d6",
       main = "NCP nei questionari", xlab = "NCP", ylab = "frequenza assoluta")
  hist(df_raw$NCP[origine == "SMOTE"], breaks = 60, col = "#eb6834", border = "white",
       main = "NCP nelle righe generate", xlab = "NCP", ylab = "frequenza assoluta")
})

# --- Verifica 4: le righe intere che stanno dopo il blocco ----------------------------------------
# Per l'eq. 15.4, se i due record di partenza coincidono su una variabile anche il nuovo record
# ha quel valore, qualunque sia lambda. Una riga generata può quindi essere intera, o addirittura
# identica a un record esistente, quando nasce da due record uguali su quelle variabili.
fuori_blocco <- which(intera & origine == "SMOTE")
chiave <- do.call(paste, c(df_raw, sep = "|"))
copie <- chiave[fuori_blocco] %in% chiave[-fuori_blocco] |
  duplicated(chiave[fuori_blocco]) | duplicated(chiave[fuori_blocco], fromLast = TRUE)
cat("\nVerifica 4 - righe intere dopo il blocco dei questionari:", length(fuori_blocco), "\n")
cat("identiche a un'altra riga del file:", sum(copie), "\n")
cat("non identiche (intere ovunque tranne altezza o peso):", sum(!copie), "-> righe",
    fuori_blocco[!copie], "\n")
print(df_raw[fuori_blocco[!copie], c("Gender", "Age", "Height", "Weight", scale_q)], digits = 10)

# --- Verifica 5: le righe generate restano nella regione dei record reali (eq. 15.4) --------------
# x_nuovo è una combinazione convessa di due record della stessa classe, quindi ogni suo valore
# sta fra i due valori di partenza: le righe generate non escono dai valori minimi e massimi
# dei questionari della stessa classe
num <- c("Age", "Height", "Weight", scale_q)
cat("\nVerifica 5 - righe generate dentro minimo e massimo dei questionari della stessa classe\n")
for (t in c(1, 0)) {
  q <- df_raw[origine == "questionario" & df_raw$target == t, num]
  s <- df_raw[origine == "SMOTE" & df_raw$target == t, num]
  dentro <- sapply(num, function(v) s[[v]] >= min(q[[v]]) & s[[v]] <= max(q[[v]]))
  cat("target =", t, ":", sum(rowSums(dentro) == length(num)), "righe generate su", nrow(s),
      "dentro i limiti su tutte le", length(num), "variabili (", nrow(q), "questionari )\n")
}
# Quanto è improbabile per caso. H0: i positivi sono tutti persone reali, intercambiabili.
# Allora gli n_q questionari sono un sottoinsieme qualsiasi degli n_tot positivi, e la probabilità
# che contengano sia il minimo sia il massimo di una variabile continua è ipergeometrica (cap. 8)
n_q <- sum(origine == "questionario" & df_raw$target == 1)
n_tot <- sum(df_raw$target == 1)
cat("P(i", n_q, "questionari contengono minimo e massimo dei", n_tot, "positivi) =",
    signif(dhyper(2, 2, n_tot - 2, n_q), 3), "per ciascuna di Age, Height e Weight\n")

# --- Verifica 6: SMOTE è stato usato soprattutto sulla classe rara (cap. 2 e cap. 12) --------------
tab <- table(origine, target = df_raw$target)
cat("\nVerifica 6 - origine e target\n")
print(addmargins(tab))
print(round(prop.table(tab, 1), 3))
p1 <- tab["questionario", "1"] / sum(tab["questionario", ])
p2 <- tab["SMOTE", "1"] / sum(tab["SMOTE", ])
se <- sqrt(p1 * (1 - p1) / sum(tab["questionario", ]) + p2 * (1 - p2) / sum(tab["SMOTE", ]))
ic <- (p1 - p2) + c(-1, 1) * qnorm(0.975) * se
cat("IC 95% per la differenza fra le prevalenze (due Bernoulli):", round(ic, 3), "\n")
cat("Sesso dei positivi per origine:\n")
print(table(origine[df_raw$target == 1], df_raw$Gender[df_raw$target == 1]))

cat("\nFigure salvate in", dir_fig, "\n")
