# Apre un file PNG, disegna dentro con la funzione "disegna" e lo chiude, così non serve ripetere png()/dev.off() in ogni grafico.
salva_png <- function(nomefile, disegna, larghezza = 800, altezza = 700,
                       dir = here::here("output", "figures")) {
  if (!dir.exists(dir)) dir.create(dir, recursive = TRUE)
  png(file.path(dir, nomefile), width = larghezza, height = altezza)
  disegna()
  invisible(dev.off())
}

# Legge il CSV originale del dataset (dati grezzi, non ancora puliti)
load_raw_data <- function(path = here::here("dataset", "Obesity_onevsrest_5.csv")) {
  readr::read_csv(path, show_col_types = FALSE)
}

# Variabili per tipo. Le quantitative ammettono media, mediana e moda; le ordinali
# moda e mediana; le nominali solo la moda. BMI è quantitativa derivata da Weight e Height
get_quantitative_vars <- function() c("Age", "Height", "Weight", "BMI")
get_ordinal_vars <- function() c(names(get_questionnaire_scales()), "CAEC", "CALC_gruppo")
get_nominal_vars <- function() {
  c("Gender", "family_history_with_overweight", "FAVC", "SMOKE", "SCC", "MTRANS_gruppo", "target")
}
# Abitudini di vita: le variabili su cui si interviene con la prevenzione
get_habit_vars <- function() {
  c("FAVC", "FCVC", "NCP", "CAEC", "SMOKE", "CH2O", "SCC", "FAF", "TUE", "CALC_gruppo", "MTRANS_gruppo")
}

# Momento centrato campionario di ordine k, con divisore n
central_moment <- function(x, k) mean((x - mean(x))^k)

# Skewness campionaria m3 / m2^(3/2)
skewness_manual <- function(x) central_moment(x, 3) / central_moment(x, 2)^(3 / 2)

# Curtosi campionaria m4 / m2^2 - 3: 0 come la normale, > 0 più piccata
kurtosis_manual <- function(x) central_moment(x, 4) / central_moment(x, 2)^2 - 3

# Moda: la modalità (o le modalità) con frequenza massima
moda <- function(x) {
  f <- table(x)
  paste(names(f)[f == max(f)], collapse = ", ")
}

# Percentuale di valori di x che non sono numeri interi
pct_non_integer <- function(x) {
  x <- x[!is.na(x)]
  round(mean(x != round(x)) * 100, 1)
}

# Modalità di risposta previste dal questionario per le scale FCVC, NCP, CH2O, FAF e TUE: sono domande a risposta chiusa, quindi variabili discrete ordinali
get_questionnaire_scales <- function() {
  list(FCVC = 1:3, NCP = 1:4, CH2O = 1:3, FAF = 0:3, TUE = 0:2)
}

# Conta le cifre decimali di ciascun valore di x, fino a 6 (la precisione massima presente nel file)
count_decimals <- function(x) {
  testo <- sub("0+$", "", sprintf("%.6f", x))
  nchar(sub("^[^.]*\\.", "", testo))
}

# Indici di sintesi di una variabile quantitativa: posizione, dispersione e forma
describe_quantitative <- function(df, vars = get_quantitative_vars()) {
  righe <- lapply(vars, function(v) {
    x <- df[[v]]
    q <- unname(quantile(x, c(0.25, 0.5, 0.75)))
    data.frame(variabile = v, n = length(x), media = mean(x), mediana = q[2],
               varianza = var(x), dev_std = sd(x), coeff_var = sd(x) / abs(mean(x)),
               min = min(x), Q1 = q[1], Q3 = q[3], max = max(x), IQR = q[3] - q[1],
               skewness = skewness_manual(x), curtosi = kurtosis_manual(x))
  })
  do.call(rbind, righe)
}

# Distribuzione di frequenza di una variabile qualitativa o discreta: frequenze
# assolute e relative, più le cumulate se la variabile è ordinabile
frequency_table <- function(x, cumulate = FALSE) {
  f <- table(x)
  out <- data.frame(modalita = names(f), freq_ass = as.vector(f),
                    freq_rel = as.vector(f) / sum(f))
  if (cumulate) {
    out$freq_ass_cum <- cumsum(out$freq_ass)
    out$freq_rel_cum <- cumsum(out$freq_rel)
  }
  out
}

# Mediana di una variabile ordinabile: la prima modalità con frequenza relativa cumulata >= 0,5
mediana_ordinale <- function(x) {
  f <- cumsum(table(x)) / length(x)
  names(f)[which(f >= 0.5)[1]]
}

# Le due funzioni seguenti (chi-quadro di indipendenza, test di Fisher, V di Cramér) servono solo
# ai vecchi script di RQ3: vanno eliminate quando RQ3 sarà riscritta.
# Testa l'associazione tra una variabile categorica x e il target y: chi-quadro se le frequenze attese sono tutte >= 5, altrimenti test esatto di Fisher
screen_categorical <- function(x, y) {
  tab <- table(x, y)
  atteso <- suppressWarnings(chisq.test(tab, correct = FALSE)$expected)
  if (any(atteso < 5)) {
    test <- tryCatch(
      fisher.test(tab),
      error = function(e) fisher.test(tab, simulate.p.value = TRUE, B = 10000)
    )
    metodo <- "fisher"
  } else {
    test <- chisq.test(tab)
    metodo <- "chi-quadro"
  }
  data.frame(metodo = metodo, p_value = unname(test$p.value), cramer_v = cramer_v(tab))
}

# Calcola il V di Cramer, forza dell'associazione tra due variabili categoriche, a partire da una tabella di contingenza
cramer_v <- function(tab) {
  chi2 <- suppressWarnings(chisq.test(tab, correct = FALSE)$statistic)
  n <- sum(tab)
  k <- min(nrow(tab), ncol(tab))
  as.numeric(sqrt(chi2 / (n * (k - 1))))
}

# Colori comuni a tutte le figure
colori <- c(blu = "#2a78d6", arancio = "#eb6834", verde = "#34a853", giallo = "#f9ab00",
            grigio = "#7f7f7f")

# Grafico di frequenza di una variabile qualitativa: torta se ha due modalità,
# barre altrimenti. Le modalità di una variabile ordinabile restano nel loro ordine
plot_qualitative <- function(x, main = "") {
  f <- table(x)
  if (length(f) == 2) {
    pie(f, main = main, col = colori[c("blu", "arancio")], border = "white",
        labels = paste0(names(f), ": ", round(100 * f / sum(f), 1), "%"))
  } else {
    barplot(100 * f / sum(f), main = main, col = colori["blu"], border = "white",
            ylab = "frequenza relativa (%)", las = 1)
  }
}

# Diagramma di Pareto senza il pacchetto qcc: barre in ordine decrescente
# di frequenza e spezzata delle frequenze relative cumulate
plot_pareto <- function(x, main = "") {
  f <- sort(table(x), decreasing = TRUE)
  cum <- 100 * cumsum(f) / sum(f)
  par(mar = c(12, 5, 4, 5))
  pos <- barplot(f, main = main, col = colori["blu"], border = "white", las = 2,
                 ylim = c(0, max(f) * 1.1), ylab = "frequenza assoluta")
  par(new = TRUE)
  plot(pos, cum, type = "b", pch = 19, col = colori["arancio"], axes = FALSE, xlab = "", ylab = "",
       xlim = range(pos) + c(-0.6, 0.6), ylim = c(0, 100))
  axis(4, at = seq(0, 100, 20), labels = paste0(seq(0, 100, 20), "%"), las = 1)
  mtext("frequenza relativa cumulata", side = 4, line = 3.5)
}

# Istogramma con densità kernel, boxplot e funzione di distribuzione empirica di una variabile
# quantitativa, affiancati
plot_quantitative <- function(x, nome, unita = "") {
  etichetta <- if (unita == "") nome else paste0(nome, " (", unita, ")")
  par(mfrow = c(1, 3), mar = c(5, 5, 4, 1), cex.main = 1.4, cex.lab = 1.3, cex.axis = 1.2)
  dens <- density(x)
  # L'asse verticale deve contenere sia le barre sia la curva di densità
  altezza_max <- max(hist(x, plot = FALSE)$density, dens$y)
  hist(x, freq = FALSE, col = colori["blu"], border = "white", main = paste("Istogramma di", nome),
       xlab = etichetta, ylab = "densità", ylim = c(0, altezza_max * 1.05))
  lines(dens, col = colori["arancio"], lwd = 2)
  boxplot(x, col = colori["blu"], main = paste("Boxplot di", nome), ylab = etichetta)
  plot(ecdf(x), do.points = FALSE, verticals = TRUE, col = colori["blu"], lwd = 2,
       main = paste("Funzione di distribuzione empirica di", nome), xlab = etichetta, ylab = "F(x)")
}

# Origine di ogni riga: "questionario" oppure "SMOTE".
# SMOTE genera x_nuovo = (1 - lambda) x_i + lambda x_vicino con lambda ~ U(0,1):
# un valore intero esce solo se i due record di partenza coincidono, quindi le righe con decimali in età
# o nelle scale del questionario sono interpolazioni. Nel file le righe intere formano un blocco iniziale
# contiguo: sono questionari le righe fino all'ultima di quel blocco, generate tutte le successive.
# Va applicata al file nell'ordine originale, prima di qualunque riordino o filtro.
identify_origin <- function(df) {
  vars <- c("Age", names(get_questionnaire_scales()))
  intera <- rowSums(sapply(as.data.frame(df)[vars], function(x) x != round(x))) == 0
  fine_blocco <- which(!intera)[1] - 1
  factor(ifelse(seq_len(nrow(df)) <= fine_blocco, "questionario", "SMOTE"),
         levels = c("questionario", "SMOTE"))
}

# Assegna a ogni variabile qualitativa il suo tipo e l'ordine delle modalità. Va richiamata
# ogni volta che si rilegge il CSV: read_csv() restituisce testo e table() ordinerebbe
# le modalità alfabeticamente, cambiando la categoria di riferimento
apply_types <- function(df) {
  df <- as.data.frame(df)
  frequenza <- c("no", "Sometimes", "Frequently", "Always")
  df$Gender <- factor(df$Gender, levels = c("Female", "Male"))
  for (v in c("family_history_with_overweight", "FAVC", "SMOKE", "SCC")) {
    df[[v]] <- factor(df[[v]], levels = c("no", "yes"))
  }
  df$CAEC <- factor(df$CAEC, levels = frequenza)
  df$CALC <- factor(df$CALC, levels = frequenza)
  df$MTRANS <- factor(df$MTRANS, levels = c("Automobile", "Motorbike", "Public_Transportation",
                                            "Bike", "Walking"))
  if ("CALC_gruppo" %in% names(df)) {
    df$CALC_gruppo <- factor(df$CALC_gruppo, levels = c("no", "Sometimes", "Frequently_o_Always"))
  }
  if ("MTRANS_gruppo" %in% names(df)) {
    df$MTRANS_gruppo <- factor(df$MTRANS_gruppo,
                               levels = c("Mezzo_privato", "Trasporto_pubblico", "A_piedi_o_bici"))
  }
  # Il target arriva come 0/1 dal file grezzo e come No/Yes dal CSV già preparato
  df$target <- if (is.numeric(df$target)) {
    factor(df$target, levels = c(0, 1), labels = c("No", "Yes"))
  } else {
    factor(df$target, levels = c("No", "Yes"))
  }
  if ("origine" %in% names(df)) df$origine <- factor(df$origine, levels = c("questionario", "SMOTE"))
  df
}

# Prepara il dataset grezzo senza alterarne i valori: aggiunge origine e BMI, affianca alle
# colonne originali le versioni accorpate delle categorie rare e assegna i tipi.
# Non arrotonda nulla: nei questionari i valori sono già interi, e arrotondare le righe SMOTE
# creerebbe modalità che nei questionari non esistono (per esempio NCP = 2)
engineer_features <- function(df) {
  df <- as.data.frame(df)
  df$origine <- identify_origin(df)
  df$BMI <- df$Weight / df$Height^2
  # CALC = Always compare una sola volta nei questionari: la unisco a Frequently
  df$CALC_gruppo <- ifelse(df$CALC %in% c("Frequently", "Always"), "Frequently_o_Always", df$CALC)
  # Bike (7 casi) e Motorbike (11) sono l'1,4% e il 2,2% dei questionari: incrociate con un'altra
  # variabile danno frequenze attese sotto 5. Raggruppo i mezzi secondo lo sforzo fisico
  # che richiedono, lasciando intatta la colonna MTRANS originale
  gruppi_mtrans <- c(Automobile = "Mezzo_privato", Motorbike = "Mezzo_privato",
                     Public_Transportation = "Trasporto_pubblico",
                     Walking = "A_piedi_o_bici", Bike = "A_piedi_o_bici")
  df$MTRANS_gruppo <- unname(gruppi_mtrans[df$MTRANS])
  apply_types(df)
}

# Limiti di plausibilità fisiologica per le variabili quantitative: servono a trovare valori
# impossibili, non valori insoliti (quelli li cerca la regola del boxplot)
get_plausible_ranges <- function() {
  list(Age = c(10, 100), Height = c(1.30, 2.20), Weight = c(30, 250))
}

# Regola del boxplot: sono anomali i valori oltre Q1 - 1,5 IQR e Q3 + 1,5 IQR
boxplot_rule <- function(x) {
  q <- unname(quantile(x, c(0.25, 0.75)))
  iqr <- q[2] - q[1]
  c(Q1 = q[1], Q3 = q[2], limite_inf = q[1] - 1.5 * iqr, limite_sup = q[2] + 1.5 * iqr,
    n_anomali = sum(x < q[1] - 1.5 * iqr | x > q[2] + 1.5 * iqr))
}

# Rilegge il dataset preparato e gli riassegna i tipi
load_features <- function() {
  apply_types(load_processed("df_features"))
}

# Salva un data frame come CSV dentro data/processed/, così che gli script successivi possano ricaricarlo senza rifare i calcoli
save_processed <- function(df, name, dir = here::here("data", "processed")) {
  if (!dir.exists(dir)) dir.create(dir, recursive = TRUE)
  readr::write_csv(df, file.path(dir, paste0(name, ".csv")))
}

# Ricarica un data frame precedentemente salvato con save_processed()
load_processed <- function(name, dir = here::here("data", "processed")) {
  readr::read_csv(file.path(dir, paste0(name, ".csv")), show_col_types = FALSE)
}
