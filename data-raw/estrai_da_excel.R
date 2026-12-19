# Estrae dai file Excel del progetto i dati usati dagli script in R/.
# Si esegue una volta sola, dalla cartella del progetto originale; i CSV prodotti sono in data/.
#   Rscript data-raw/estrai_da_excel.R "<cartella Progetto-EUROxx50>"
suppressPackageStartupMessages(library(readxl))

arg  <- commandArgs(trailingOnly = TRUE)
base <- if (length(arg)) arg[1] else "Progetto-EUROxx50"
fin  <- file.path(base, "3 - Doc finali", "portafoglio euro50.xlsx")
mac  <- file.path(base, "1 - Analisi macroeconomica", "Calcoli_con_formule.xlsx")
dir.create("data", showWarnings = FALSE)

# 1. Anagrafica, giudizi e pesi dei 50 titoli (foglio Pesi del modello finale)
p <- read_excel(fin, "Pesi", range = "A4:I54")
names(p) <- c("ticker", "titolo", "settore", "paese", "gruppo", "convinzione", "esg_msci", "peso_indice", "peso_finale")
p$gruppo[is.na(p$gruppo)] <- ""
write.csv(p, "data/titoli.csv", row.names = FALSE, na = "")

# 2. Prezzi giornalieri rettificati, 9/11/2023 - 9/11/2026 (Yahoo Finance)
pr <- read_excel(fin, "Prezzi 3 anni")
names(pr)[1] <- "data"; pr$data <- as.Date(pr$data)
stopifnot(identical(names(pr)[-1], p$ticker), !anyNA(pr))
write.csv(pr, "data/prezzi_3anni.csv", row.names = FALSE)

# 3. Chiusure del mese di gestione, 2/11 - 27/11/2026
pn <- read_excel(fin, "Prezzi novembre", range = "A1:AY21")
names(pn)[1] <- "data"; pn$data <- as.Date(pn$data)
stopifnot(identical(names(pn)[-1], p$ticker), !anyNA(pn))
write.csv(pn, "data/prezzi_novembre.csv", row.names = FALSE)

# 4. Rendimenti settimanali di ogni titolo meno l'indice, 2015-2026 (per l'ANOVA settore/paese)
s <- read_excel(mac, "Settimanali", skip = 3)
att <- s[, grep(" attivo$", names(s))]
names(att) <- sub(" attivo$", "", names(att))
att <- data.frame(data = as.Date(s[[1]]), lapply(att, as.numeric), check.names = FALSE)
att <- att[!is.na(att$data), ]
write.csv(att, "data/rendimenti_settimanali_attivi.csv", row.names = FALSE, na = "")

# Classificazione usata nell'ANOVA (18 supersettori)
cl <- read_excel(mac, "Pesi_indice", skip = 3, n_max = 50)[, 1:4]
names(cl) <- c("ticker", "titolo", "supersettore", "paese")
write.csv(cl, "data/classificazione_anova.csv", row.names = FALSE)
cat("Estratti:", nrow(p), "titoli,", nrow(pr), "giorni,", nrow(pn), "sedute di novembre,", nrow(att), "settimane\n")
