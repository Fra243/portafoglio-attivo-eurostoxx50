# Parametri del modello (foglio Ipotesi dell'Excel) e funzioni comuni.
invisible(Sys.setlocale("LC_TIME", "C"))   # date in inglese nei grafici
# Ogni script li carica con source("R/00_impostazioni.R"); va eseguito dalla radice del repository.
suppressPackageStartupMessages({
  library(ggplot2)
})

par <- list(
  rf            = 0.033,  # Bund decennale, metà novembre 2026
  sedute_anno   = 250,
  finestra_cov  = 106,    # sedute dal 15/6 al 9/11/2026, per covarianze e quote di rischio
  sedute_mese   = 21,
  coda          = 0.05,   # VaR e CVaR al 95%
  finestra_te   = 63,     # tracking error mobile su tre mesi
  max_te        = 0.05,
  max_peso      = 0.10,
  max_quota     = 0.15,   # quota del rischio attivo di un titolo
  max_quota_gr  = 0.20,   # quota del rischio attivo di un gruppo correlato
  passo_rientro = 0.05    # passo 5: ogni spostamento copre il 5% della distanza dal peso dell'indice
)

# Gruppi correlati stabili: correlazione > 0,6 sia sui cinque mesi sia sui tre anni.
# "Chip ed elettrificazione" e "Software" sono temi recenti: hanno il tetto di gruppo ma non proteggono i neutrali.
gruppi_stabili <- c("Banche", "Petroliferi", "Assicurazioni", "Aerospazio", "Lusso", "Auto tedesche")

dir.create("output/tabelle", recursive = TRUE, showWarnings = FALSE)
dir.create("output/grafici", recursive = TRUE, showWarnings = FALSE)

carica_dati <- function() {
  t  <- read.csv("data/titoli.csv", stringsAsFactors = FALSE, na.strings = "")
  t$gruppo[is.na(t$gruppo)] <- ""
  pr <- read.csv("data/prezzi_3anni.csv", check.names = FALSE)
  pn <- read.csv("data/prezzi_novembre.csv", check.names = FALSE)
  stopifnot(identical(names(pr)[-1], t$ticker), identical(names(pn)[-1], t$ticker))
  P <- as.matrix(pr[, -1]); R <- P[-1, ] / P[-nrow(P), ] - 1      # rendimenti semplici giornalieri
  rownames(R) <- pr$data[-1]
  list(titoli = t, R = R, Pnov = as.matrix(pn[, -1]), date_nov = as.Date(pn$data))
}

# Covarianze annue sulle ultime `finestra_cov` sedute (come COVARIANZA.C × 250 nell'Excel)
cov_annua <- function(R, n = par$finestra_cov) cov(tail(R, n)) * par$sedute_anno

# Tracking error ex ante e quote del rischio attivo: a_i (Σa)_i / a'Σa, sommano a 1
rischio_attivo <- function(a, S) {
  v <- drop(t(a) %*% S %*% a)
  list(te = sqrt(v), quota = drop(a * (S %*% a)) / v)
}

quote_gruppo <- function(quota, gruppo) {
  g <- tapply(quota, gruppo, sum); g[names(g) != ""]
}

# Stile comune dei grafici: titolo = il risultato, sottotitolo = come leggerlo, didascalia = fonte
col <- list(port = "#1f4e79", indice = "grey55", neg = "#c0392b", chiaro = "#9ecae1", testo = "grey30")
tema <- theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold", size = 15, margin = margin(b = 4)),
        plot.subtitle = element_text(colour = col$testo, margin = margin(b = 10)),
        plot.caption = element_text(colour = "grey50", size = 9, hjust = 0),
        plot.title.position = "plot", plot.caption.position = "plot",
        panel.grid.minor = element_blank(), panel.grid.major = element_line(colour = "grey92"),
        axis.title = element_text(colour = col$testo, size = 10.5),
        legend.position = "top", legend.justification = "left", legend.title = element_text(size = 10.5),
        plot.margin = margin(12, 16, 10, 12))
fonte <- "Source: Yahoo Finance prices, STOXX index weights; own calculations."
salva <- function(g, nome, w = 9, h = 5.2) ggsave(file.path("output/grafici", nome), g, width = w, height = h, dpi = 150, bg = "white")
pct <- function(x, d = 2) sprintf(paste0("%.", d, "f%%"), 100 * x)
