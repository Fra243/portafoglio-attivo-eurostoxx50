# Il rischio del portafoglio finale contro l'indice.
# Ex ante: covarianze delle ultime 106 sedute. Storico: pesi di oggi applicati ai tre anni,
# quindi misure in campione, da leggere come descrizione del portafoglio e non come risultato passato.
source("R/00_impostazioni.R")
d <- carica_dati(); t <- d$titoli; R <- d$R
b <- t$peso_indice / sum(t$peso_indice); w <- t$peso_finale / sum(t$peso_finale); a <- w - b

# --- Ex ante: tracking error e quote del rischio attivo (ultimi cinque mesi) -------------------------
S <- cov_annua(R)
ra <- rischio_attivo(a, S)
qg <- sort(quote_gruppo(ra$quota, t$gruppo), decreasing = TRUE)

# Controllo di stima: con 50 titoli e 106 sedute la covarianza campionaria è rumorosa e tende a
# sottostimare il rischio di portafogli ottimizzati. Ledoit-Wolf (2004) la restringe verso una
# matrice diagonale con intensità stimata dai dati.
ledoit_wolf <- function(X) {
  X <- scale(X, scale = FALSE); n <- nrow(X); p <- ncol(X)
  S <- crossprod(X) / n; Fm <- diag(sum(diag(S)) / p, p)
  d2 <- sum((S - Fm)^2)
  b2 <- sum(sapply(1:n, function(i) sum((tcrossprod(X[i, ]) - S)^2))) / n^2
  delta <- min(b2, d2) / d2
  list(S = (delta * Fm + (1 - delta) * S) * par$sedute_anno, delta = delta)
}
lw <- ledoit_wolf(tail(R, par$finestra_cov))
ra_lw <- rischio_attivo(a, lw$S)

# --- Storico: serie giornaliere di portafoglio, indice e scarto -------------------------------------
rp <- drop(R %*% w); ri <- drop(R %*% b); sc <- rp - ri
n <- length(sc); A <- par$sedute_anno
te3 <- sd(sc) * sqrt(A)
beta <- unname(coef(lm(rp ~ ri))[2])
te_mob <- sapply(par$finestra_te:n, function(k) sd(sc[(k - par$finestra_te + 1):k]) * sqrt(A))
rel <- cumprod(1 + sc); dd <- rel / cummax(c(1, rel))[-1] - 1

# Quanta varianza dello scarto viene dal beta: scarto = (β - 1) × indice + scelte sui titoli
quota_beta <- function(rp, ri) { bb <- coef(lm(rp ~ ri))[2]; (bb - 1)^2 * var(ri) / var(rp - ri) }
ult <- function(x, k) tail(x, k)

# VaR e CVaR storici al 95%, giornalieri e su un mese (21 sedute sovrapposte)
var_cvar <- function(x) { v <- -unname(sort(x))[ceiling(par$coda * length(x))]; c(VaR = v, CVaR = -mean(x[x <= -v])) }
m21 <- rel[(par$sedute_mese + 1):n] / rel[1:(n - par$sedute_mese)] - 1
m21 <- c(rel[par$sedute_mese] - 1, m21)              # la prima finestra parte dal valore iniziale 1
vc_g <- var_cvar(sc); vc_m <- var_cvar(m21)

# Indice nei mesi peggiori del portafoglio: la coda viene da un rialzo del mercato o da un crollo?
ri21 <- { ci <- cumprod(1 + ri); c(ci[par$sedute_mese] - 1, ci[(par$sedute_mese + 1):n] / ci[1:(n - par$sedute_mese)] - 1) }
coda <- m21 <= -vc_m["VaR"]

mis <- data.frame(
  misura = c("Titoli in portafoglio", "Tracking error ex ante, 106 sedute", "Tracking error ex ante, covarianza Ledoit-Wolf",
             "Quota massima del rischio attivo di un titolo, Ledoit-Wolf", "Tracking error, 3 anni",
             "Beta, 3 anni", "Correlazione con l'indice, 3 anni", "Varianza dello scarto dovuta al beta, 3 anni",
             "Varianza dello scarto dovuta al beta, 106 sedute", "Tracking error mobile a 63 sedute, massimo",
             "Finestre a 63 sedute sopra il 5%", "Massima perdita accumulata sull'indice",
             "VaR giornaliero 95%", "CVaR giornaliero 95%", "VaR mensile 95%", "CVaR mensile 95%",
             "Finestre di coda mensili con l'indice in rialzo",
             "Quota massima del rischio attivo di un titolo", "Quota del rischio attivo SAP + ASML",
             "Quota del rischio attivo, banche", "Quota del rischio attivo, chip ed elettrificazione",
             "Active share", "Peso massimo", "Somma dei pesi sopra il 5% (UCITS 5/10/40)",
             "Rating ESG medio pesato, portafoglio", "Rating ESG medio pesato, indice"),
  valore = c(sum(w > 0), pct(ra$te), sprintf("%s (restringimento %.2f)", pct(ra_lw$te), lw$delta),
             sprintf("%s (%s)", pct(max(ra_lw$quota)), t$titolo[which.max(ra_lw$quota)]), pct(te3), sprintf("%.4f", beta), sprintf("%.4f", cor(rp, ri)),
             pct(quota_beta(rp, ri), 1), pct(quota_beta(ult(rp, 106), ult(ri, 106)), 1),
             pct(max(te_mob)), sum(te_mob > par$max_te), pct(min(dd)),
             pct(vc_g["VaR"], 3), pct(vc_g["CVaR"], 3), pct(vc_m["VaR"], 3), pct(vc_m["CVaR"], 3),
             sprintf("%d su %d", sum(ri21[coda] > 0), sum(coda)),
             sprintf("%s (%s)", pct(max(ra$quota)), t$titolo[which.max(ra$quota)]),
             pct(sum(ra$quota[t$ticker %in% c("SAP.DE", "ASML.AS")])),
             pct(qg["Banche"]), pct(qg["Chip ed elettrificazione"]),
             pct(sum(abs(a)) / 2), pct(max(w)), pct(sum(w[w > 0.05])),
             sprintf("%.4f", sum(w * t$esg_msci, na.rm = TRUE) / sum(w[!is.na(t$esg_msci)])),
             sprintf("%.4f", sum(b * t$esg_msci, na.rm = TRUE) / sum(b[!is.na(t$esg_msci)]))),
  limite = c("", "≤ 5%", "≤ 5%", "≤ 15%", "≤ 5%", "", "", "", "", "≤ 5%", "0", "", "", "", "", "", "",
             "≤ 15%", "", "≤ 20%", "≤ 20%", "", "≤ 10%", "≤ 40% (solo riferimento)", "≥ indice", ""))
write.csv(mis, "output/tabelle/misure_rischio.csv", row.names = FALSE)
print(mis, right = FALSE, row.names = FALSE)

# Controllo dei vincoli del metro di rischio: si ferma se uno non è rispettato
stopifnot(ra$te <= par$max_te, ra_lw$te <= par$max_te, te3 <= par$max_te, max(w) <= par$max_peso,
          max(ra$quota) <= par$max_quota, max(qg) <= par$max_quota_gr)
cat("\nTutti i limiti del metro sono rispettati.\n")

qt <- data.frame(ticker = t$ticker, titolo = t$titolo, gruppo = t$gruppo, peso_indice = 100 * b,
                 peso_finale = 100 * w, peso_attivo = 100 * a, quota_rischio = ra$quota)
write.csv(qt[order(-qt$peso_finale), ], "output/tabelle/quote_rischio.csv", row.names = FALSE)

# --- Grafici -----------------------------------------------------------------------------------------
qt$tipo <- ifelse(qt$peso_attivo > 0, "Overweight", "Underweight")
top <- head(qt[order(-abs(qt$quota_rischio)), ], 20)
g1 <- ggplot(top, aes(reorder(titolo, quota_rischio), quota_rischio, fill = tipo)) + geom_col() +
  geom_hline(yintercept = par$max_quota, linetype = 2) + coord_flip() +
  annotate("text", x = 10, y = par$max_quota, label = "15% limit per stock", angle = 90, vjust = -0.6, size = 3.4, colour = "grey30") +
  geom_hline(yintercept = 0, colour = "grey40") +
  scale_y_continuous(labels = scales::percent) + scale_fill_manual(values = c(Overweight = col$port, Underweight = col$neg)) +
  labs(x = NULL, y = "Share of the portfolio's active risk", fill = NULL,
       title = sprintf("No single bet dominates: the largest takes %s of the risk", pct(max(ra$quota), 0)),
       subtitle = "Top 20 contributors to tracking error (covariance of the last 106 days).\nNegative shares are positions that offset other bets and lower the total risk",
       caption = fonte) + tema + theme(panel.grid.major.y = element_blank())
salva(g1, "quote_rischio.png", h = 6)

dfm <- data.frame(data = as.Date(names(sc))[par$finestra_te:n], te = te_mob)
g2 <- ggplot(dfm, aes(data, te)) + geom_line(colour = "#2166ac") +
  geom_hline(yintercept = par$max_te, linetype = 2, colour = "#d6604d") +
  scale_y_continuous(labels = scales::percent, limits = c(0, 0.055)) +
  labs(x = NULL, y = NULL, title = "Rolling three-month tracking error, final weights",
       subtitle = "The 5% limit (dashed line) is never breached in 702 windows") + tema
salva(g2, "te_mobile.png")
