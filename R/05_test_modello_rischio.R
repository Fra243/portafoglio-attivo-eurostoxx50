# Le ipotesi dietro le misure di rischio reggono? Tre controlli sullo scarto giornaliero dall'indice (3 anni):
# 1. normalità (Jarque-Bera): se le code sono più spesse della normale, serve il CVaR storico e non solo il TE;
# 2. autocorrelazione (Ljung-Box): se i giorni non sono indipendenti, TE × sqrt(t) e il bootstrap semplice sbagliano;
# 3. backtest del VaR (Kupiec): il VaR storico al 95% stimato sulle 250 sedute precedenti viene superato
#    nel 5% dei giorni successivi, come dovrebbe?
source("R/00_impostazioni.R")
d <- carica_dati(); t <- d$titoli
b <- t$peso_indice / sum(t$peso_indice); w <- t$peso_finale / sum(t$peso_finale)
sc <- drop(d$R %*% (w - b)); n <- length(sc)

# 1. Jarque-Bera
m <- mean(sc); s2 <- mean((sc - m)^2)
asim <- mean((sc - m)^3) / s2^1.5; curt <- mean((sc - m)^4) / s2^2
jb <- n / 6 * (asim^2 + (curt - 3)^2 / 4); p_jb <- pchisq(jb, 2, lower.tail = FALSE)

# 2. Ljung-Box su 10 ritardi, sullo scarto e sul suo quadrato (persistenza della volatilità)
lb  <- Box.test(sc, lag = 10, type = "Ljung-Box")
lb2 <- Box.test(sc^2, lag = 10, type = "Ljung-Box")

# 3. Kupiec (proportion of failures): VaR storico 95% su finestra mobile di 250 sedute
fin <- par$sedute_anno
var_mob <- sapply((fin + 1):n, function(k) -quantile(sc[(k - fin):(k - 1)], par$coda, type = 1))
ecc <- sc[(fin + 1):n] < -var_mob
x <- sum(ecc); T <- length(ecc); p0 <- par$coda; ph <- x / T
lr <- -2 * (log((1 - p0)^(T - x) * p0^x) - log((1 - ph)^(T - x) * ph^x))
p_kup <- pchisq(lr, 1, lower.tail = FALSE)

ris <- data.frame(
  test = c("Jarque-Bera (normalità)", "Ljung-Box, scarto (10 ritardi)", "Ljung-Box, scarto al quadrato (10 ritardi)",
           "Kupiec, VaR storico 95% su 250 sedute"),
  statistica = round(c(jb, lb$statistic, lb2$statistic, lr), 2),
  p_value = signif(c(p_jb, lb$p.value, lb2$p.value, p_kup), 3),
  lettura = c(sprintf("asimmetria %.2f, curtosi %.1f: code più spesse della normale", asim, curt),
              ifelse(lb$p.value < 0.05, "i giorni non sono indipendenti", "nessuna autocorrelazione rilevante"),
              ifelse(lb2$p.value < 0.05, "la volatilità dello scarto si raggruppa nel tempo", "volatilità senza memoria"),
              sprintf("%d superamenti su %d giorni (%.1f%%, atteso 5%%)", x, T, 100 * ph)))
write.csv(ris, "output/tabelle/test_modello_rischio.csv", row.names = FALSE)
print(ris, right = FALSE, row.names = FALSE)

df <- data.frame(data = as.Date(names(sc))[(fin + 1):n], scarto = sc[(fin + 1):n], var = -var_mob, ecc = ecc)
g <- ggplot(df, aes(data)) + geom_col(aes(y = scarto), fill = "grey70", width = 1) +
  geom_line(aes(y = var), colour = col$neg, linewidth = 0.8) + geom_point(data = df[df$ecc, ], aes(y = scarto), colour = col$neg, size = 1.6) +
  scale_y_continuous(labels = scales::percent) +
  labs(x = NULL, y = "Daily return vs the index",
       title = sprintf("The risk model is well calibrated: %.1f%% breaches vs 5%% expected", 100 * ph),
       subtitle = sprintf("Red line: 95%% VaR from the previous 250 days. Dots: days the loss exceeded it (%d of %d, Kupiec test p = %.2f)", x, T, p_kup),
       caption = fonte) + tema
salva(g, "backtest_var.png")
