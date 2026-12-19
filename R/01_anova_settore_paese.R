# Premessa del criterio d'investimento: le differenze fra i rendimenti dei titoli vengono dal settore,
# dal paese o dalla singola società? ANOVA ripetuta su ogni settimana dal 2015 al 2026:
# variabile = rendimento settimanale del titolo meno l'indice, fattori = supersettore (18) e paese (8).
source("R/00_impostazioni.R")
s  <- read.csv("data/rendimenti_settimanali_attivi.csv", check.names = FALSE)
cl <- read.csv("data/classificazione_anova.csv", stringsAsFactors = FALSE)
Y  <- as.matrix(s[, -1]); data <- as.Date(s$data)
settore <- cl$supersettore[match(colnames(Y), cl$ticker)]
paese   <- cl$paese[match(colnames(Y), cl$ticker)]
stopifnot(!anyNA(settore), !anyNA(paese))

r2c  <- function(m) summary(m)$adj.r.squared
pval <- function(m) { f <- summary(m)$fstatistic; unname(pf(f[1], f[2], f[3], lower.tail = FALSE)) }
an <- do.call(rbind, lapply(seq_len(nrow(Y)), function(k) {
  y <- Y[k, ]; ok <- !is.na(y)
  if (sum(ok) < 40) return(NULL)
  ms <- lm(y[ok] ~ settore[ok]); mp <- lm(y[ok] ~ paese[ok]); me <- lm(y[ok] ~ settore[ok] + paese[ok])
  data.frame(data = data[k], r2_settore = r2c(ms), r2_paese = r2c(mp), r2_insieme = r2c(me),
             p_settore = pval(ms), p_paese = pval(mp), p_paese_dato_settore = anova(ms, me)[2, "Pr(>F)"])
}))

# Test di permutazione: se le etichette di settore fossero assegnate a caso ai titoli, quanto R² medio
# si otterrebbe? Le etichette si rimescolano fra i titoli (stesse dimensioni dei gruppi), 500 volte.
r2_rapido <- function(Y, g) {                         # R² corretto di un'ANOVA a un fattore, settimana per settimana
  apply(Y, 1, function(y) {
    ok <- !is.na(y); y <- y[ok]; gg <- g[ok]; n <- length(y); k <- length(unique(gg))
    if (n < 40) return(NA)
    sst <- sum((y - mean(y))^2); ssw <- sum((y - ave(y, gg))^2)
    1 - (ssw / (n - k)) / (sst / (n - 1))
  })
}
set.seed(2026)
oss_s <- mean(r2_rapido(Y, settore), na.rm = TRUE); oss_p <- mean(r2_rapido(Y, paese), na.rm = TRUE)
perm_s <- replicate(500, mean(r2_rapido(Y, sample(settore)), na.rm = TRUE))
perm_p <- replicate(500, mean(r2_rapido(Y, sample(paese)), na.rm = TRUE))

sintesi <- data.frame(
  misura = c("Settimane", "R² corretto medio: settore", "R² corretto medio: paese", "R² corretto medio: settore e paese insieme",
             "Quota lasciata alla singola società", "Settimane con il settore significativo (5%)",
             "Settimane con il paese significativo (5%)", "Settimane con il paese significativo dato il settore",
             "Permutazione del settore: R² medio con etichette a caso (massimo su 500)", "p di permutazione, settore",
             "Permutazione del paese: R² medio con etichette a caso (massimo su 500)", "p di permutazione, paese"),
  valore = c(nrow(an), mean(an$r2_settore), mean(an$r2_paese), mean(an$r2_insieme), 1 - mean(an$r2_insieme),
             mean(an$p_settore < 0.05), mean(an$p_paese < 0.05), mean(an$p_paese_dato_settore < 0.05),
             max(perm_s), (1 + sum(perm_s >= oss_s)) / 501, max(perm_p), (1 + sum(perm_p >= oss_p)) / 501))
sintesi$valore <- round(sintesi$valore, 4)
write.csv(sintesi, "output/tabelle/anova_sintesi.csv", row.names = FALSE)
print(sintesi, right = FALSE, row.names = FALSE)

an$anno <- as.integer(format(an$data, "%Y"))
per_anno <- aggregate(cbind(r2_settore, r2_paese, r2_insieme) ~ anno, data = an, FUN = mean)
write.csv(per_anno, "output/tabelle/anova_per_anno.csv", row.names = FALSE)

lg <- rbind(data.frame(anno = per_anno$anno, r2 = per_anno$r2_settore, fattore = "Sector"),
            data.frame(anno = per_anno$anno, r2 = per_anno$r2_paese, fattore = "Country"))
g <- ggplot(lg, aes(factor(anno), r2, fill = fattore)) + geom_col(position = "dodge") +
  scale_y_continuous(labels = scales::percent_format(accuracy = 1)) +
  scale_fill_manual(values = c(Sector = "#2166ac", Country = "#d6604d")) +
  labs(x = NULL, y = "Mean adjusted R²", fill = NULL,
       title = "Sector explains differences between stocks about four times more than country",
       subtitle = sprintf("ANOVA over %d weeks, 2015-2026: sector %s, country %s, together %s; the rest is not explained by either",
                          nrow(an), pct(mean(an$r2_settore), 0), pct(mean(an$r2_paese), 0), pct(mean(an$r2_insieme), 0))) + tema
salva(g, "anova_settore_paese.png")
