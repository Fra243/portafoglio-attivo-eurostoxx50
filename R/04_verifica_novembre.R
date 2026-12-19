# Verifica sul mese di gestione: titoli comprati alla chiusura del 2/11/2026 e tenuti fino al 27/11 (19 sedute).
# L'indice di confronto è l'EURO STOXX 50 ricostruito con i pesi ufficiali e gli stessi prezzi rettificati.
source("R/00_impostazioni.R")
d <- carica_dati(); t <- d$titoli; P <- d$Pnov
b <- t$peso_indice / sum(t$peso_indice); w <- t$peso_finale / sum(t$peso_finale)

rel <- sweep(P, 2, P[1, ], "/")                     # prezzo / prezzo del 2/11
vp <- drop(rel %*% w); vi <- drop(rel %*% b)          # buy and hold: i pesi si muovono con i prezzi
rp <- vp[-1] / vp[-length(vp)] - 1; ri <- vi[-1] / vi[-length(vi)] - 1
sc <- rp - ri; ns <- length(sc)
Rp <- tail(vp, 1) - 1; Ri <- tail(vi, 1) - 1

# Beta dei tre anni (stesso calcolo di 02_rischio.R) e tracking error dei tre anni
R3 <- d$R; beta <- unname(coef(lm(drop(R3 %*% w) ~ drop(R3 %*% b)))[2])
te3 <- sd(drop(R3 %*% (w - b))) * sqrt(par$sedute_anno)

# Alfa di Jensen sul periodo: Rp - [rf + β (Ri - rf)], con rf riportato a 19 sedute
rf_p <- par$rf * ns / par$sedute_anno
alfa <- Rp - (rf_p + beta * (Ri - rf_p))

# Lo scarto è rumore? Con il TE dei tre anni lo scarto tipico in 19 sedute è TE × sqrt(19/250)
sd_caso <- te3 * sqrt(ns / par$sedute_anno); z <- (Rp - Ri) / sd_caso

# Controllo non parametrico: block bootstrap degli scarti giornalieri dei tre anni, centrati a zero
# (nessuna capacità di scelta), blocchi di 5 sedute per conservare la dipendenza fra giorni vicini
set.seed(2026)
sc3 <- drop(R3 %*% (w - b)); sc3 <- sc3 - mean(sc3)
blocco <- 5; nb <- ceiling(ns / blocco)
sim <- replicate(20000, {
  inizi <- sample.int(length(sc3) - blocco + 1, nb, replace = TRUE)
  x <- sc3[as.vector(outer(0:(blocco - 1), inizi, "+"))][1:ns]
  prod(1 + x) - 1
})
p_boot <- mean(sim >= Rp - Ri)

# Scarto di ogni seduta diviso fra beta, (β - 1) × indice, e scelte sui titoli
parte_beta <- (beta - 1) * ri; parte_scelte <- sc - parte_beta
giu <- ri < 0
scomp <- data.frame(sedute = c(sprintf("%d di ribasso", sum(giu)), sprintf("%d di rialzo", sum(!giu)), "Mese"),
  scarto = 100 * c(sum(sc[giu]), sum(sc[!giu]), sum(sc)),
  dovuto_al_beta = 100 * c(sum(parte_beta[giu]), sum(parte_beta[!giu]), sum(parte_beta)),
  dovuto_alle_scelte = 100 * c(sum(parte_scelte[giu]), sum(parte_scelte[!giu]), sum(parte_scelte)),
  sedute_scelte_positive = c(sum(parte_scelte[giu] > 0), sum(parte_scelte[!giu] > 0), sum(parte_scelte > 0)))

# Attribuzione per titolo: peso attivo × (rendimento del titolo - rendimento dell'indice)
r_tit <- P[nrow(P), ] / P[1, ] - 1
attr_t <- data.frame(titolo = t$titolo, peso_attivo = 100 * (w - b), rendimento = 100 * r_tit,
                     contributo = 100 * (w - b) * (r_tit - Ri))
attr_t <- attr_t[order(-attr_t$contributo), ]

cat(sprintf("Portafoglio %+.3f%%, indice %+.3f%%, scarto %+.3f punti\n", 100 * Rp, 100 * Ri, 100 * (Rp - Ri)))
cat(sprintf("Sedute sopra l'indice: %d su %d; nei %d ribassi dell'indice: portafoglio %.3f%% contro %.3f%% (meglio in %d)\n",
            sum(sc > 0), ns, sum(giu), 100 * mean(rp[giu]), 100 * mean(ri[giu]), sum(sc[giu] > 0)))
cat(sprintf("Beta 3 anni %.4f, alfa di Jensen %+.3f punti\n", beta, 100 * alfa))
cat(sprintf("Scarto tipico dovuto al caso %.2f punti: lo scarto vale %.2f volte, p unilaterale normale %.3f (circa 1 su %.0f)\n",
            100 * sd_caso, z, 1 - pnorm(z), 1 / (1 - pnorm(z))))
cat(sprintf("Block bootstrap (20.000 mesi simulati senza capacità di scelta): p = %.3f\n", p_boot))
cat(sprintf("Somma degli scarti giornalieri %.3f; somma dei contributi per titolo %.3f (= scarto del mese)\n\n",
            100 * sum(sc), sum(attr_t$contributo)))
print(scomp, digits = 2, row.names = FALSE)
cat("\nContributi maggiori e costi maggiori (punti):\n")
print(rbind(head(attr_t, 4), tail(attr_t, 4)), digits = 2, row.names = FALSE)

giorni <- data.frame(seduta = d$date_nov[-1], portafoglio = 100 * rp, indice = 100 * ri, scarto = 100 * sc,
                     portafoglio_cum = 100 * (vp[-1] - 1), indice_cum = 100 * (vi[-1] - 1))
write.csv(giorni, "output/tabelle/novembre_sedute.csv", row.names = FALSE)
write.csv(attr_t, "output/tabelle/novembre_attribuzione.csv", row.names = FALSE)
write.csv(scomp, "output/tabelle/novembre_beta_scelte.csv", row.names = FALSE)
write.csv(data.frame(misura = c("rendimento_portafoglio", "rendimento_indice", "scarto_punti", "alfa_jensen_punti",
                                "z_scarto", "p_normale", "p_block_bootstrap"),
                     valore = c(100 * Rp, 100 * Ri, 100 * (Rp - Ri), 100 * alfa, z, 1 - pnorm(z), p_boot)),
          "output/tabelle/novembre_sintesi.csv", row.names = FALSE)

# Grafici
gg <- rbind(data.frame(seduta = d$date_nov, valore = 100 * (vp - 1), serie = "Portfolio"),
            data.frame(seduta = d$date_nov, valore = 100 * (vi - 1), serie = "EURO STOXX 50 (rebuilt)"))
nastro <- data.frame(seduta = d$date_nov, p = 100 * (vp - 1), i = 100 * (vi - 1))
ultimo <- gg[gg$seduta == max(gg$seduta), ]
g1 <- ggplot(gg, aes(seduta, valore)) +
  geom_ribbon(data = nastro, aes(seduta, ymin = pmin(p, i), ymax = pmax(p, i)), inherit.aes = FALSE, fill = col$chiaro, alpha = 0.5) +
  geom_hline(yintercept = 0, colour = "grey60") +
  geom_line(aes(colour = serie), linewidth = 1.2) +
  geom_point(data = ultimo, aes(colour = serie), size = 2.5) +
  geom_text(data = ultimo, aes(colour = serie, label = sprintf("%s %+.2f%%", sub(" (rebuilt)", "", serie, fixed = TRUE), valore)),
            hjust = -0.08, fontface = "bold", size = 3.8) +
  scale_colour_manual(values = c("Portfolio" = col$port, "EURO STOXX 50 (rebuilt)" = col$indice), guide = "none") +
  scale_x_date(date_labels = "%d %b", date_breaks = "1 week", expand = expansion(mult = c(0.02, 0.34))) +
  labs(x = NULL, y = "Cumulative return since 2 Nov (%)",
       title = sprintf("Out of sample, the portfolio beat the index by %.2f points in November", 100 * (Rp - Ri)),
       subtitle = sprintf("Weights fixed at the 2 Nov close and held for 19 trading days.\nStock selection added value on both up days (%+.2f pts) and down days (%+.2f pts)",
                         scomp$dovuto_alle_scelte[2], scomp$dovuto_alle_scelte[1]),
       caption = fonte) + tema
salva(g1, "novembre.png")

ab <- rbind(head(attr_t, 6), tail(attr_t, 6))
g2 <- ggplot(ab, aes(reorder(titolo, contributo), contributo, fill = contributo > 0)) + geom_col(show.legend = FALSE) +
  coord_flip() + scale_fill_manual(values = c("TRUE" = "#2166ac", "FALSE" = "#d6604d")) +
  labs(x = NULL, y = "Contribution to excess return (points)", title = "November excess return attribution",
       subtitle = "Active weight × (stock return − index return); top 6 and bottom 6") + tema
salva(g2, "novembre_attribuzione.png", h = 5)

reale <- 100 * (Rp - Ri)
g3 <- ggplot(data.frame(x = 100 * sim), aes(x, fill = x >= reale)) +
  geom_histogram(binwidth = 0.08, boundary = reale, colour = "white", linewidth = 0.1) +
  geom_vline(xintercept = reale, colour = col$port, linewidth = 1) +
  annotate("label", x = reale + 0.08, y = Inf, vjust = 1.3, hjust = 0, size = 3.6, label.size = 0, fill = "white",
           colour = col$port, label = sprintf("November: %+.2f pts\nmatched by luck in only\n%s of random months", reale, pct(p_boot, 1))) +
  scale_fill_manual(values = c("TRUE" = col$port, "FALSE" = "grey80"), guide = "none") +
  scale_y_continuous(labels = NULL) +
  labs(x = "Excess return over 19 trading days (points)", y = NULL,
       title = "Skill or luck? Encouraging, but one month is not proof",
       subtitle = "20,000 simulated months with no stock-picking skill (block bootstrap of 3 years of daily active returns).\nOnly the blue tail does as well as November: p = %.3f" |> sprintf(p_boot),
       caption = fonte) + tema + theme(panel.grid.major.y = element_blank())
salva(g3, "novembre_bootstrap.png")
