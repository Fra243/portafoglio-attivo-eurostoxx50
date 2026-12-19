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
gg <- rbind(data.frame(seduta = d$date_nov, valore = 100 * (vp - 1), serie = "Portafoglio"),
            data.frame(seduta = d$date_nov, valore = 100 * (vi - 1), serie = "EURO STOXX 50 ricostruito"))
g1 <- ggplot(gg, aes(seduta, valore, colour = serie)) + geom_line(linewidth = 0.9) + geom_hline(yintercept = 0, colour = "grey60") +
  scale_colour_manual(values = c("Portafoglio" = "#2166ac", "EURO STOXX 50 ricostruito" = "grey45")) +
  labs(x = NULL, y = "Rendimento dal 2/11 (%)", colour = NULL,
       title = sprintf("Novembre 2026: portafoglio %+.2f%%, indice %+.2f%%", 100 * Rp, 100 * Ri),
       subtitle = "Titoli comprati alla chiusura del 2/11 e tenuti; 19 sedute") + tema
salva(g1, "novembre.png")

ab <- rbind(head(attr_t, 6), tail(attr_t, 6))
g2 <- ggplot(ab, aes(reorder(titolo, contributo), contributo, fill = contributo > 0)) + geom_col(show.legend = FALSE) +
  coord_flip() + scale_fill_manual(values = c("TRUE" = "#2166ac", "FALSE" = "#d6604d")) +
  labs(x = NULL, y = "Contributo allo scarto (punti)", title = "Attribuzione dello scarto di novembre",
       subtitle = "Peso attivo × (rendimento del titolo − rendimento dell'indice); i 6 migliori e i 6 peggiori") + tema
salva(g2, "novembre_attribuzione.png", h = 5)

g3 <- ggplot(data.frame(x = 100 * sim), aes(x)) + geom_histogram(bins = 60, fill = "grey70") +
  geom_vline(xintercept = 100 * (Rp - Ri), colour = "#2166ac", linewidth = 1) +
  labs(x = "Scarto dall'indice in 19 sedute (punti)", y = NULL,
       title = "Lo scarto di novembre contro il caso",
       subtitle = sprintf("20.000 mesi simulati senza capacità di scelta (block bootstrap); la linea è il risultato reale, p = %.3f", p_boot)) + tema
salva(g3, "novembre_bootstrap.png")
