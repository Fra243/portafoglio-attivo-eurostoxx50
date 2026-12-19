# Dal giudizio al peso: la regola in cinque passi.
# I passi 1-4 sono formule chiuse; il passo 5 è un algoritmo di rientro sui limiti di rischio.
# Lo script confronta il risultato con i pesi finali del modello Excel (data/titoli.csv, colonna peso_finale).
source("R/00_impostazioni.R")
d <- carica_dati(); t <- d$titoli
b <- t$peso_indice / sum(t$peso_indice)            # pesi dell'indice, riportati a 1
conv <- t$convinzione
stabile <- t$gruppo %in% gruppi_stabili

# Passo 1: escono i giudizi negativi e i neutrali fuori da un gruppo stabile
esce <- conv < 0 | (conv == 0 & !stabile)
L <- sum(b[esce])

# Passo 2: i neutrali dei gruppi stabili restano al peso dell'indice
# Passo 3: il peso liberato va ai positivi, in proporzione a peso indice × convinzione
pos <- conv > 0
Sigma <- sum(conv[pos] * b[pos])
w3 <- ifelse(esce, 0, ifelse(pos, b * (1 + conv * L / Sigma), b))

# Passo 4: tetto del 10%; l'eccedenza torna agli altri positivi con la stessa formula
sopra <- w3 > par$max_peso
k4 <- (L - sum(par$max_peso - b[sopra])) / sum((conv * b)[pos & !sopra])
w4 <- ifelse(sopra, par$max_peso, ifelse(pos, b * (1 + conv * k4), w3))

cat(sprintf("Passo 1  L = %.3f punti (negativi %.3f)\n", 100 * L, 100 * sum(b[conv < 0])))
cat(sprintf("Passo 3  Σ = %.3f, L/Σ = %.4f: un +1 vale %.3f volte l'indice, un +2 %.3f\n",
            100 * Sigma, L / Sigma, 1 + L / Sigma, 1 + 2 * L / Sigma))
cat(sprintf("Passo 4  nuovo rapporto %.4f, somma dei pesi %.6f\n", k4, sum(w4)))

# Passo 5: rientro sui limiti di rischio.
# Infineon resta al peso dell'indice per la regola di monitoraggio (chiusura sotto il minimo dei tre mesi, 20/11).
# Finché un titolo supera il 15% del rischio attivo o un gruppo il 20%, il titolo con la quota più alta
# (nel gruppo, se è il gruppo a sforare) si sposta del 5% della distanza verso il peso dell'indice;
# la differenza la cedono, o la ricevono, i sovrappesi in proporzione al loro peso attivo.
S <- cov_annua(d$R)
fisso <- t$ticker == "IFX.DE"
rientro <- function(w, fisso) {
  w[fisso] <- b[fisso]
  # ridistribuisce sui positivi non fissi la differenza creata fissando Infineon
  libero <- pos & !fisso
  w[libero] <- w[libero] + (1 - sum(w)) * (w[libero] - b[libero]) / sum(w[libero] - b[libero])
  for (it in 1:5000) {
    ra <- rischio_attivo(w - b, S)
    qg <- quote_gruppo(ra$quota, t$gruppo)
    if (max(ra$quota) <= par$max_quota && max(qg) <= par$max_quota_gr) break
    if (max(ra$quota) - par$max_quota >= max(qg) - par$max_quota_gr) {
      i <- which.max(ra$quota)
    } else {
      g <- names(which.max(qg)); cand <- which(t$gruppo == g & !fisso)
      i <- cand[which.max(ra$quota[cand])]
    }
    dw <- par$passo_rientro * (b[i] - w[i])
    w[i] <- w[i] + dw
    don <- setdiff(which(w - b > 1e-12 & !fisso), i)
    w[don] <- w[don] - dw * (w[don] - b[don]) / sum(w[don] - b[don])
  }
  attr(w, "iterazioni") <- it
  w
}
w5 <- rientro(w4, fisso)
wf <- t$peso_finale / 100

ra5 <- rischio_attivo(w5 - b, S); raf <- rischio_attivo(wf - b, S)
cat(sprintf("Passo 5  %d iterazioni; TE 5 mesi algoritmo %s, pesi del modello Excel %s\n",
            attr(w5, "iterazioni"), pct(ra5$te), pct(raf$te)))
cat(sprintf("         scarto massimo fra algoritmo e pesi del modello Excel: %.2f punti (%s)\n",
            100 * max(abs(w5 - wf)), t$titolo[which.max(abs(w5 - wf))]))

tab <- data.frame(ticker = t$ticker, titolo = t$titolo, gruppo = t$gruppo, convinzione = conv,
                  peso_indice = 100 * b, passo3 = 100 * w3, passo4 = 100 * w4, passo5_algoritmo = 100 * w5,
                  peso_finale = 100 * wf, quota_rischio_finale = raf$quota)
tab[, 5:10] <- round(tab[, 5:10], 4)
write.csv(tab, "output/tabelle/regola_pesi.csv", row.names = FALSE)
print(tab[order(-tab$peso_finale), c("titolo", "convinzione", "peso_indice", "passo4", "passo5_algoritmo", "peso_finale")][1:28, ], row.names = FALSE, digits = 3)

# Grafico: pesi attivi finali, colorati per convinzione
tab$giudizio <- factor(ifelse(conv > 0, "Positive", ifelse(conv == 0, "Neutral", "Negative")),
                       levels = c("Positive", "Neutral", "Negative"))
tab$attivo <- tab$peso_finale - tab$peso_indice
g <- ggplot(tab[abs(tab$attivo) > 0.005, ], aes(reorder(titolo, attivo), attivo, fill = giudizio)) + geom_col() + coord_flip() +
  geom_hline(yintercept = 0, colour = "grey40") +
  scale_fill_manual(values = c(Positive = col$port, Neutral = "grey70", Negative = col$neg)) +
  labs(x = NULL, y = "Active weight vs the index (percentage points)", fill = "View on the stock",
       title = "Every weight follows from the view on the stock",
       subtitle = "Positive views are overweighted, negative ones dropped. ASML, Schneider and Santander stay\npartly in the portfolio because removing them would breach the risk limits (step 5)",
       caption = fonte) + tema + theme(panel.grid.major.y = element_blank())
salva(g, "pesi_attivi.png", h = 8)
