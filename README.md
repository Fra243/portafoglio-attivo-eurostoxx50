# Battere l'EURO STOXX 50 senza prendere più rischio di mercato

**Un modello che trasforma i giudizi su 50 titoli in pesi di portafoglio controllati dal rischio, verificato fuori campione e messo alla prova con test statistici.**

![R](https://img.shields.io/badge/R-276DC3?logo=r&logoColor=white)
![Excel](https://img.shields.io/badge/Excel-217346?logo=microsoftexcel&logoColor=white)
![ANOVA](https://img.shields.io/badge/ANOVA-test%20di%20permutazione-555)
![Bootstrap](https://img.shields.io/badge/block%20bootstrap-backtest%20VaR-555)
![Risk](https://img.shields.io/badge/risk%20budgeting-tracking%20error%20%C2%B7%20CVaR-555)

| | |
|---|---|
| **Domanda** | Si può fare meglio dell'indice in un mese senza ottenere il vantaggio da un beta più alto, cioè scommettendo sulla direzione del mercato? |
| **Metodo** | ANOVA per capire dove cercare il vantaggio → regola in 5 passi dai giudizi ai pesi → budget di rischio → verifica fuori campione → test sulle ipotesi |
| **Risultato** | **+1,04 punti sull'indice** in 19 sedute (+0,04% contro −1,00%), alfa di Jensen **+0,98**, beta 0,96. Le scelte sui titoli valgono +0,99 punti, il beta solo +0,03. |
| **Quanto è solido** | Un block bootstrap dà p = 0,07: il risultato è incoraggiante, ma un mese non basta per escludere la fortuna. |

![Novembre 2026: portafoglio contro indice](output/grafici/novembre.png)

## Le risposte del progetto

### 1. Dove sta il vantaggio? Nella singola società, non nel settore o nel paese

Un'ANOVA ripetuta su **616 settimane** (2015-2026) regredisce il rendimento di ogni titolo meno l'indice su settore e paese. Il settore spiega il 26% delle differenze fra titoli e il paese il 7%; insieme arrivano al 31%. Il restante **69% non dipende né dal settore né dal paese**: è legato alla singola società e a fattori di stile (dimensione, valore, momentum) che questa analisi non separa. Per questo ho cercato il vantaggio nell'analisi dei singoli titoli e non nella scelta dei settori.

Il test di permutazione esclude che il risultato sia un artefatto: con le etichette di settore assegnate a caso, in 500 prove l'R² medio arriva al massimo al 10%, contro il 26% osservato (p = 0,002).

![ANOVA settore e paese](output/grafici/anova_settore_paese.png)

### 2. Come si passa dal giudizio al peso? Con una regola uguale per tutti

Ogni titolo ha una convinzione da −2 a +2, ricavata dall'analisi fondamentale e tecnica. Una regola in cinque passi la trasforma in peso, così nessun peso è deciso a mano:

1. escono i giudizi negativi e i neutrali isolati, e si liberano 42,39 punti di peso;
2. i neutrali che si muovono insieme ad altri titoli (banche, aerospazio, …) restano al peso dell'indice;
3. il peso liberato va ai positivi: `peso = peso_indice × (1 + convinzione × L/Σ)`;
4. nessun titolo supera il 10% del portafoglio;
5. un titolo che genera più del 15% del rischio attivo, o un gruppo che ne genera più del 20%, rientra verso l'indice a piccoli passi.

L'implementazione in R riproduce esattamente i passi 1–4 del modello Excel. Il passo 5, che era stato applicato a mano, è riscritto come algoritmo e arriva a **0,19 punti** dai pesi effettivi.

![Pesi attivi](output/grafici/pesi_attivi.png)

### 3. Il rischio resta sotto controllo? Sì, ogni limite è verificato dal codice

| Limite | Valore nel portafoglio |
|---|---|
| Tracking error ≤ 5% | 2,34% ex ante (2,56% con covarianza Ledoit-Wolf); 2,53% sui 3 anni; mai sopra il 5% in 702 finestre mobili di 3 mesi |
| Peso di un titolo ≤ 10% | 8,86% (Allianz) |
| Rischio attivo di un titolo ≤ 15% | 14,4% (ASML); 11,5% con covarianza Ledoit-Wolf |
| Rischio attivo di un gruppo correlato ≤ 20% | 19,8% (banche) |
| Rating ESG MSCI medio ≥ indice | 6,17 contro 6,10 |

Se un limite non è rispettato, lo script si ferma con un errore (`stopifnot`). Con 50 titoli e 106 sedute la covarianza campionaria è rumorosa e tende a sottostimare il rischio: per questo ricalcolo il tracking error anche con lo stimatore di Ledoit-Wolf, che sale di 0,2 punti e resta lontano dal limite. Sui 3 anni il beta spiega solo il 6,5% della varianza dello scarto dall'indice: **lo scarto viene dalle scelte sui titoli, non dal mercato**.

![Quote del rischio attivo](output/grafici/quote_rischio.png)

### 4. Il risultato di novembre è merito o fortuna?

- **Contro il caso:** in 20.000 mesi simulati senza capacità di scelta (block bootstrap sugli scarti dei 3 anni), uno scarto di +1,04 punti o più compare nel 6,8% dei casi.
- **Beta o scelte:** scomponendo ogni seduta in `(β − 1) × indice` più il resto, le scelte sui titoli risultano positive sia nei giorni di ribasso (+0,44) sia in quelli di rialzo (+0,55).
- **Attribuzione per titolo:** i contributi maggiori vengono da Sanofi (+0,32), Allianz (+0,31) e dal sottopeso su ASML (+0,28); i costi maggiori da Siemens (−0,19), Santander (−0,18) e SAP (−0,17).

![Bootstrap](output/grafici/novembre_bootstrap.png)

<details>
<summary><b>Test sulle ipotesi del modello di rischio</b></summary>

| Test sullo scarto giornaliero (3 anni) | Risultato | Conseguenza |
|---|---|---|
| Jarque-Bera | p < 0,001, curtosi 4,1 | code più spesse della normale: oltre al tracking error serve il CVaR storico (1,33 punti al mese) |
| Ljung-Box, 10 ritardi | p = 0,55 | nessuna autocorrelazione: scalare il tracking error con √t è lecito |
| Kupiec, VaR storico 95% mobile | 26 superamenti su 514 giorni (5,1%), p = 0,95 | il VaR è ben calibrato |

Nelle finestre di coda l'indice era in rialzo 34 volte su 38: il rischio vero del portafoglio non è un crollo del mercato, ma un rialzo improvviso dei titoli tenuti sotto il peso.

![Backtest del VaR](output/grafici/backtest_var.png)
</details>

## Limiti

- Le misure sui 3 anni applicano **i pesi e i titoli di oggi** al passato: descrivono il portafoglio, non un track record, e non tengono conto dei titoli usciti dall'indice.
- La verifica copre 19 sedute e il p ≈ 0,07 non permette di escludere la fortuna.
- Una regola di monitoraggio scattata il 20/11 (Infineon) ha usato dati della prima metà del mese. Vale 0,13 punti: novembre è una verifica di coerenza, non una prova del tutto indipendente.
- Le convinzioni −2…+2 vengono da un'analisi fondamentale qualitativa, che il codice non può riprodurre.
- Il portafoglio supera di 1,4 punti il limite UCITS 5/10/40, che non era un vincolo del mandato.
- Il confronto con l'indice non considera i costi di transazione.

## Competenze

Inferenza statistica (ANOVA, test di permutazione, bootstrap a blocchi, Jarque-Bera, Ljung-Box, Kupiec) · modellazione del rischio (tracking error, scomposizione del rischio attivo, covarianza Ledoit-Wolf, VaR e CVaR storici, backtest) · CAPM e alfa di Jensen · performance attribution · costruzione di portafoglio con vincoli · R (ggplot2) · Excel con modelli a formule visibili · riproducibilità (pipeline unica, dati e output versionati)

## Struttura e riproduzione

```
data/          dati di input in CSV (estratti con data-raw/estrai_da_excel.R)
R/             01 ANOVA · 02 regola dei pesi · 03 rischio · 04 verifica di novembre · 05 test
output/        tabelle e grafici prodotti dagli script
docs/          modello Excel con le formule visibili
```

```bash
Rscript esegui_tutto.R      # circa un minuto; richiede R ≥ 4.1 con ggplot2 e scales
```

Ogni numero di questa pagina è prodotto dagli script e coincide con il modello Excel.

**Excel e R.** Il modello è nato in Excel ([`docs/modello_portafoglio.xlsx`](docs/modello_portafoglio.xlsx)), con le formule visibili perché chiunque potesse controllare ogni peso cella per cella. R lo riproduce dai dati e aggiunge quello che in un foglio di calcolo non si fa: l'ANOVA settimana per settimana, i test di permutazione, il bootstrap e il backtest.

**Dati.** Prezzi giornalieri rettificati da Yahoo Finance (9/11/2023–27/11/2026), composizione e pesi dell'indice da STOXX (novembre 2026), rating ESG MSCI da MarketScreener (23/11/2026). I dati sono riportati solo per rendere riproducibile l'analisi. L'analisi titolo per titolo dei 50 componenti, da cui vengono le convinzioni, è disponibile su richiesta.

**Uso dell'AI.** Nel progetto ho usato Claude (Anthropic) come assistente: per velocizzare la scrittura e la revisione del codice e dei testi, e per avere consigli. L'impostazione del progetto, le scelte di metodo, il controllo dei risultati e le conclusioni sono mie.
