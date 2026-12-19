# Riproduce tutte le tabelle (output/tabelle) e i grafici (output/grafici) dai dati in data/.
# Uso, dalla radice del repository:  Rscript esegui_tutto.R
pacchetti <- c("ggplot2", "scales")
mancanti <- pacchetti[!pacchetti %in% rownames(installed.packages())]
if (length(mancanti)) install.packages(mancanti, repos = "https://cloud.r-project.org")

for (f in sort(list.files("R", pattern = "^0[1-9].*\\.R$", full.names = TRUE))) {
  cat("\n==============================", f, "==============================\n")
  t0 <- Sys.time()
  local(source(f, local = TRUE, encoding = "UTF-8"))
  cat(sprintf("[%s completato in %.0f s]\n", basename(f), as.numeric(difftime(Sys.time(), t0, units = "secs"))))
}
writeLines(capture.output(sessionInfo()), "output/sessionInfo.txt")
