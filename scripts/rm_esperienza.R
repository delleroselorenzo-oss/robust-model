######################################################################
# rm_esperienza.R - riunisce l'esperienza delle esecuzioni passate
#   Rscript rm_esperienza.R <cartella> [<cartella> ...]
# Ogni esecuzione scrive output/esperienza.csv (una riga: dataset, obiettivo, errore fuori campione dopo ogni passo).
# Qui si legge quante volte ogni passo ha aiutato o peggiorato, per tipo di y e quantita' di dati per parametro.
# Serve a orientare le scelte e a trovare regole da rivedere: un default si cambia solo dopo la suite.
######################################################################
dirs <- commandArgs(trailingOnly = TRUE); if (!length(dirs)) stop("uso: Rscript rm_esperienza.R <cartella> [...]")
f <- unique(unlist(lapply(dirs, list.files, pattern = "^esperienza\\.csv$", recursive = TRUE, full.names = TRUE)))
if (!length(f)) stop("nessun esperienza.csv trovato")
E <- do.call(rbind, lapply(f, read.csv, stringsAsFactors = FALSE))
E <- E[!duplicated(E[c("dataset", "y", "obiettivo", "errore", "finale", "passo_usato")]), ]
E$dati_per_parametro <- cut(E$n / E$parametri, c(0, 20, 50, Inf), labels = c("pochi (< 20)", "medi (20-50)", "molti (> 50)"))
cat("esecuzioni:", nrow(E), " dataset:", length(unique(E$dataset)), "\n")
passi <- list(quantitativa = c("iniziale", "collinearita", "trasformazioni", "selezione", "finale"), binaria = c("completo", "aic", "finale"))
nomi <- c(collinearita = "togliere x collineari", trasformazioni = "trasformare y e x", selezione = "togliere i termini deboli", finale = "togliere gli influenti", aic = "stepAIC", "taglio p > 0,05")
out <- do.call(rbind, lapply(names(passi), function(t) { P <- passi[[t]]; e <- E[E$tipo == t, ]; if (!nrow(e)) return(NULL)
  do.call(rbind, lapply(seq_along(P)[-1], function(i) do.call(rbind, lapply(split(e, e$dati_per_parametro, drop = TRUE), function(z) {
    v <- 100 * (z[[P[i]]] / z[[P[i - 1]]] - 1); v <- v[is.finite(v)]; if (!length(v)) return(NULL)
    data.frame(y = t, passo = if (t == "binaria" && P[i] == "finale") nomi[[6]] else nomi[[P[i]]], dati = as.character(z$dati_per_parametro[1]), casi = length(v), aiuta = sum(v < -1), indifferente = sum(abs(v) <= 1),
               peggiora = sum(v > 1), variazione_mediana_pct = round(median(v), 1)) })))) }))
rownames(out) <- NULL; print(out, row.names = FALSE)
cat("\nvariazione dell'errore su casi mai visti rispetto al passo precedente: negativa = il passo aiuta (soglia 1%)\n")
