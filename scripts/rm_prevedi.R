######################################################################
# rm_prevedi.R - usa il modello consegnato su casi nuovi
#   Rscript rm_prevedi.R <cartella_output> <nuovi.csv> [previsioni.csv] [--corso]
# I dati nuovi hanno le stesse colonne del file originale (la y puo' mancare). Per ogni riga scrive la previsione e
# l'intervallo (y quantitativa), la probabilita' (y si'/no), le probabilita' di ogni categoria o il rischio (durate).
# Serie storiche: al posto di nuovi.csv basta il numero di periodi da prevedere (es. 12), oppure un csv con le x note in anticipo.
# --corso usa il modello del percorso del corso anche se in gara ha vinto un altro metodo.
######################################################################
args <- commandArgs(trailingOnly = TRUE); if (length(args) < 2) stop("uso: Rscript rm_prevedi.R <cartella_output> <nuovi.csv> [previsioni.csv] [--corso]")
qui <- dirname(normalizePath(sub("--file=", "", grep("--file=", commandArgs(FALSE), value = TRUE)[1])))
for (f in c("rm_lib.R", "rm_gara.R", "rm_famiglie.R", "rm_serie.R")) source(file.path(qui, f))
quale <- if ("--corso" %in% args) "corso" else "consegnato"; args <- setdiff(args, "--corso"); fm <- file.path(args[1], "modello_consegnato.rds")
if (!file.exists(fm)) stop("manca ", fm, ": lanciare prima rm_run.R (fase tutto)")
mc <- readRDS(fm)
if (mc$tipo == "serie") { prevedi_serie(mc, args[2], if (length(args) >= 3) args[3] else file.path(args[1], "previsioni.csv"), quale); quit(save = "no") }
.RM$quiet <- TRUE; .RM$reg <- data.frame(); cfg <- mc$cfg; y <- mc$y
cfg$dati <- args[2]; nuovi <- leggi_dati(cfg); n <- nrow(nuovi); nuovi$.riga <- seq_len(n)
# la y serve solo a far girare la preparazione: se manca ci va un valore di comodo, che non entra nella previsione
com <- if (is.numeric(mc$st$d_imp[[y]])) median(mc$st$d_imp[[y]], na.rm = TRUE) else mc$st$d_imp[[y]][1]
if (!y %in% names(nuovi) && !nzchar(cfg$codice_preparazione %||% "")) nuovi[[y]] <- com else if (y %in% names(nuovi)) nuovi[[y]][is.na(nuovi[[y]])] <- com
cfg$righe_doppie <- "tieni"; cfg$deduplica <- ""; if (nzchar(cfg$gruppo %||% "") && !all(all.vars(parse(text = cfg$gruppo)) %in% names(nuovi))) cfg$gruppo <- ""      # senza la colonna dell'unita' ogni caso e' un'unita' nuova
cfg$filtro <- if (grepl(paste0("\\b", y, "\\b"), cfg$filtro %||% "")) "" else cfg$filtro
d <- prepara_base(nuovi, cfg)
p <- if (mc$tipo %in% c("ordinale", "nominale", "durata")) prevedi_famiglia(mc, d, quale) else {
  dv <- if (mc$tipo == "binaria") applica_logit(d, mc$st, mc$lo) else applica_stato(d, mc$st); yh <- prevedi_modello(mc, dv, quale)
  if (mc$tipo == "binaria") data.frame(probabilita = yh) else { iv <- if (quale == "corso") mc$corso$intervalli else mc$intervalli; applica_fasce(iv$fasce, yh, iv$lim) } }
out <- data.frame(riga = d$.riga, p, check.names = FALSE); tutte <- merge(data.frame(riga = seq_len(n)), out, all.x = TRUE); fo <- if (length(args) >= 3) args[3] else file.path(args[1], "previsioni.csv")
write.csv(tutte, fo, row.names = FALSE); cat(sprintf("%d righe previste su %d (le altre sono fuori dal filtro del config); modello: %s\n", nrow(out), n, if (quale == "corso") mc$corso$chi else mc$chi), "scritto:", fo, "\n")
