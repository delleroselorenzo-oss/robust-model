######################################################################
# rm_serie.R - serie storiche: una riga per periodo, si prevede il futuro dal passato
#   config: tipo_y = "serie", tempo (espressione che ordina: "as.numeric(as.Date(data))"), frequenza (12 mesi, 4 trimestri, 7 giorni...;
#   dedotta dalle date se manca), orizzonte (quanti periodi avanti), note_in_anticipo = x di cui si conosce gia' il futuro (festivita', leggi)
# Metodi in gara, dal piu' semplice: ultimo valore, stesso periodo dell'anno prima, regressione del corso (tendenza + stagione + x),
#   livellamento esponenziale (ETS), ARIMA (con le x note), media di ETS e ARIMA (combinare previsioni: Bates e Granger 1969; Makridakis)
# Verifica a origine mobile: si torna indietro nel tempo, si prevede con i soli dati di allora, si avanza e si ripete (Hyndman e
#   Athanasopoulos, Forecasting: Principles and Practice). Mescolare passato e futuro, come nei fold normali, sarebbe barare
######################################################################
nomi_serie <- c(ultimo = "ultimo valore osservato", anno_prima = "stesso periodo dell'anno prima", corso = "regressione (tendenza, stagione, variabili)", ets = "livellamento esponenziale (ETS)", arima = "ARIMA", media = "media di ETS e ARIMA")

# le date diventano giorni dal 1970 (migliaia): solo allora un passo di 1 e' un giorno; altrimenti sono anni o un indice
freq_da_date <- function(v) { p <- median(diff(v)); if (abs(p - 1 / 12) < 0.005) 12 else if (abs(p - 0.25) < 0.01) 4 else if (p >= 0.9 && p <= 1.1) (if (median(v) > 3000) 7 else 1) else if (p >= 6.5 && p <= 7.5) 52 else if (p >= 28 && p <= 31) 12 else if (p >= 89 && p <= 92) 4 else if (p >= 360 && p <= 366) 1 else NA }
prepara_serie <- function(d, cfg) {
  F <- "8_serie"; if (!requireNamespace("forecast", quietly = TRUE)) stop("per le serie storiche serve il pacchetto forecast: install.packages(\"forecast\")")
  if (!".tempo" %in% names(d)) stop("tipo_y = serie: indicare in tempo come si ordinano le righe"); d <- d[order(d$.tempo), ]; t <- as.numeric(d$.tempo)
  if (anyDuplicated(t)) stop("tempi ripetuti: ci sono piu' serie nello stesso file (o piu' righe per periodo). Scegliere una serie con filtro, oppure sommare per periodo in codice_preparazione")
  x <- setdiff(names(d), c(cfg$y, ".tempo", ".w")); nota <- intersect(unlist(cfg$note_in_anticipo), x); fq <- cfg$frequenza; if (is.null(fq)) fq <- freq_da_date(t)
  if (is.na(fq)) { fq <- 1; registra(F, "S.1", "frequenza", "non riconosciuta dalle date", "periodi per ciclo stagionale", "assunta 1 (nessuna stagione): indicarla in frequenza se la serie ha un ciclo", "PROPOSTA") } else
    registra(F, "S.1", "frequenza", fq, "periodi per ciclo stagionale (12 mesi, 4 trimestri, 7 giorni)", if (is.null(cfg$frequenza)) "dedotta dalle date" else "dal config", if (is.null(cfg$frequenza)) "AUTO" else "UTENTE")
  p <- median(diff(t)); buchi <- sum(pmax(round(diff(t) / p) - 1, 0)); y <- d[[cfg$y]]
  if (buchi > 0 && buchi <= 0.1 * nrow(d)) { pos <- cumsum(c(1, pmax(round(diff(t) / p), 1))); n <- max(pos); yy <- rep(NA_real_, n); yy[pos] <- y; X <- d[rep(NA_integer_, n), nota, drop = FALSE]; X[pos, ] <- d[nota]
    for (v in nota) { z <- X[[v]]; k <- which(is.na(z)); z[k] <- z[pmax(1, findInterval(k, which(!is.na(z))))]; X[[v]] <- z }; y <- as.numeric(forecast::na.interp(ts(yy, frequency = fq))); tt <- approx(pos, t, seq_len(n))$y; d <- X; t <- tt
    registra(F, "S.2", "periodi mancanti", buchi, "una serie storica vuole periodi tutti uguali", "riempiti per interpolazione (stagione compresa)", "AUTO")
  } else if (buchi > 0) registra(F, "S.2", "periodi mancanti", buchi, "una serie storica vuole periodi tutti uguali", "troppi per riempirli: la serie e' trattata come se i periodi fossero consecutivi", "PROPOSTA")
  alt <- setdiff(x, nota); if (length(alt)) registra(F, "S.3", "x non note in anticipo", paste(alt, collapse = ", "), "per prevedere il futuro servirebbe conoscerne il valore futuro", if (identical(cfg$obiettivo, "previsivo")) "fuori dalla previsione; se il loro futuro e' noto metterle in note_in_anticipo, altrimenti usarle in ritardo di almeno un orizzonte" else "usate solo per spiegare", "PROPOSTA")
  if (identical(cfg$obiettivo, "previsivo") || !length(alt)) X <- d[nota] else X <- d[intersect(x, names(d))]
  Xm <- if (!ncol(X)) NULL else { for (v in names(X)) if (!is.numeric(X[[v]])) X[[v]] <- factor(X[[v]]); m <- model.matrix(~ ., X)[, -1, drop = FALSE]; m <- m[, vapply(seq_len(ncol(m)), function(j) sd(m[, j]) > 0, logical(1)), drop = FALSE]; if (ncol(m)) m else NULL }
  list(y = y, t = t, f = fq, X = Xm, Xd = X, passo = p, noti = nota)
}
# logaritmo o no: si guarda se le oscillazioni crescono con il livello (Guerrero 1993)
lambda_serie <- function(y, f) if (min(y) <= 0) NULL else { l <- tryCatch(forecast::BoxCox.lambda(ts(y, frequency = f), lower = -0.5, upper = 1.5), error = function(e) 1); if (l < 0.5) 0 else NULL }
regr_serie <- function(y, f, X, lam) { n <- length(y); d <- data.frame(.z = if (is.null(lam)) y else log(y), .tt = seq_len(n)); if (f > 1 && n >= 2 * f) d$.st <- factor((seq_len(n) - 1) %% f); if (!is.null(X)) d <- cbind(d, X); lm(.z ~ ., d) }
# stima un metodo su y (i primi n periodi) e prevede h periodi: media, limiti all'80% (scala di y)
fai_serie <- function(m, y, f, h, X = NULL, Xf = NULL, lam = NULL, cfg = list()) {
  z <- ts(y, frequency = f); bi <- identical(cfg$metrica, "media") && !is.null(lam); ok <- if (is.null(X)) NULL else which(apply(X, 2, function(v) sd(v) > 0)); if (!length(ok)) ok <- NULL
  x <- if (is.null(ok)) NULL else X[, ok, drop = FALSE]; xf <- if (is.null(ok)) NULL else Xf[, ok, drop = FALSE]; mod <- NULL
  p <- switch(m, ultimo = forecast::naive(z, h = h, level = 80), anno_prima = forecast::snaive(z, h = h, level = 80),
    ets = { mod <- if (f > 24) forecast::stlm(z, lambda = lam, method = "ets") else forecast::ets(z, lambda = lam, biasadj = bi); forecast::forecast(mod, h = h, level = 80) },
    arima = { mod <- do.call(forecast::auto.arima, c(list(z, lambda = lam, biasadj = bi, approximation = length(y) > 200), if (!is.null(x)) list(xreg = x)));   # xreg = NULL scritto nella chiamata manda in errore predict()
      if (is.null(xf)) forecast::forecast(mod, h = h, level = 80) else forecast::forecast(mod, xreg = xf, level = 80) },
    corso = { mod <- regr_serie(y, f, x, lam); n <- length(y); nd <- data.frame(.tt = n + seq_len(h)); if (!is.null(mod$xlevels$.st)) nd$.st <- factor((n + seq_len(h) - 1) %% f, levels = mod$xlevels$.st); if (!is.null(xf)) nd <- cbind(nd, xf)
      q <- suppressWarnings(predict(mod, nd, interval = "prediction", level = .8)); if (!is.null(lam)) q <- exp(q) * c(if (bi) exp(sigma(mod)^2 / 2) else 1, 1, 1)[col(q)]; list(mean = q[, 1], lower = q[, 2], upper = q[, 3]) },
    media = { a <- fai_serie("ets", y, f, h, X, Xf, lam, cfg); b <- fai_serie("arima", y, f, h, X, Xf, lam, cfg); mod <- list(a$mod, b$mod); list(mean = (a$p$previsto + b$p$previsto) / 2, lower = (a$p$lo + b$p$lo) / 2, upper = (a$p$up + b$p$up) / 2) })
  list(p = data.frame(previsto = as.numeric(p$mean), lo = as.numeric(p$lower), up = as.numeric(p$upper)), mod = mod)
}
origini_serie <- function(n, f, h) { minimo <- max(2 * f + 4, 15, floor(0.5 * n)); ult <- n - h; if (ult < minimo) { minimo <- max(2 * f + 1, 10, floor(0.4 * n)); if (ult < minimo) return(integer()) }; unique(round(seq(ult, minimo, length.out = min(8, 1 + floor((ult - minimo) / max(1, floor(h / 3))))))) }

esegui_serie <- function(d, cfg) {
  F <- "8_serie"; reset_fase(F); s <- prepara_serie(d, cfg); y <- s$y; n <- length(y); f <- s$f; h <- cfg$orizzonte %||% max(1, min(if (f > 1) f else 8, floor(n / 5))); met_g <- if (identical(cfg$metrica, "media")) "RMSE" else "MAE"
  if (n < 2 * f + h || n < 20) stop("serie troppo corta: servono almeno due cicli stagionali piu' l'orizzonte (e 20 periodi)"); lam <- lambda_serie(y, f)
  registra(F, "S.4", "scala di y", if (is.null(lam)) "originale" else "logaritmo", "se le oscillazioni crescono con il livello si lavora sul logaritmo (Guerrero)", "applicata a ETS, ARIMA e regressione", "AUTO")
  M <- c("ultimo", if (f > 1) "anno_prima", "corso", "ets", "arima", "media"); hv <- h; while (!length(oo <- origini_serie(n, f, hv)) && hv > 1) hv <- hv - 1; if (!length(oo)) stop("serie troppo corta per qualunque verifica")
  if (hv < h) registra(F, "S.4b", "verifica su un orizzonte piu' corto", sprintf("chiesti %d periodi, verificabili %d", h, hv), "serie corta: oltre non c'e' passato con cui controllare", sprintf("le previsioni dal periodo %d in poi non sono verificate: dirlo", hv + 1), "PROPOSTA")
  E <- list(); for (o in oo) { cat(format(Sys.time(), "%H:%M:%S"), "  origine mobile: dati fino al periodo", o, "\n"); tr <- seq_len(o); te <- o + seq_len(hv); la <- lambda_serie(y[tr], f)
    for (m in M) { r <- tryCatch(suppressWarnings(fai_serie(m, y[tr], f, hv, s$X[tr, , drop = FALSE], s$X[te, , drop = FALSE], la, cfg))$p, error = function(e) NULL); if (!is.null(r)) E[[length(E) + 1]] <- data.frame(origine = o, passo = seq_len(hv), metodo = m, y = y[te], r) } }
  E <- do.call(rbind, E); ok <- names(which(table(E$metodo) == length(oo) * hv)); M <- M[M %in% ok]; E <- E[E$metodo %in% M, ]; E$e <- E$y - E$previsto
  # scala del MASE: errore medio di un passo della risposta banale dentro la serie (Hyndman e Koehler 2006)
  sc <- mean(abs(diff(y, lag = if (f > 1) f else 1))); tab <- as.data.frame(t(sapply(M, function(m) { e <- E$e[E$metodo == m]; c(MAE = mean(abs(e)), RMSE = sqrt(mean(e^2)), MASE = mean(abs(e)) / sc, errore_medio = mean(e)) })))
  g <- tab[[met_g]]; names(g) <- M; # scegliere ogni volta il migliore insegue il caso (poche origini): in 200 prove la media di ETS e ARIMA faceva meglio. Si cambia solo
  # se un altro metodo sbaglia almeno il 20% in meno (lezione 162)
  chi <- if ("media" %in% M) { k <- M[g < 0.8 * g[["media"]]]; if (length(k)) k[which.min(g[k])] else "media" } else names(which.min(g)); previsivo <- identical(cfg$obiettivo %||% "previsivo", "previsivo"); leg <- if (previsivo) chi else "arima"; if (!leg %in% M) leg <- chi
  banale <- min(g[intersect(c("ultimo", "anno_prima"), M)]); salva_tab(round(tab, 4), "8_gara"); salva_tab(E, "8_origini")
  registra(F, "S.5", "gara tra metodi", paste(sprintf("%s %.4g", M, g), collapse = "; "), sprintf("%s su %d origini mobili, %d periodi avanti ciascuna; la media di ETS e ARIMA, salvo che un altro metodo sbagli almeno il 20%% in meno", met_g, length(oo), hv), sprintf("si consegna: %s", nomi_serie[[leg]]), "AUTO")
  if (g[[leg]] > 0.98 * banale) registra(F, "S.6", "segnale quasi nullo", sprintf("%s: %s %.4g; ripetere il passato %.4g", nomi_serie[[leg]], met_g, g[[leg]], banale), "un modello deve battere la risposta banale", "dirlo apertamente: la serie non si prevede meglio che ripetendo il passato", "PROPOSTA")
  # intervalli: i limiti del modello sono di solito troppo stretti; si allargano quanto serve sugli errori veri a origine mobile
  liv <- cfg$livello_intervallo %||% 0.9; zv <- function(E) ifelse(E$e > 0, E$e / pmax(E$up - E$previsto, 1e-9), -E$e / pmax(E$previsto - E$lo, 1e-9)); taratura <- function(z) { z <- sort(z); z[min(length(z), ceiling((length(z) + 1) * liv))] }
  Em <- E[E$metodo == leg, ]; z <- zv(Em); cop <- mean(unlist(lapply(oo, function(o) if (length(oo) < 3) NA else z[Em$origine == o] <= taratura(z[Em$origine != o])))); k <- taratura(z)
  registra(F, "S.7", "intervallo della previsione", sprintf("intervallo al %.0f%%; copertura misurata lasciando fuori un'origine alla volta: %.0f%%", 100 * liv, 100 * cop), "limiti del modello riscalati sugli errori veri a origine mobile", if (is.finite(cop) && abs(cop - liv) > 0.07) "copertura incerta: poche origini o serie che cambia comportamento, prendere gli intervalli con cautela" else "regge", if (is.finite(cop) && abs(cop - liv) > 0.07) "PROPOSTA" else "AUTO")
  fin <- fai_serie(leg, y, f, h, s$X, if (is.null(s$X)) NULL else s$X[rep(n, h), , drop = FALSE], lam, cfg); ar <- tryCatch(fai_serie("arima", y, f, h, s$X, if (is.null(s$X)) NULL else s$X[rep(n, h), , drop = FALSE], lam, cfg)$mod, error = function(e) NULL)
  # quanto contano tendenza e stagione (STL; Wang, Smith e Hyndman 2006) e quanto resta prevedibile nei residui
  forza <- if (f > 1 && n > 2 * f) { q <- stl(ts(if (is.null(lam)) y else log(y), frequency = f), "periodic")$time.series; c(tendenza = max(0, 1 - var(q[, 3]) / var(q[, 2] + q[, 3])), stagione = max(0, 1 - var(q[, 3]) / var(q[, 1] + q[, 3]))) } else NULL
  if (!is.null(forza)) registra(F, "S.8", "tendenza e stagione", sprintf("forza della tendenza %.2f, della stagione %.2f (0 = assente, 1 = domina)", forza[1], forza[2]), "scomposizione STL", "-", "AUTO")
  co <- NULL; if (!is.null(ar)) { r <- residuals(ar); nc <- length(coef(ar)); lb <- Box.test(r, lag = max(nc + 3, min(2 * f, floor(n / 5))), type = "Ljung-Box", fitdf = min(nc, max(nc + 3, min(2 * f, floor(n / 5))) - 1))$p.value
    registra(F, "S.9", "residui dell'ARIMA", sprintf("Ljung-Box p = %s; modello %s", pval(lb), sub("^Regression with | errors$", "", forecast:::arima.string(ar, padding = FALSE))), "se nei residui resta memoria, qualcosa di prevedibile e' sfuggito", if (lb < 0.01) "resta memoria: forse una stagione non dichiarata o un cambio di comportamento" else "nessuna memoria residua", if (lb < 0.01) "PROPOSTA" else "AUTO")
    if (!is.null(s$X)) { b <- coef(ar); se <- sqrt(diag(ar$var.coef)); i <- intersect(colnames(s$X), names(b)); if (length(i)) { co <- data.frame(variabile = i, effetto = if (is.null(lam)) b[i] else 100 * (exp(b[i]) - 1), IC_2.5 = if (is.null(lam)) b[i] - 1.96 * se[i] else 100 * (exp(b[i] - 1.96 * se[i]) - 1), IC_97.5 = if (is.null(lam)) b[i] + 1.96 * se[i] else 100 * (exp(b[i] + 1.96 * se[i]) - 1), p = 2 * pnorm(-abs(b[i] / se[i])), row.names = NULL); salva_tab(co, "8_effetti") } } }
  mc <- list(tipo = "serie", y = cfg$y, chi = leg, cfg = cfg, serie = s, lam = lam, k = k, h = h, corso = list(chi = "corso"), minimo = if (min(y) >= 0) 0 else -Inf); saveRDS(mc, file.path(cfg$output, "modello_consegnato.rds"))
  fut <- if (length(s$noti)) NULL else previsioni_serie(mc, h); if (!is.null(fut)) salva_tab(fut, "8_previsioni")
  r <- list(tipo = "serie", y = cfg$y, tab = tab, chi = leg, migliore = chi, base = "corso", guida = met_g, banale = banale, n = n, f = f, h = h, hv = hv, origini = length(oo), cop = cop, liv = liv, fut = fut, forza = forza, coef = co, lam = lam, E = E, serie = s, k = k, ar = if (is.null(ar)) "" else forecast:::arima.string(ar, padding = FALSE)); saveRDS(r, file.path(cfg$output, "stato_serie.rds")); r
}
previsioni_serie <- function(mc, h, Xf = NULL, quale = "consegnato") { s <- mc$serie; p <- suppressWarnings(fai_serie(if (quale == "corso") "corso" else mc$chi, s$y, s$f, h, s$X, Xf, mc$lam, mc$cfg))$p
  data.frame(periodo = seq_len(h), tempo = max(s$t) + s$passo * seq_len(h), previsto = p$previsto, basso = pmax(p$previsto - mc$k * (p$previsto - p$lo), mc$minimo), alto = p$previsto + mc$k * (p$up - p$previsto)) }
prevedi_serie <- function(mc, arg, fo, quale = "consegnato") {
  if (grepl("^[0-9]+$", arg)) { h <- as.integer(arg); Xf <- NULL; if (!is.null(mc$serie$X)) stop("questo modello usa x note in anticipo (", paste(mc$serie$noti, collapse = ", "), "): serve un csv con i loro valori futuri") } else {
    cfg <- mc$cfg; cfg$dati <- arg; d <- leggi_dati(cfg); h <- nrow(d); Xf <- NULL
    if (!is.null(mc$serie$X)) { if (nzchar(cfg$codice_preparazione %||% "")) d <- tryCatch({ eval(parse(text = cfg$codice_preparazione)); d }, error = function(e) d); if (nzchar(cfg$tempo %||% "")) { tt <- tryCatch(with(d, eval(parse(text = cfg$tempo))), error = function(e) NULL); if (!is.null(tt)) d <- d[order(tt), ] }
      a <- mc$serie$Xd[mc$serie$noti]; b <- d[mc$serie$noti]; for (v in names(a)) if (is.factor(a[[v]])) b[[v]] <- factor(as.character(b[[v]]), levels = levels(a[[v]])); Xf <- model.matrix(~ ., rbind(a, b))[-seq_len(nrow(a)), colnames(mc$serie$X), drop = FALSE] } }
  p <- previsioni_serie(mc, h, Xf, quale); write.csv(p, fo, row.names = FALSE); cat(sprintf("%d periodi previsti; modello: %s\nscritto: %s\n", h, if (quale == "corso") "corso" else mc$chi, fo)) }

# regressione lineare su righe nel tempo: se gli errori vicini si somigliano gli errori standard normali sono troppo piccoli.
# Solo con una riga per periodo: con molte righe nello stesso giorno la domanda e' un'altra
controlla_autocorrelazione <- function(st, div, cfg) {
  t <- div$t_build; names(t) <- rownames(div$build); r <- residuals(st$fit4); t <- t[names(r)]; if (anyNA(t) || anyDuplicated(t) || length(r) < 30) return(invisible(NULL)); o <- order(t); lg <- min(10, floor(length(r) / 5)); bt <- Box.test(r[o], lag = lg, type = "Ljung-Box"); r1 <- cor(r[o][-1], r[o][-length(r)])
  if (bt$p.value >= 0.01) { registra("9_verifica", "5.6", "autocorrelazione dei residui", sprintf("correlazione tra errori vicini %.2f, Ljung-Box p = %s", r1, pval(bt$p.value)), "righe ordinate nel tempo", "assente: gli errori standard valgono", "AUTO"); return(invisible(NULL)) }
  V <- sandwich::NeweyWest(st$fit4, order.by = t, prewhite = FALSE); w <- lmtest::coeftest(st$fit4, vcov = V); h <- lmtest::coeftest(st$fit4, vcov = vc_rob(st$fit4)); tb <- data.frame(b = w[, 1], SE_HC3 = h[rownames(w), 2], SE_tempo = w[, 2], p_tempo = w[, 4]); salva_tab(tb, "9_errori_nel_tempo"); per <- rownames(w)[h[rownames(w), 4] < .05 & w[, 4] >= .05]
  registra("9_verifica", "5.6", "autocorrelazione dei residui", sprintf("correlazione tra errori vicini %.2f, Ljung-Box p = %s; errori standard corretti piu' grandi di %.0f%% (mediana)", r1, pval(bt$p.value), 100 * (median(w[, 2] / h[rownames(w), 2]) - 1)), "righe vicine nel tempo ripetono parte dell'informazione: errori standard di Newey e West (1987), tabella 9_errori_nel_tempo",
    paste0(if (length(per)) paste0("non piu' significativi: ", paste(per, collapse = ", "), ". ") else "le conclusioni reggono. ", "Se la domanda e' prevedere i prossimi periodi, provare tipo_y = \"serie\""), "PROPOSTA") }

report_serie <- function(r, cfg) {
  y <- r$y; t <- r$tab; s <- r$serie; e <- t[r$chi, r$guida]; reg <- .RM$reg; fu <- r$fut; m <- r$E[r$E$metodo == r$chi, ]
  png_r("02_serie", 9, 4.2); par_base(); nv <- min(r$n, max(6 * r$f, 60)); i <- seq(r$n - nv + 1, r$n); xl <- c(i[1], r$n + r$h); yl <- range(s$y[i], if (!is.null(fu)) c(fu$basso, fu$alto)); plot(i, s$y[i], type = "l", xlim = xl, ylim = yl, col = COL$ink2, lwd = 1.5, xlab = "periodo", ylab = y, main = paste("La serie", if (!is.null(fu)) "e la previsione"))
  if (!is.null(fu)) { k <- r$n + fu$periodo; polygon(c(k, rev(k)), c(fu$basso, rev(fu$alto)), col = adjustcolor(COL$arancio, .2), border = NA); lines(c(r$n, k), c(s$y[r$n], fu$previsto), col = COL$arancio, lwd = 2) }; dev.off()
  ps <- tapply(abs(m$e), m$passo, mean); png_r("02_passi", 9, 3); par_base(); plot(as.integer(names(ps)), ps, type = "b", pch = 19, col = COL$blu, ylim = c(0, max(ps)), xlab = "periodi in avanti", ylab = "errore medio", main = "Piu' lontano si guarda, piu' si sbaglia?"); dev.off()
  corpo <- c(frase_contesto(cfg), "<div class='verdetto'><h2>In breve</h2>", sprintf("<p><strong>Prevedendo fino a %s periodi avanti, il modello consegnato sbaglia in media di %s</strong> (unita' di %s; valore tipico recente %s).</p>", r$hv, fmt(t[r$chi, "MAE"]), h(y), fmt(median(tail(s$y, max(r$f, 8))))),
    if (e > 0.98 * r$banale) "<p><strong>Attenzione:</strong> nessun modello fa meglio che ripetere il passato. La serie, con questi dati, non si prevede oltre quel livello.</p>" else sprintf("<p>Ripetendo semplicemente il passato si sbaglierebbe di %s: il modello toglie il <strong>%s%%</strong> dell'errore.</p>", fmt(r$banale), round(100 * (1 - e / r$banale))),
    sprintf("<p><strong>Modello consegnato: %s.</strong></p>", h(nomi_serie[[r$chi]])), if (is.finite(r$cop)) sprintf("<p>L'intervallo dichiarato al %s%% ha contenuto il valore vero <strong>%s volte su 100</strong>.</p>", round(100 * r$liv), round(100 * r$cop)),
    sprintf("<p class='cap'>Misurato tornando indietro nel tempo in %s momenti diversi e prevedendo ogni volta con i soli dati di allora.</p></div>", r$origini), img64(graf("02_serie")),
    "<h2>La gara tra metodi</h2><p>Dal piu' semplice al piu' complesso. Con poche prove nel passato il metodo che sembra migliore spesso lo e' per caso: si usa la media di ETS e ARIMA, salvo che un altro sbagli almeno il 20% in meno. MASE sotto 1: meglio della risposta banale a un passo.</p>", tab_html(data.frame(metodo = unname(nomi_serie[rownames(t)]), t, check.names = FALSE), evidenzia = rownames(t) == r$chi), img64(graf("02_passi")))
  if (!is.null(fu)) corpo <- c(corpo, "<h2>Le previsioni</h2>", tab_html(setNames(fu[c("periodo", "previsto", "basso", "alto")], c("periodi avanti", "previsto", "non meno di", "non piu' di")))) else corpo <- c(corpo, "<p>Le previsioni richiedono i valori futuri delle variabili note in anticipo: si ottengono con <code>rm_prevedi.R</code>.</p>")
  if (!is.null(r$forza)) corpo <- c(corpo, "<h2>Di che cosa e' fatta la serie</h2>", tiles(c(fmt(r$forza[[1]]), fmt(r$forza[[2]])), c("forza della tendenza (0 assente, 1 domina)", "forza della stagione (0 assente, 1 domina)")))
  if (!is.null(r$coef)) corpo <- c(corpo, sprintf("<h2>L'effetto delle variabili</h2><p>%s, tenendo conto che errori vicini nel tempo si somigliano (regressione con errori ARIMA). Associazioni, non cause.</p>", if (is.null(r$lam)) paste("Variazione di", h(y)) else "Variazione percentuale"), tab_html(r$coef))
  corpo <- c(corpo, "<h2>Controlli e scelte</h2>", tab_html(reg[reg$fase == "8_serie", c("oggetto", "valore", "azione")])); dec <- reg[reg$tipo == "PROPOSTA", c("fase", "oggetto", "valore", "azione")]; if (nrow(dec)) corpo <- c(corpo, "<h2>Scelte da confermare</h2>", tab_html(dec))
  if (length(cfg$cosa_manca)) corpo <- c(corpo, "<h2>Cosa manca nei dati (lettura dell'analista)</h2><ul>", paste0("<li>", h(unlist(cfg$cosa_manca)), "</li>", collapse = ""), "</ul>")
  pagina(file.path(.RM$out, "report_2_finale.html"), paste("Previsione:", y), sprintf("%s - serie storica, %s periodi", basename(cfg$dati), n_it(r$n)), corpo)
}
