######################################################################
# rm_famiglie.R - y che non sono ne' una quantita' ne' un si'/no
#   ordinale   categorie in ordine (poco < abbastanza < troppo)     logistica ordinale (polr, odds proporzionali)
#   nominale   categorie senza ordine (quale partito?)               logistica multinomiale
#   durata     tempo fino a un evento, con casi non ancora finiti     regressione di Cox
# Stesso percorso delle altre y: preparazione, imputazione, collinearita', forma delle x, selezione, interazioni, gara con
# l'elastic net, verifica su casi mai visti (ogni fold rifa' tutte le scelte), p-value onesti, consegna.
# config: tipo_y = "ordinale" con livelli_y = ["basso","medio","alto"]; "nominale"; "durata" con colonna_evento = colonna 0/1
######################################################################
nomi_fam <- c(iniziale = "iniziale (tutte le x, com'erano)", finale = "percorso del corso", libero = "multinomiale (senza ordine imposto)", elastic = "elastic net (pesi ridotti)", noto1 = "", noto2 = "", noto3 = "")
nome_fam <- function(k, cfg) if (grepl("^noto", k)) { if (as.integer(sub("noto", "", k)) > NROW(formule_note(cfg))) "" else nome_metodo(k, cfg) } else nomi_fam[[k]]
tipo_famiglia <- function(yv, cfg) { t <- cfg$tipo_y %||% ""; if (t %in% c("ordinale", "nominale", "durata")) return(t); if (nzchar(t)) return("")
  if (length(unlist(cfg$livelli_y)) >= 3) "ordinale" else if (is.ordered(yv) && nlevels(yv) >= 3) "ordinale" else if (!is.numeric(yv) && length(unique(na.omit(yv))) >= 3 && length(unique(na.omit(yv))) <= 12) "nominale" else "" }

# y vera (fattore o Surv) da parte; alla preparazione comune va una y numerica di servizio, che decide solo quale
# tenere tra due x collineari
prepara_y_fam <- function(d, cfg, tipo) { y <- cfg$y
  if (tipo == "durata") { ev <- cfg$colonna_evento %||% ""; if (!ev %in% names(d)) stop("tipo_y = durata: indicare in colonna_evento la colonna 0/1 (1 = evento avvenuto)")
    e <- as.integer(d[[ev]]); if (any(!e %in% 0:1)) stop("colonna_evento deve valere 0 o 1"); k <- d[[y]] > 0 & !is.na(e); d <- d[k, ]; yv <- list(t = d[[y]], e = e[k]); d[[ev]] <- NULL; d[[y]] <- log(d[[y]]) } else {
    l <- as.character(unlist(cfg$livelli_y)); z <- as.character(d[[y]]); if (!length(l)) l <- if (is.factor(d[[y]])) levels(droplevels(d[[y]])) else if (is.numeric(d[[y]])) as.character(sort(unique(d[[y]]))) else sort(unique(z))
    k <- z %in% l; d <- d[k, ]; yv <- list(f = factor(z[k], levels = l, ordered = tipo == "ordinale")); d[[y]] <- as.integer(yv$f) }
  list(d = d, y = yv) }
sub_y <- function(yv, i) lapply(yv, function(z) z[i])
con_y <- function(d, yv, tipo) { if (tipo == "durata") { d$.t <- yv$t; d$.e <- yv$e } else d$.f <- yv$f; d }
lhs <- function(tipo) if (tipo == "durata") "survival::Surv(.t, .e)" else ".f"
stima_fam <- function(t, d, tipo) { f <- f_da_termini(lhs(tipo), t); if (tipo != "durata") d$.f <- droplevels(d$.f)
  tryCatch(suppressWarnings(switch(tipo, ordinale = do.call(MASS::polr, list(formula = f, data = d, Hess = TRUE)), nominale = do.call(nnet::multinom, list(formula = f, data = d, trace = FALSE, maxit = 500, MaxNWts = 20000)),
    durata = do.call(survival::coxph, list(formula = f, data = d, x = TRUE)))), error = function(e) NULL) }
npar <- function(m) if (is.null(m)) NA else attr(logLik(m), "df")

# forma delle x (log o curva a 3 gradi se l'AIC scende di 10), poi step AIC, poi interazioni (SBC giu' di 10), come nella logistica
procedura_fam <- function(d, x, tipo, cfg) {
  t <- setNames(x, x); m <- stima_fam(t, d, tipo); if (is.null(m)) return(NULL); forme <- character()
  for (v in x[filtra(d[x], function(z) is.numeric(z) && length(unique(z)) >= 10)]) {
    q <- unique(quantile(d[[v]], c(1, 2) / 3, names = FALSE)); r <- range(d[[v]]); q <- q[q > r[1] & q < r[2]]
    cand <- c(if (min(d[[v]]) > 0) sprintf("log(%s)", v), if (length(q)) sprintf("splines::ns(%s, knots = c(%s), Boundary.knots = c(%s))", v, paste(signif(q, 8), collapse = ", "), paste(format(r, digits = 10, trim = TRUE), collapse = ", ")))
    for (k in cand) { tt <- t; tt[v] <- k; mm <- stima_fam(tt, d, tipo); if (!is.null(mm) && AIC(mm) < AIC(m) - 10) { t <- tt; m <- mm; forme[v] <- k } } }
  # selezione all'indietro con l'AIC (a mano: funziona allo stesso modo per le tre famiglie)
  repeat { if (length(t) <= 1) break; a <- sapply(seq_along(t), function(i) { mm <- stima_fam(t[-i], d, tipo); if (is.null(mm)) Inf else AIC(mm) }); if (min(a) >= AIC(m)) break; t <- t[-which.min(a)]; m <- stima_fam(t, d, tipo) }
  inc <- character()
  if (length(t) >= 2 && length(t) <= 12 && nrow(d) >= 200) { cp <- combn(length(t), 2); pn <- log(if (tipo == "durata") sum(d$.e) else nrow(d)); sbc <- function(m) -2 * as.numeric(logLik(m)) + npar(m) * pn
    s <- apply(cp, 2, function(k) { mm <- stima_fam(c(t, paste(t[k], collapse = ":")), d, tipo); if (is.null(mm)) Inf else sbc(mm) - sbc(m) })
    for (j in order(s)) { if (s[j] >= -10 || length(inc) == 3) break; mm <- stima_fam(c(t, inc, paste(t[cp[, j]], collapse = ":")), d, tipo); if (!is.null(mm) && sbc(mm) < sbc(m) - 10) { inc <- c(inc, paste(t[cp[, j]], collapse = ":")); m <- mm } } }
  list(fit = m, forme = forme, incroci = inc, termini = c(t, inc))
}
elastic_fam <- function(d, x, tipo, cfg) {
  info <- info_x(d, x); set.seed(cfg$seed %||% 1234); n <- nrow(d); fo <- as.integer(factor(fold_di(rownames(d), if (n > 2000) 5 else 10))); best <- list(err = Inf)
  yy <- if (tipo == "durata") survival::Surv(d$.t, d$.e) else { f <- factor(as.character(d$.f), levels = levels(d$.f)); droplevels(f) }
  for (liv in livelli_x(d, info)) { X <- matrice_x(d, info, liv); X <- X[, apply(X, 2, sd) > 1e-8, drop = FALSE]; if (ncol(X) < 2) return(NULL); if (liv == "incroci" && ncol(X) * n > 5e6) next
    for (a in if (liv == "incroci") c(.5, 1) else c(0, .5, 1)) { g <- tryCatch(suppressWarnings(glmnet::cv.glmnet(X, yy, family = if (tipo == "durata") "cox" else "multinomial", alpha = a, foldid = fo)), error = function(e) NULL)
      if (!is.null(g) && min(g$cvm) < 0.995 * best$err) best <- list(err = min(g$cvm), fit = g$glmnet.fit, s = g$lambda.min, alpha = a, livello = liv, colonne = colnames(X)) } }
  if (!is.finite(best$err)) NULL else c(list(metodo = "elastic", info = info, livelli = if (tipo == "durata") NULL else levels(yy)), best)
}
# previsioni: matrice delle probabilita' (categorie) o sopravvivenza ai tempi "orizzonti" (durate)
lp_fam <- function(o, dn) if (identical(class(o)[1], "coxph")) as.numeric(predict(o, dn, type = "lp", reference = "zero")) else { X <- matrice_x(dn, o$info, o$livello)[, o$colonne, drop = FALSE]; as.numeric(predict(o$fit, X, s = o$s, type = "link")) }
base_cox <- function(lp, d) { o <- order(d$.t); t <- d$.t[o]; e <- d$.e[o]; r <- rev(cumsum(rev(exp(lp[o] - mean(lp))))); r <- ave(r, t, FUN = max); H <- cumsum(e / r); data.frame(t = t, H = H, m = mean(lp)) }
sopravvivenza <- function(b, lp, oriz) { H0 <- vapply(oriz, function(s) { k <- which(b$t <= s); if (length(k)) b$H[max(k)] else 0 }, 0); exp(-outer(exp(lp - b$m[1]), H0)) }
prob_fam <- function(o, dn, livelli) { if (o$metodo == "elastic") { X <- matrice_x(dn, o$info, o$livello)[, o$colonne, drop = FALSE]; p <- predict(o$fit, X, s = o$s, type = "response")[, , 1, drop = TRUE]; p <- matrix(p, nrow(dn), dimnames = list(NULL, o$livelli)) } else {
    dn <- allinea(dn, o$info); p <- predict(o$fit, dn, type = "probs"); if (is.null(dim(p))) p <- matrix(p, nrow(dn), byrow = nrow(dn) == 1 || length(p) != nrow(dn), dimnames = list(NULL, names(p))) ; if (is.null(colnames(p))) colnames(p) <- o$livelli }
  q <- matrix(0, nrow(dn), length(livelli), dimnames = list(NULL, livelli)); q[, intersect(colnames(p), livelli)] <- p[, intersect(colnames(p), livelli)]; q }
pred_fam <- function(o, dn, tipo, livelli = NULL, oriz = NULL) if (tipo == "durata") { if (o$metodo != "elastic") { dn <- allinea(dn, o$info); lp <- lp_fam(o$fit, dn) } else lp <- lp_fam(o, dn); list(lp = lp, S = sopravvivenza(o$base, lp, oriz)) } else prob_fam(o, dn, livelli)

# perdita caso per caso: RPS (ordinale: sbagliare di due gradini costa piu' che di uno), log-loss (nominale), Brier ai tre orizzonti (durata)
perdita_cat <- function(P, f, tipo) { i <- as.integer(f); if (tipo == "nominale") return(-log(pmax(P[cbind(seq_along(i), i)], 1e-6))); k <- ncol(P); A <- t(apply(P, 1, cumsum))[, -k, drop = FALSE]; O <- outer(i, seq_len(k - 1), "<=") * 1; rowSums((A - O)^2) / (k - 1) }
km_censura <- function(t, e) { s <- survival::survfit(survival::Surv(t, 1 - e) ~ 1); function(q) pmax(c(1, s$surv)[findInterval(q, s$time) + 1], 0.05) }
perdita_dur <- function(S, t, e, oriz, G) rowMeans(sapply(seq_along(oriz), function(j) { h <- oriz[j]; ifelse(t <= h & e == 1, S[, j]^2 / G(t - 1e-9), ifelse(t > h, (1 - S[, j])^2 / G(h), 0)) }))
cindex <- function(t, e, lp) unname(survival::concordance(survival::Surv(t, e) ~ lp, reverse = TRUE)$concordance)

costruisci_fam <- function(d, yv, cfg, tipo, completo = FALSE) {
  vq <- isTRUE(.RM$quiet); if (!completo) { .RM$quiet <- TRUE; on.exit(.RM$quiet <- vq) }; y <- cfg$y
  dd <- prepara_apprendi(d, cfg); sp <- attr(dd, "stato_prep"); aa <- separa_ausiliarie(dd, cfg); di <- imputa(aa$d, y, cfg$imputazione %||% "mice", per_gruppo = cfg$imputa_per_gruppo); co <- collinearita(di, y, cfg)
  st <- list(cfg = cfg, y = y, stato_prep = sp, d_imp = di, quote_def = co$quote_def, mappe = list(), lambda = NULL); x0 <- x_iniziali(di, y); d0 <- con_y(di, yv, tipo); d1 <- con_y(co$d, yv, tipo)
  pr <- procedura_fam(d1, co$x, tipo, cfg); m0 <- stima_fam(x0, d0, tipo); lv <- if (tipo == "durata") NULL else levels(yv$f)
  imp <- function(fit, d, x, met) if (is.null(fit)) NULL else { o <- list(metodo = met, fit = fit, info = info_x(d, x), livelli = lv); if (tipo == "durata") o$base <- base_cox(lp_fam(fit, d), d); o }
  mod <- list(iniziale = imp(m0, d0, x0, "corso"), finale = if (is.null(pr)) NULL else imp(pr$fit, d1, co$x, "corso"))
  if (usa_gara(cfg)) { if (tipo == "ordinale" && !is.null(pr)) mod$libero <- imp(stima_fam(pr$termini, transform(d1, .f = factor(as.character(.f), levels = lv)), "nominale"), d1, co$x, "corso")
    el <- tryCatch(elastic_fam(d0, x0, tipo, cfg), error = function(e) NULL); if (!is.null(el) && tipo == "durata") el$base <- base_cox(lp_fam(el, d0), d0); mod$elastic <- el }
  fn <- formule_note(cfg); for (i in seq_len(NROW(fn))) mod[[paste0("noto", i)]] <- tryCatch({ f <- as.formula(fn$formula[i]); xn <- all.vars(f[[length(f)]]); m <- setdiff(xn, names(d0)); if (length(m)) stop("colonne assenti: ", paste(m, collapse = ", ")); di0 <- allinea(d0, info_x(d0, xn)); imp(stima_fam(attr(terms(as.formula(call("~", f[[length(f)]]))), "term.labels"), di0, tipo), di0, xn, "noto") }, error = function(e) { message("formula nota ", i, ": ", conditionMessage(e)); NULL })
  list(st = st, mod = mod[!filtra(mod, is.null)], proc = pr, d0 = d0, d1 = d1, x0 = x0, x1 = co$x)
}

esegui_famiglia <- function(d, cfg, tipo) {
  F <- "8_famiglia"; reset_fase(F); z <- prepara_y_fam(d, cfg, tipo); d <- z$d; yv <- z$y; d$.tempo_fam <- d$.tempo; tt <- d$.tempo; d$.tempo <- d$.tempo_fam <- NULL; n <- nrow(d); rownames(d) <- rownames(d); lv <- if (tipo == "durata") NULL else levels(yv$f)
  desc <- c(ordinale = "categorie in ordine: logistica ordinale", nominale = "categorie senza ordine: logistica multinomiale", durata = "tempo fino a un evento: regressione di Cox")[[tipo]]
  quote <- if (tipo == "durata") sprintf("%d casi, %d eventi (%.0f%%), gli altri non ancora finiti (censurati)", n, sum(yv$e), 100 * mean(yv$e)) else paste(sprintf("%s %.0f%%", lv, 100 * prop.table(table(yv$f))), collapse = ", ")
  registra(F, "F.0", "tipo di y", quote, desc, "percorso dedicato (config tipo_y per cambiarlo)", if (nzchar(cfg$tipo_y %||% "")) "UTENTE" else "PROPOSTA")
  oriz <- if (tipo == "durata") { o <- unlist(cfg$orizzonti); if (length(o)) o else signif(unname(quantile(yv$t[yv$e == 1], c(.25, .5, .75))), 3) } else NULL; G <- if (tipo == "durata") km_censura(yv$t, yv$e) else NULL
  cat(format(Sys.time(), "%H:%M:%S"), " modello su tutti i dati\n"); tot <- costruisci_fam(d, yv, cfg, tipo, TRUE); if (!length(tot$mod)) stop("nessun modello stimabile per questa y")
  ep <- (if (tipo == "durata") sum(yv$e) else n - max(table(yv$f))) / max(1, npar(tot$mod$iniziale$fit)); if (is.finite(ep) && ep < 10) registra(F, "F.1", "casi informativi per parametro", round(ep, 1), "almeno 10-20 eventi per parametro candidato (Harrell)", "pochi: selezione e coefficienti instabili, contare sull'elastic net e sui p-value onesti", "PROPOSTA")
  # verifica: futuro se c'e' una data, altrimenti convalida della procedura per unita' e per strati di y
  K <- cfg$K_cv %||% 5; set.seed(cfg$seed %||% 1234)
  if (!is.null(tt)) { ta <- cfg$taglio_tempo %||% unname(quantile(tt, .8, type = 1)); fold <- ifelse(tt >= ta, 1L, 0L); usa <- 1L; dove <- sprintf("casi dal %s in poi", format(ta)) } else {
    fold <- if (!is.null(.RM$gruppi)) fold_di(rownames(d), K) else { s <- if (tipo == "durata") yv$e else as.integer(yv$f); f <- integer(n); for (cl in unique(s)) { i <- which(s == cl); f[i] <- sample(rep(seq_len(K), length.out = length(i))) }; f }; usa <- seq_len(K); dove <- "convalida della procedura" }
  L <- list(); C <- list(); PP <- list()
  for (k in usa) { cat(format(Sys.time(), "%H:%M:%S"), "  fold", k, "di", length(usa), "\n"); a <- fold != k; b <- which(fold == k); s <- tryCatch(costruisci_fam(d[a, ], sub_y(yv, a), cfg, tipo), error = function(e) { message(conditionMessage(e)); NULL }); if (is.null(s)) next
    vq <- .RM$quiet; .RM$quiet <- TRUE; dv <- applica_stato(d[b, ], s$st); .RM$quiet <- vq; yb <- sub_y(yv, b)
    if (tipo == "durata") { p0 <- list(S = matrix(summary(survival::survfit(survival::Surv(yv$t[a], yv$e[a]) ~ 1), times = oriz, extend = TRUE)$surv, length(b), length(oriz), byrow = TRUE), lp = rep(0, length(b))) } else p0 <- matrix(prop.table(table(yv$f[a])), length(b), length(lv), byrow = TRUE, dimnames = list(NULL, lv))
    P <- c(list(naive = p0), lapply(s$mod, function(o) tryCatch(pred_fam(o, dv, tipo, lv, oriz), error = function(e) { message(conditionMessage(e)); NULL }))); P <- P[!filtra(P, is.null)]
    l <- sapply(P, function(p) if (tipo == "durata") perdita_dur(p$S, yb$t, yb$e, oriz, G) else perdita_cat(p, yb$f, tipo)); rownames(l) <- rownames(d)[b]; L[[length(L) + 1]] <- l
    C[[length(C) + 1]] <- sapply(P, function(p) if (tipo == "durata") cindex(yb$t, yb$e, p$lp) else mean(lv[max.col(p, "first")] == yb$f)); PP[[length(PP) + 1]] <- list(P = P, i = b) }
  if (!length(L)) stop("la verifica non e' riuscita in nessun fold"); met <- Reduce(intersect, lapply(L, colnames)); L <- do.call(rbind, lapply(L, function(l) l[, met, drop = FALSE])); cc <- colMeans(do.call(rbind, lapply(C, function(x) x[met]))); m <- colMeans(L)
  np <- sapply(tot$mod, function(o) if (o$metodo == "elastic") NA else npar(o$fit)); e_n <- c(ordinale = "RPS", nominale = "log-loss", durata = "Brier")[[tipo]]; c_n <- if (tipo == "durata") "C_index" else "indovinati"
  previsivo <- identical(cfg$obiettivo %||% "previsivo", "previsivo")
  sb <- if (previsivo && all(c("iniziale", "finale") %in% met)) decidi_consegna(m[["iniziale"]], m[["finale"]], np[["iniziale"]], np[["finale"]], e_n) else list(chi = if ("finale" %in% names(tot$mod)) "finale" else "iniziale", motivo = "obiettivo non previsivo: modello leggibile")
  s <- scegli_da_perdite(L, sb$chi, intersect(c(paste0("noto", 1:3), "libero", "elastic"), met)); s <- sfida_noto(s, L, sb$chi, intersect(c(paste0("noto", 1:3), "libero", "elastic"), met), identity, cfg); if (!is.null(s$noto)) registra_sfida(F, s, cfg)
  chi <- if (previsivo || !is.null(s$noto)) s$chi else sb$chi; if (!chi %in% names(tot$mod)) chi <- sb$chi
  tab <- data.frame(errore = m, meno_errore_pct = 100 * (1 - m / m[["naive"]]), x = cc, parametri = np[met], row.names = met); names(tab)[c(1, 3)] <- c(e_n, c_n); salva_tab(round(tab, 4), "8_gara")
  registra(F, "F.5", "gara tra metodi", paste(sprintf("%s %.4g", met, m), collapse = "; "), sprintf("%s su %s (%d casi)", e_n, dove, nrow(L)), sprintf("si consegna: %s. %s", nome_fam(chi, cfg), if (chi == sb$chi) sb$motivo else if (grepl("^noto", chi)) "formula gia' nota, messa alla prova al punto 9.17" else sprintf("errore %.0f%% piu' basso del percorso del corso (%.1f errori standard)", 100 * s$diff[chi, "guadagno"], s$diff[chi, "z"])), "AUTO")
  if (m[[chi]] > 0.98 * m[["naive"]]) registra(F, "F.6", "segnale quasi nullo", sprintf("%s %.4f contro %.4f senza modello", e_n, m[[chi]], m[["naive"]]), "il modello deve battere la risposta fissa", "dirlo apertamente: questi dati non bastano a prevedere il singolo caso", "PROPOSTA")
  # coefficienti, controllo dell'ipotesi del modello, p-value onesti
  fin <- tot$mod$finale %||% tot$mod$iniziale; mf <- fin$fit; pr <- tot$proc
  if (!is.null(pr)) registra(F, "F.2", "modello del percorso", paste(deparse(formula(mf)[[3]], width.cutoff = 500), collapse = " "), "forma delle x (AIC -10), selezione AIC, interazioni (SBC -10)", sprintf("%d curve, %d interazioni, %d variabili tolte", length(pr$forme), length(pr$incroci), length(tot$x1) - length(setdiff(pr$termini, pr$incroci))), "AUTO")
  sc <- summary(mf); co <- switch(tipo, ordinale = { k <- names(coef(mf)); data.frame(termine = k, b = coef(mf), SE = sc$coefficients[k, 2]) }, durata = data.frame(termine = names(coef(mf)), b = coef(mf), SE = sqrt(diag(vcov(mf)))),
    nominale = { b <- sc$coefficients; e <- sc$standard.errors; if (is.null(dim(b))) { b <- t(b); e <- t(e) }; data.frame(categoria = rep(rownames(b) %||% lv[2], ncol(b)), termine = rep(colnames(b), each = nrow(b)), b = c(b), SE = c(e)) })
  co$rapporto <- exp(co$b); co$IC_2.5 <- exp(co$b - 1.96 * co$SE); co$IC_97.5 <- exp(co$b + 1.96 * co$SE); co$p <- 2 * pnorm(-abs(co$b / co$SE)); rownames(co) <- NULL; salva_tab(co, "8_rapporti")
  if (tipo == "durata") { zp <- tryCatch(survival::cox.zph(mf), error = function(e) NULL); if (!is.null(zp)) { pz <- zp$table; pg <- pz["GLOBAL", "p"]; k <- setdiff(rownames(pz)[pz[, "p"] < .01], "GLOBAL"); salva_tab(pz, "8_rischi_proporzionali")
    registra(F, "F.3", "rischi proporzionali", sprintf("test globale p = %s%s", pval(pg), if (length(k)) paste0("; non costanti: ", paste(k, collapse = ", ")) else ""), "Cox suppone che il rapporto tra i rischi non cambi nel tempo (cox.zph, residui di Schoenfeld)",
      if (length(k)) "l'effetto di queste x cambia nel tempo: il rapporto di rischio e' una media sul periodo; se e' la x della domanda, stratificare o dividere il periodo" else "regge", if (length(k)) "PROPOSTA" else "AUTO") } }
  if (tipo == "ordinale" && "libero" %in% met) { g <- 1 - m[["libero"]] / m[["finale"]]; registra(F, "F.3", "odds proporzionali", sprintf("senza imporre l'ordine l'errore cambia del %+.1f%%; AIC ordinale %.0f, multinomiale %.0f", -100 * g, AIC(mf), AIC(tot$mod$libero$fit)), "la logistica ordinale suppone che ogni x sposti allo stesso modo tutti i gradini; si controlla sui casi mai visti",
      if (g > 0.02) "l'ipotesi costa previsione: guardare gli effetti per categoria" else "regge: si tiene il modello piu' semplice", if (g > 0.02) "PROPOSTA" else "AUTO") }
  lr <- function(m, t, d, v) { k <- sapply(t, function(q) v %in% var_base(q)); if (!any(k)) return(NA); m0 <- stima_fam(t[!k], d, tipo); if (is.null(m0)) return(NA); pchisq(max(0, 2 * as.numeric(logLik(m) - logLik(m0))), max(1, npar(m) - npar(m0)), lower.tail = FALSE) }
  xf <- unique(unlist(lapply(termini(mf), var_base))); cu <- tot$x0[filtra(tot$d0[tot$x0], function(z) is.numeric(z) && length(unique(z)) >= 10)]; tc <- if (is.finite(ep) && ep >= 20) ifelse(tot$x0 %in% cu, sprintf("splines::ns(%s, 3)", tot$x0), tot$x0) else tot$x0; mc0 <- stima_fam(tc, tot$d0, tipo); if (is.null(mc0)) { tc <- tot$x0; mc0 <- tot$mod$iniziale$fit }
  po <- data.frame(variabile = xf, p_dopo_la_scelta = sapply(xf, function(v) lr(mf, termini(mf), tot$d1, v)), p_onesto = sapply(xf, function(v) if (v %in% tot$x0) lr(mc0, tc, tot$d0, v) else NA), row.names = NULL); po$lettura <- ifelse(is.na(po$p_onesto), "non verificabile", ifelse(po$p_onesto < .05, "confermata", ifelse(po$p_dopo_la_scelta < .05, "da non dare per certa", "debole"))); po <- po[order(po$p_onesto), ]; salva_tab(po, "8_p_onesti")
  registra(F, "F.7", "p-value onesti", sprintf("%d variabili nel modello: %d confermate", nrow(po), sum(po$lettura == "confermata")), "test del rapporto di verosimiglianza nel modello con tutte le x candidate e forme fissate prima, dove non e' stata fatta nessuna scelta", if (any(po$lettura == "da non dare per certa")) paste("da non dare per certe:", paste(po$variabile[po$lettura == "da non dare per certa"], collapse = ", ")) else "-", "AUTO")
  cfg$.etichette_usate <- .RM$etichette_usate; mc <- list(tipo = tipo, y = cfg$y, chi = chi, modello = tot$mod[[chi]], st = stato_minimo(tot$st), cfg = cfg, livelli = lv, orizzonti = oriz, corso = list(chi = sb$chi, modello = tot$mod[[sb$chi]])); saveRDS(mc, file.path(cfg$output, "modello_consegnato.rds"))
  let <- tryCatch(leggi_famiglia(mc, d, yv, tipo, G), error = function(e) { message("lettura: ", conditionMessage(e)); NULL }); if (!is.null(let)) salva_tab(let, "8_lettura_consegnato")
  r <- list(tipo = tipo, y = cfg$y, tab = tab, chi = chi, base = sb$chi, dove = dove, n = nrow(L), e_n = e_n, c_n = c_n, coef = co, po = po, lettura = let, livelli = lv, oriz = oriz, quote = quote, formula = paste(deparse(formula(mf), width.cutoff = 500), collapse = " "), L = L, PP = PP, yv = yv, diff = s$diff, binaria = FALSE)
  saveRDS(r, file.path(cfg$output, "stato_famiglia.rds")); r
}
leggi_famiglia <- function(mc, d, yv, tipo, G, max_n = 1500) {
  vq <- .RM$quiet; .RM$quiet <- TRUE; on.exit(.RM$quiet <- vq); set.seed(1); i <- if (nrow(d) > max_n) sample(nrow(d), max_n) else seq_len(nrow(d)); d <- d[i, ]; yv <- sub_y(yv, i); pr <- function(z) pred_fam(mc$modello, applica_stato(z, mc$st), tipo, mc$livelli, mc$orizzonti)
  ri <- ricalcola_di(mc$cfg, d); pe <- function(p) mean(if (tipo == "durata") perdita_dur(p$S, yv$t, yv$e, mc$orizzonti, G) else perdita_cat(p, yv$f, tipo)); e0 <- pe(pr(d)); x <- intersect(names(d), c(setdiff(mc$st$stato_prep$colonne, mc$y), names(mc$st$stato_prep$effetti_gruppo)))
  r <- lapply(x, function(v) { z <- d[[v]]; u <- unique(z[!is.na(z)]); if (length(u) < 2) return(NULL); e <- mean(sapply(1:3, function(k) { a <- d; a[[v]] <- sample(z); pe(pr(ri(a, v))) }))
    if (is.numeric(z) && length(u) > 2) { q <- signif(quantile(z, c(.25, .75), na.rm = TRUE, names = FALSE), 3); if (q[1] == q[2]) q <- signif(range(z, na.rm = TRUE), 3) } else q <- if (is.numeric(z)) sort(u)[1:2] else names(sort(table(z), decreasing = TRUE))[1:2]
    A <- B <- d; A[[v]] <- q[1]; B[[v]] <- q[2]; a <- pr(ri(A, v)); b <- pr(ri(B, v)); ef <- if (tipo == "durata") c(rischio_pp = 100 * mean(a$S[, 2] - b$S[, 2])) else 100 * (colMeans(b) - colMeans(a)); data.frame(variabile = v, peso_pct = 100 * (e / e0 - 1), da = as.character(q[1]), a = as.character(q[2]), t(ef), check.names = FALSE) })
  r <- do.call(rbind, r); r <- r[order(-r$peso_pct), ]; rownames(r) <- NULL; r
}
prevedi_famiglia <- function(mc, d, quale = "consegnato") {
  o <- if (quale == "corso") mc$corso$modello else mc$modello; if (!is.null(mc$cfg$colonna_evento) && nzchar(mc$cfg$colonna_evento)) d[[mc$cfg$colonna_evento]] <- NULL
  d[[mc$y]] <- 1; p <- pred_fam(o, applica_stato(d, mc$st), mc$tipo, mc$livelli, mc$orizzonti)
  if (mc$tipo == "durata") { S <- as.data.frame(p$S); names(S) <- paste0("sopravvivenza_a_", mc$orizzonti); cbind(rischio_log = p$lp, S) } else { colnames(p) <- paste0("prob_", colnames(p)); data.frame(categoria = mc$livelli[max.col(p, "first")], p, check.names = FALSE) } }
