######################################################################
# rm_gara.R - la gara tra metodi, gli intervalli di previsione, i p-value onesti e la consegna
#   Il percorso del corso (iniziale, finale) gareggia con metodi che non scelgono "dentro o fuori":
#     elastic    elastic net: tiene le x e ne riduce il peso (ridge, lasso e via di mezzo); curve e interazioni se aiutano
#     gam        una curva liscia per ogni quantitativa, spinta a zero se inutile
#     conteggi   solo se y conta eventi: regressione binomiale negativa (log), con offset per l'esposizione
#     misto      solo con unita' ripetute (config gruppo): effetto casuale di ogni unita', con pendenze diverse se servono
#   Stessi casi mai visti per tutti. Un concorrente vince solo se migliora di oltre il 2% E di oltre un errore
#   standard della differenza caso per caso (regola di un errore standard: Breiman et al. 1984; Hastie et al., ESL 7.10)
######################################################################
nomi_gara <- c(iniziale = "iniziale (tutte le x, com'erano)", finale = "percorso del corso", conteggi = "binomiale negativa (conteggi)",
               misto = "modello misto (effetto di ogni unita')", elastic = "elastic net (pesi ridotti)", gam = "GAM (curve lisce)",
               noto1 = "formula gia' nota (1)", noto2 = "formula gia' nota (2)", noto3 = "formula gia' nota (3)")
for (p in c("glmnet", "mgcv", "survival", "lme4")) suppressWarnings(suppressPackageStartupMessages(requireNamespace(p, quietly = TRUE)))   # registra i metodi predict()
usa_gara <- function(cfg) !isFALSE(cfg$concorrenti) && requireNamespace("glmnet", quietly = TRUE)

# y che conta eventi: intera, >= 0, asimmetrica e con valori piccoli (assenze, visite, incidenti)
y_conteggio <- function(yv, cfg) { t <- cfg$tipo_y %||% ""; if (nzchar(t)) return(identical(t, "conteggio")); yv <- yv[!is.na(yv)]
  all(yv == round(yv)) && min(yv) >= 0 && length(unique(yv)) > 2 && median(yv) <= 50 && skew(yv) > 0.5 && (min(yv) <= 1) }

# ---------------------------------------------------------------------
# preparazione comune: limiti e livelli imparati sulla costruzione (nessuna estrapolazione, nessun livello ignoto)
# ---------------------------------------------------------------------
info_x <- function(d, x) list(x = x, num = lapply(d[x[filtra(d[x], is.numeric)]], function(z) { q <- quantile(z, (1:3) / 4, names = FALSE)
    k <- unique(quantile(z, c(.2, .4, .6, .8), names = FALSE)); k <- k[k > min(z) & k < max(z)]
    list(min = min(z), max = max(z), m = mean(z), s = sd(z), med = q[2], distinti = length(unique(z)), nodi = k, log = min(z) > 0 && is.finite(skew(z)) && skew(z) > 1) }),
  fat = lapply(d[x[!filtra(d[x], is.numeric)]], function(z) { z <- droplevels(factor(z)); list(livelli = levels(z), moda = names(which.max(table(z)))) }))
allinea <- function(dn, info) {
  for (v in names(info$num)) { i <- info$num[[v]]; z <- as.numeric(dn[[v]]); z[is.na(z)] <- i$med; dn[[v]] <- if (v == "trend") z else pmin(pmax(z, i$min), i$max) }
  for (v in names(info$fat)) { i <- info$fat[[v]]; z <- as.character(dn[[v]]); z[is.na(z) | !z %in% i$livelli] <- i$moda; dn[[v]] <- factor(z, levels = i$livelli) }
  dn
}
# matrice per l'elastic net: "base" = quantitative standardizzate + una colonna per livello; "curve" = piu' spline
# naturali e log delle molto asimmetriche; "incroci" = piu' i prodotti a coppie tra le colonne base
matrice_x <- function(dn, info, livello = "base") {
  dn <- allinea(dn, info); B <- list(); di <- character()
  for (v in names(info$num)) { i <- info$num[[v]]; if (!is.finite(i$s) || i$s == 0) next; B[[v]] <- matrix((dn[[v]] - i$m) / i$s, ncol = 1, dimnames = list(NULL, v)); di <- c(di, v) }
  for (v in names(info$fat)) { l <- info$fat[[v]]$livelli; if (length(l) == 2) l <- l[2]
    B[[v]] <- vapply(l, function(a) as.numeric(dn[[v]] == a), numeric(nrow(dn))); dim(B[[v]]) <- c(nrow(dn), length(l)); colnames(B[[v]]) <- paste0(v, "=", l); di <- c(di, rep(v, length(l))) }
  X <- do.call(cbind, B); if (livello == "base") return(X)
  C <- list()
  for (v in names(info$num)) { i <- info$num[[v]]; if (i$distinti < 10 || !length(i$nodi)) next
    s <- splines::ns(dn[[v]], knots = i$nodi, Boundary.knots = c(i$min, i$max)); colnames(s) <- paste0(v, "~", seq_len(ncol(s))); C[[v]] <- unclass(s)
    if (i$log) { l <- matrix(log(dn[[v]]), ncol = 1); colnames(l) <- paste0("log ", v); C[[paste0(v, "l")]] <- l } }
  Xc <- cbind(X, do.call(cbind, lapply(C, function(m) { attributes(m) <- attributes(m)[c("dim", "dimnames")]; m }))); if (livello == "curve") return(Xc)
  cp <- combn(ncol(X), 2); cp <- cp[, di[cp[1, ]] != di[cp[2, ]], drop = FALSE]
  I <- X[, cp[1, ], drop = FALSE] * X[, cp[2, ], drop = FALSE]; colnames(I) <- paste(colnames(X)[cp[1, ]], colnames(X)[cp[2, ]], sep = " x ")
  cbind(Xc, I)
}
livelli_x <- function(d, info) { k <- ncol(matrice_x(d[1:2, , drop = FALSE], info)); c("base", "curve", if (k >= 2 && k <= 35 && nrow(d) >= 60) "incroci") }

# ---------------------------------------------------------------------
# i concorrenti. tipo: quantitativa | conteggio | binaria. Ogni scelta (scala di y, curve, incroci, penalita') e' fatta
# con una convalida INTERNA alla costruzione: i casi della gara non la vedono
# ---------------------------------------------------------------------
errore_guida <- function(yo, yh, cfg) if (identical(cfg$metrica, "media")) sqrt(mean((yo - yh)^2)) else mean(abs(yo - yh))
stima_elastic <- function(d, y, x, tipo, cfg, lam_proc = 1) {
  info <- info_x(d, x); yy <- d[[y]]; n <- nrow(d); set.seed(cfg$seed %||% 1234); fo <- fold_di(rownames(d), if (n > 2000) 5 else 10)
  fo <- as.integer(factor(fo)); w <- if (".w" %in% names(d)) d$.w else rep(1, n); es <- cfg$esposizione %||% ""; off <- if (tipo == "conteggio" && nzchar(es)) log(d[[es]]) else NULL
  scale <- if (tipo == "binaria") "binomial" else unique(c("1", as.character(lam_proc), if (min(yy) > 0) "0", if (tipo == "conteggio") "poisson"))
  best <- list(err = Inf)
  for (liv in livelli_x(d, info)) { X <- matrice_x(d, info, liv); X <- X[, apply(X, 2, sd) > 1e-8, drop = FALSE]; if (ncol(X) < 2) X <- cbind(X, `.zero` = rnorm(n) * 1e-6)
    sc_l <- if (liv == "incroci" && is.finite(best$err)) best$scala else scale
    for (sc in sc_l) for (a in if (liv == "incroci") c(.5, 1) else c(0, .5, 1)) {
      fam <- if (sc %in% c("binomial", "poisson")) sc else "gaussian"; ys <- if (fam == "gaussian") ytrasf(yy, as.numeric(sc)) else yy
      g <- tryCatch(suppressWarnings(glmnet::cv.glmnet(X, ys, weights = w, offset = if (fam == "poisson") off else NULL, family = fam, alpha = a, foldid = fo, keep = fam == "gaussian")), error = function(e) NULL)
      if (is.null(g)) next
      if (fam == "gaussian") { P <- g$fit.preval[, seq_along(g$lambda), drop = FALSE]
        e <- apply(P, 2, function(p) { if (anyNA(p)) return(Inf); errore_guida(yy, yinv(p, as.numeric(sc), ys - p), cfg) })
      } else if (fam == "binomial") e <- g$cvm else {
        e <- sapply(seq_along(g$lambda), function(j) NA_real_); P <- matrix(NA_real_, n, length(g$lambda))      # errore sulla scala di y, come per gli altri
        for (k in unique(fo)) { f <- tryCatch(glmnet::glmnet(X[fo != k, ], yy[fo != k], weights = w[fo != k], offset = off[fo != k], family = "poisson", alpha = a, lambda = g$lambda), error = function(e) NULL)
          if (!is.null(f)) P[fo == k, ] <- predict(f, X[fo == k, , drop = FALSE], s = g$lambda, type = "response", newoffset = if (is.null(off)) NULL else off[fo == k]) }
        e <- apply(P, 2, function(p) if (anyNA(p)) Inf else errore_guida(yy, p, cfg)) }
      j <- which.min(e); if (length(j) && e[j] < 0.995 * best$err) best <- list(err = e[j], fit = g$glmnet.fit, s = g$lambda[j], alpha = a, livello = liv, scala = sc, colonne = colnames(X),
        res = if (fam == "gaussian") ys - as.numeric(P[, j]) else NULL)
    } }
  if (!is.finite(best$err)) return(NULL)
  b <- as.numeric(coef(best$fit, s = best$s))[-1]
  c(list(metodo = "elastic", tipo = tipo, info = info, off = if (is.null(off)) NULL else es, attive = sum(b != 0)), best)
}
stima_gam <- function(d, y, x, tipo, cfg, scala = 1, extra = character()) {
  info <- info_x(d, x); n <- nrow(d); dd <- allinea(d, info); num <- names(info$num)[filtra(info$num, function(i) i$distinti >= 10)]; alt <- setdiff(x, num)
  alt <- alt[vapply(alt, function(v) length(unique(dd[[v]])) > 1, logical(1))]
  k <- max(4, min(10, floor(n / (5 * max(1, length(num))))))
  t <- c(sapply(num, function(v) sprintf("s(%s, k=%d)", v, min(k, info$num[[v]]$distinti - 1))),
         sapply(alt, function(v) if (is.factor(dd[[v]]) && nlevels(dd[[v]]) > 15) sprintf("s(%s, bs='re')", v) else v),
         extra[vapply(extra, function(e) all(var_base(e) %in% x), logical(1))])
  es <- cfg$esposizione %||% ""; if (tipo == "conteggio" && nzchar(es)) t <- c(setdiff(t, grep(paste0("\\b", es, "\\b"), t, value = TRUE)), sprintf("offset(log(%s))", es))
  dd$.yg <- if (tipo == "quantitativa") ytrasf(d[[y]], scala) else d[[y]]
  fam <- switch(tipo, quantitativa = gaussian(), binaria = binomial(), conteggio = mgcv::nb()); a <- list(formula = as.formula(paste(".yg ~", paste(t, collapse = " + "))), data = dd, family = fam, select = TRUE)
  if (".w" %in% names(d)) a$weights <- d$.w
  prova <- function(a) tryCatch(suppressWarnings(if (n > 3000) do.call(mgcv::bam, c(a, discrete = TRUE)) else do.call(mgcv::gam, c(a, method = "REML"))), error = function(e) NULL)
  g <- prova(a); if (is.null(g) && length(extra)) return(stima_gam(d, y, x, tipo, cfg, scala)); if (is.null(g)) return(NULL)
  list(metodo = "gam", tipo = tipo, info = info, fit = g, scala = scala, res = if (tipo == "quantitativa") residuals(g, type = "response") else NULL, attive = length(t))
}
# conteggi: i termini della procedura (forme gia' scelte) con la distribuzione giusta; step AIC; si tiene l'AIC minimo
stima_conteggi <- function(d2, y, termini_l, cfg) {
  es <- cfg$esposizione %||% ""; best <- NULL
  for (t in termini_l) { if (nzchar(es)) t <- c(t[!filtra(t, function(z) es %in% var_base(z))], sprintf("offset(log(%s))", es)); if (!length(t)) next
    m <- tryCatch(suppressWarnings(do.call(MASS::glm.nb, list(formula = f_da_termini(y, t), data = d2))), error = function(e) NULL)
    if (is.null(m)) m <- tryCatch(suppressWarnings(do.call("glm", list(formula = f_da_termini(y, t), data = d2, family = poisson))), error = function(e) NULL)
    if (is.null(m)) next
    m <- tryCatch(suppressWarnings(MASS::stepAIC(m, trace = 0, direction = "backward")), error = function(e) m)
    if (is.null(best) || AIC(m) < AIC(best)) best <- m }
  if (is.null(best)) return(NULL)
  list(metodo = "conteggi", tipo = "conteggio", fit = best, media = mean(d2[[y]]), attive = length(coef(best)))
}
# MODELLO MISTO: le righe della stessa unita' si somigliano. Intercetta casuale per unita' (ristretta verso la media: poche righe =
# poco credito) e pendenza casuale se l'AIC scende di 10. Parte fissa: tra i termini del percorso del corso e tutte le x, l'AIC minimo.
# Unita' gia' vista = si usa il suo effetto; unita' nuova = effetto zero, resta la parte fissa (Raudenbush e Bryk 2002; Gelman e Hill 2007)
stima_misto <- function(d, y, tipo, termini_l, lam, cfg) {
  # scala di y: con l'effetto di unita' la scala giusta puo' non essere quella del lineare. Convalida interna sulla scala di y, righe
  # tenute fuori dentro le unita'; si cambia solo se l'errore scende di oltre il 2%
  if (tipo != "binaria" && is.null(cfg$decisioni$lambda)) { yy <- d[[y]]; l <- unique(c(lam, 1, if (min(yy) >= 0) 0.5, if (min(yy) > 0) 0 else if (min(yy) == 0 && skew(yy) > 1) 0.25))
    if (length(l) > 1) { un <- .RM$unita_note; .RM$unita_note <- TRUE; set.seed(1); fo <- fold_di(rownames(d), 3); .RM$unita_note <- un
      e <- vapply(l, function(a) { p <- rep(NA_real_, length(yy)); for (k in 1:3) { m <- stima_misto_uno(d[fo != k, ], y, tipo, termini_l, a, cfg); if (is.null(m)) return(Inf); p[fo == k] <- prevedi_misto(m, d[fo == k, ]) }; errore_guida(yy, p, cfg) }, 0)
      if (any(is.finite(e)) && min(e) < 0.98 * e[1]) lam <- l[which.min(e)] } }
  stima_misto_uno(d, y, tipo, termini_l, lam, cfg)
}
stima_misto_uno <- function(d, y, tipo, termini_l, lam, cfg) {
  g <- gruppi_di(rownames(d)); if (is.null(g) || !requireNamespace("lme4", quietly = TRUE)) return(NULL); u <- length(unique(g)); if (u < 5 || length(g) / u < 1.5) return(NULL)
  bin <- tipo == "binaria"; d$.g <- factor(g); d$.ym <- if (bin) d[[y]] else ytrasf(d[[y]], lam); if (!".w" %in% names(d)) d$.w <- 1
  ctr <- if (bin) lme4::glmerControl(calc.derivs = FALSE, check.conv.singular = "ignore") else lme4::lmerControl(calc.derivs = FALSE, check.conv.singular = "ignore")
  f <- function(fis, cas, reml = FALSE) { fo <- as.formula(paste(".ym ~", paste(c(if (length(fis)) fis else "1", cas), collapse = " + ")))
    tryCatch(suppressWarnings(suppressMessages(if (bin) do.call(lme4::glmer, list(formula = fo, data = d, family = binomial, control = ctr, nAGQ = if (nrow(d) > 3000) 0 else 1)) else do.call(lme4::lmer, list(formula = fo, data = d, REML = reml, control = ctr, weights = as.name(".w"))))), error = function(e) NULL) }
  termini_l <- unique(lapply(termini_l, function(t) t[vapply(t, function(z) all(var_base(z) %in% names(d)), logical(1))])); M <- lapply(termini_l, f, cas = "(1 | .g)"); a <- vapply(M, function(m) if (is.null(m)) Inf else AIC(m), 0); if (!any(is.finite(a))) return(NULL)
  fis <- termini_l[[which.min(a)]]; m <- M[[which.min(a)]]; best <- min(a); cas <- "(1 | .g)"; sc <- list(); pend <- character()
  # pendenze: solo x quantitative o 0/1 che variano DENTRO le unita'. Standardizzate, altrimenti la stima non converge
  vb <- unique(unlist(lapply(fis, var_base))); vb <- vb[filtra(d[vb], is.numeric)]; dentro <- vapply(vb, function(v) mean(tapply(d[[v]], d$.g, function(z) length(unique(z)) > 1)), 0); vb <- vb[dentro > 0.5]
  if (length(vb) && length(g) / u >= 3) { w <- vapply(vb, function(v) abs(cor(d[[v]], d$.ym)), 0); w[!is.finite(w)] <- 0
    for (v in head(vb[order(-w)], 3)) { s <- c(mean(d[[v]]), sd(d[[v]])); if (!isTRUE(s[2] > 0)) next; nv <- paste0(".s_", v); d[[nv]] <- (d[[v]] - s[1]) / s[2]
      k <- sprintf("(1 + %s | .g)", paste(paste0(".s_", c(pend, v)), collapse = " + ")); mm <- f(fis, k)
      if (!is.null(mm) && AIC(mm) < best - 10) { best <- AIC(mm); m <- mm; cas <- k; pend <- c(pend, v); sc[[v]] <- s } } }
  if (!bin) m <- f(fis, cas, TRUE) %||% m                       # REML per la stima finale: varianze meno distorte
  fi <- as.numeric(predict(m, re.form = NA)); co <- as.numeric(predict(m)); vc <- as.data.frame(lme4::VarCorr(m)); v0 <- vc$vcov[vc$grp == ".g" & vc$var1 == "(Intercept)" & is.na(vc$var2)][1]; ve <- if (bin) pi^2 / 3 else sigma(m)^2
  list(metodo = "misto", tipo = tipo, fit = m, info = info_x(d, unique(unlist(lapply(fis, var_base)))), scala = lam, sc = sc, res_note = if (bin) NULL else d$.ym - co, res_nuove = if (bin) NULL else d$.ym - fi,
       unita = levels(d$.g), icc = v0 / (v0 + ve), pendenze = pend, fissi = fis, attive = length(fis))
}
prevedi_misto <- function(o, dn) {
  g <- as.character(gruppi_di(rownames(dn)) %||% rep(".nuova", nrow(dn))); if (length(o$info$x)) dn <- allinea(dn, o$info); nota <- g %in% o$unita; dn$.g <- ifelse(nota, g, ".nuova"); for (v in names(o$sc)) dn[[paste0(".s_", v)]] <- (dn[[v]] - o$sc[[v]][1]) / o$sc[[v]][2]
  p <- as.numeric(predict(o$fit, dn, allow.new.levels = TRUE, type = "response")); if (o$tipo == "binaria") return(p); out <- p
  for (k in c(TRUE, FALSE)) if (any(nota == k)) out[nota == k] <- yinv(p[nota == k], o$scala, if (k) o$res_note else o$res_nuove); out
}
# previsione sulla scala di y (o probabilita'); mai NA
prevedi_conc <- function(o, dn) {
  if (o$metodo == "conteggi") { p <- as.numeric(prevedi_sicuro(o$fit, dn)); p[!is.finite(p)] <- o$media; return(p) }
  if (o$metodo == "misto") return(prevedi_misto(o, dn)); if (o$metodo == "noto") return(prevedi_noto(o, dn))
  dn <- allinea(dn, o$info)
  if (o$metodo == "gam") { p <- as.numeric(predict(o$fit, dn, type = "response")); return(if (o$tipo == "quantitativa") yinv(p, o$scala, o$res) else p) }
  X <- matrice_x(dn, o$info, o$livello); if (".zero" %in% o$colonne) X <- cbind(X, `.zero` = 0)
  X <- X[, o$colonne, drop = FALSE]; off <- if (is.null(o$off)) NULL else log(dn[[o$off]])
  if (o$scala %in% c("binomial", "poisson")) return(as.numeric(predict(o$fit, X, s = o$s, type = "response", newoffset = if (o$scala == "poisson") off else NULL)))
  yinv(as.numeric(predict(o$fit, X, s = o$s)), as.numeric(o$scala), o$res)
}
# FORMULE GIA' NOTE (config contesto$formule_note): cio' che la letteratura, un'analisi precedente o chi conosce il tema sanno gia'.
# Testo, oppure {"formula": ..., "fonte": ...}; nomi delle colonne dei dati; a sinistra anche log(y), log2(y + 0.08), sqrt(y);
# con unita' ripetute (eta | unita). Non vale per autorita': gareggia sugli stessi casi mai visti (lezione 167)
formule_note <- function(cfg) { f <- cfg$contesto$formule_note; if (!length(f)) return(NULL)
  z <- if (is.data.frame(f)) data.frame(formula = f$formula, fonte = f$fonte %||% "", stringsAsFactors = FALSE) else if (is.character(f)) data.frame(formula = f, fonte = "", stringsAsFactors = FALSE) else
    do.call(rbind, lapply(f, function(k) if (is.list(k)) data.frame(formula = k$formula, fonte = k$fonte %||% "", stringsAsFactors = FALSE) else data.frame(formula = as.character(k), fonte = "", stringsAsFactors = FALSE)))
  z$fonte[is.na(z$fonte)] <- ""; head(z[nzchar(z$formula), ], 3) }
nome_metodo <- function(k, cfg) { if (!grepl("^noto", k)) return(nomi_gara[[k]]); n <- formule_note(cfg)[as.integer(sub("noto", "", k)), ]; if (nzchar(n$fonte)) sprintf("formula gia' nota (%s)", n$fonte) else nomi_gara[[k]] }
stima_noto <- function(d, y, testo, tipo, cfg) {
  f <- as.formula(gsub("\\|\\s*unita\\s*\\)", "| .g)", testo)); sx <- if (length(f) == 3) f[[2]] else as.name(y); dx <- f[[length(f)]]; cas <- any(grepl("|", deparse(dx, width.cutoff = 500), fixed = TRUE)); v <- setdiff(all.vars(dx), ".g")
  manca <- setdiff(v, names(d)); if (length(manca)) stop("colonne assenti: ", paste(manca, collapse = ", ")); info <- info_x(d, v); d <- allinea(d, info); if (cas) { g <- gruppi_di(rownames(d)); if (is.null(g)) stop("effetti per unita' senza config gruppo"); d$.g <- factor(g) }
  bin <- tipo == "binaria"; conta <- tipo == "conteggio" && is.name(sx); fl <- function(l) as.formula(call("~", l, dx)); s <- function(e) suppressWarnings(suppressMessages(e))
  if (bin || conta) { f2 <- fl(as.name(y)); m <- s(if (bin) { if (cas) do.call(lme4::glmer, list(f2, data = d, family = binomial, control = lme4::glmerControl(calc.derivs = FALSE, check.conv.singular = "ignore"))) else do.call("glm", list(f2, data = d, family = binomial)) } else if (cas) do.call(lme4::glmer.nb, list(f2, data = d)) else do.call(MASS::glm.nb, list(f2, data = d)))
    return(list(metodo = "noto", tipo = tipo, fit = m, info = info, cas = cas, testo = testo, inv = NULL, attive = length(v))) }
  yy <- d[[y]]; names(yy) <- NULL; gy <- function(z) { e <- list(z); names(e) <- all.vars(sx)[1]; as.numeric(eval(sx, e, baseenv())) }; d$.ym <- gy(yy); if (any(!is.finite(d$.ym))) stop("la trasformazione di y non e' definita per tutti i valori")
  m <- s(if (cas) do.call(lme4::lmer, list(fl(as.name(".ym")), data = d, control = lme4::lmerControl(calc.derivs = FALSE, check.conv.singular = "ignore"))) else lmx(fl(as.name(".ym")), d))
  # ritorno alla scala di y per qualunque trasformazione monotona: si inverte su una griglia. Media (smearing) o valore tipico: il meglio sulla costruzione
  r <- range(yy); amp <- diff(r); gr <- seq(if (r[1] >= 0) 0 else r[1] - amp, r[2] + 2 * amp, length.out = 20000); z <- suppressWarnings(gy(gr)); ok <- is.finite(z); gr <- gr[ok]; z <- z[ok]; if (length(z) < 2 || !(all(diff(z) > 0) || all(diff(z) < 0))) stop("la trasformazione di y deve essere monotona")
  p <- as.numeric(predict(m)); set.seed(1); re <- d$.ym - p; re <- if (length(re) > 200) sample(re, 200) else re; o <- list(metodo = "noto", tipo = tipo, fit = m, info = info, cas = cas, testo = testo, griglia = list(gr = gr, z = z), res = re, inv = "tipico", attive = length(v))
  if (!is.name(sx)) { a <- errore_guida(yy, inverti_noto(o, p), cfg); o$inv <- "media"; if (errore_guida(yy, inverti_noto(o, p), cfg) > a) o$inv <- "tipico" } else o$griglia <- NULL
  o
}
inverti_noto <- function(o, eta) { if (is.null(o$griglia)) return(eta); f <- approxfun(o$griglia$z, o$griglia$gr, rule = 2, ties = mean); if (o$inv == "tipico") f(eta) else rowMeans(matrix(f(outer(eta, o$res, "+")), length(eta))) }
prevedi_noto <- function(o, dn) { dn <- allinea(dn, o$info); if (o$cas) dn$.g <- as.character(gruppi_di(rownames(dn)) %||% rep(".nuova", nrow(dn)))
  p <- as.numeric(if (o$cas) predict(o$fit, dn, allow.new.levels = TRUE, type = "response") else predict(o$fit, dn, type = "response")); if (is.null(o$inv)) p else inverti_noto(o, p) }
stima_concorrenti <- function(st, cfg, tipo, quali = c("noto", "conteggi", "misto", "elastic", "gam"), dati = NULL, y = st$y, lo = NULL) {
  d <- dati %||% st$d_imp; x <- setdiff(x_iniziali(d, y), c(st$y, ".yb", ".yt", grep("_og$", names(d), value = TRUE))); x <- intersect(x, names(st$d_imp)); out <- list()
  proc <- if (tipo == "binaria") lo$g else st$fit4
  fn <- formule_note(cfg); for (i in seq_len(NROW(fn))) if (any(c("noto", paste0("noto", i)) %in% quali)) out[[paste0("noto", i)]] <- tryCatch(stima_noto(d, y, fn$formula[i], tipo, cfg), error = function(e) { message("formula nota ", i, ": ", conditionMessage(e)); .RM$errori_note <- unique(c(.RM$errori_note, sprintf("%s: %s", fn$formula[i], conditionMessage(e)))); NULL })
  if ("conteggi" %in% quali && tipo == "conteggio") out$conteggi <- stima_conteggi(dati %||% st$d2, y, list(termini(st$fit2), termini(st$fit3), st$x1), cfg)
  if ("misto" %in% quali && !is.null(.RM$gruppi)) { dm <- dati %||% (if (tipo == "binaria") lo$d else st$d2); tl <- if (tipo == "binaria") list(termini(lo$g_full), termini(lo$g)) else list(termini(st$fit2), termini(st$fit3), termini(st$fit4), st$x1)
    out$misto <- tryCatch(stima_misto(dm, y, if (tipo == "conteggio") "quantitativa" else tipo, tl, st$lambda %||% 1, cfg), error = function(e) { message("modello misto: ", conditionMessage(e)); NULL }) }
  if ("elastic" %in% quali) out$elastic <- tryCatch(stima_elastic(d, y, x, tipo, cfg, st$lambda %||% 1), error = function(e) { message("elastic net: ", conditionMessage(e)); NULL })
  if ("gam" %in% quali) { sc <- suppressWarnings(as.numeric(out$elastic$scala %||% st$scala_gam %||% st$lambda %||% 1)); if (!is.finite(sc)) sc <- 1
    ex <- if (is.null(proc)) character() else grep(":", termini(proc), value = TRUE)
    out$gam <- tryCatch(stima_gam(d, y, x, tipo, cfg, sc, ex), error = function(e) { message("GAM: ", conditionMessage(e)); NULL }) }
  out[!filtra(out, is.null)]
}

# ---------------------------------------------------------------------
# la gara: previsioni di tutti sugli stessi casi mai visti
# pezzi = lista di list(st, lo, nuovi): una sola verifica, oppure i fold della convalida della procedura
# ---------------------------------------------------------------------
pezzi_gara <- function(st, div, cvr, dove = NULL, lo = NULL) {
  if (length(div$val)) { dv <- div$val[[dove %||% names(div$val)[1]]]; return(list(list(st = st, lo = lo, nuovi = dv))) }
  p <- cvr$st_k[!filtra(cvr$st_k, is.null)]; lapply(p, function(k) list(st = k$st, lo = k$lo, nuovi = div$build[k$idx, ]))
}
prev_lm <- function(m, dv, lam) { p <- prevedi_sicuro(m, dv)
  if (anyNA(p)) { k <- is.na(p); dz <- dv[k, , drop = FALSE]; dc <- eval(m$call$data)          # livello tolto in costruzione: si usa quello piu' frequente
    for (v in names(m$xlevels)) { z <- as.character(dz[[v]]); z[is.na(z) | !z %in% m$xlevels[[v]]] <- names(which.max(table(dc[[v]]))); dz[[v]] <- factor(z, levels = levels(factor(dc[[v]]))) }
    p[k] <- prevedi_sicuro(m, dz) }
  if (lam == 1) as.numeric(p) else as.numeric(yinv(p, lam, residuals(m))) }
corri_gara <- function(pezzi, cfg, tipo) {
  righe <- lapply(seq_along(pezzi), function(i) { z <- pezzi[[i]]; st <- z$st; cat(format(Sys.time(), "%H:%M:%S"), "  gara tra metodi:", i, "di", length(pezzi), "\n")
    vq <- .RM$quiet; .RM$quiet <- TRUE; on.exit(.RM$quiet <- vq)
    if (tipo == "binaria") { dv <- applica_logit(z$nuovi, st, z$lo); st$d_imp$.yb <- evento_binario(st$d_imp, st$y, z$lo$soglia, z$lo$evento %||% ""); yn <- ".yb"
      xi <- setdiff(x_iniziali(st$d_imp, st$y), ".yb"); g0 <- tryCatch(suppressWarnings(glmx(f_da_termini(".yb", xi), st$d_imp)), error = function(e) NULL)
      p <- data.frame(y = dv$.yb, iniziale = if (is.null(g0)) NA else prev_glm(g0, dv), finale = prev_glm(z$lo$g, dv))
      yb_med <- mean(st$d_imp$.yb)
    } else { dv <- applica_stato(z$nuovi, st); yn <- st$y
      p <- data.frame(y = dv[[yn]], iniziale = prev_lm(lmx(formula(st$fit0), st$d_imp), dv, 1), finale = prev_lm(st$fit4, dv, st$lambda)); yb_med <- NA }
    co <- stima_concorrenti(st, cfg, tipo, y = yn, lo = z$lo)
    for (n in names(co)) p[[n]] <- tryCatch(prevedi_conc(co[[n]], dv), error = function(e) { message(n, ": ", conditionMessage(e)); NA })
    p$pezzo <- i; p$.naive <- if (tipo == "binaria") yb_med else median(st$d[[st$y]]); p$.media <- if (tipo == "binaria") yb_med else mean(st$d[[st$y]]); rownames(p) <- rownames(z$nuovi); p })
  nomi <- Reduce(union, lapply(righe, names)); out <- do.call(rbind, lapply(righe, function(r) { for (n in setdiff(nomi, names(r))) r[[n]] <- NA; r[nomi] }))
  met <- intersect(names(nomi_gara), nomi); tieni <- met[colMeans(is.na(out[met])) < 0.02]      # un metodo che fallisce in un fold esce dalla gara
  out <- out[c("y", tieni, "pezzo", ".naive", ".media")]; out[complete.cases(out), ]
}
prev_glm <- function(g, dv) { p <- as.numeric(prevedi_sicuro(g, dv)); if (anyNA(p)) { k <- is.na(p); dz <- dv[k, , drop = FALSE]; dc <- eval(g$call$data)
    for (v in names(g$xlevels)) { z <- as.character(dz[[v]]); z[is.na(z) | !z %in% g$xlevels[[v]]] <- names(which.max(table(dc[[v]]))); dz[[v]] <- factor(z, levels = levels(factor(dc[[v]]))) }
    p[k] <- as.numeric(prevedi_sicuro(g, dz)) }; p }
# perdita caso per caso: assoluta, quadratica o di Brier
perdite <- function(P, cfg, tipo) { m <- intersect(names(nomi_gara), names(P)); q <- tipo == "binaria" || identical(cfg$metrica, "media")
  sapply(m, function(k) if (q) (P$y - P[[k]])^2 else abs(P$y - P[[k]])) }
se_diff <- function(d, rn) { g <- gruppi_di(rn); if (!is.null(g)) { s <- rowsum(d, g); n <- rowsum(rep(1, length(d)), g); m <- sum(d) / length(d); return(sqrt(sum((s - n * m)^2)) / length(d)) }; sd(d) / sqrt(length(d)) }
# L = matrice delle perdite (casi x metodi); base = modello del percorso del corso; conc = concorrenti dal piu' semplice
scegli_da_perdite <- function(L, base, conc, rad = identity, zs = if (nrow(L) < 300) 2 else 1) {
  # sotto i 300 casi due errori standard: in 51 prove su campioni piccoli le vittorie per caso erano tutte li' (lezione 151)
  m <- colMeans(L); chi <- base
  diff <- t(sapply(conc, function(k) { d <- L[, base] - L[, k]; c(guadagno = 1 - rad(m[[k]]) / rad(m[[base]]), z = mean(d) / max(se_diff(d, rownames(L)), 1e-12)) }))
  if (length(conc)) { vince <- conc[diff[, "guadagno"] > 0.02 & diff[, "z"] > zs]
    if (length(vince)) { e <- min(rad(m[vince])); chi <- conc[rad(m[conc]) <= 1.02 * e & diff[, "z"] > zs][1] } }      # entro il 2% dal vincitore, il piu' semplice
  list(chi = chi, base = base, errori = rad(m), diff = diff)
}
scegli_gara <- function(P, base, cfg, tipo) { L <- perdite(P, cfg, tipo); rownames(L) <- rownames(P)
  rad <- if (tipo != "binaria" && identical(cfg$metrica, "media")) sqrt else identity; cn <- intersect(c(paste0("noto", 1:3), "conteggi", "misto", "elastic", "gam"), colnames(L)); s <- scegli_da_perdite(L, base, cn, rad)
  # misto a unita' note: ignorare l'unita' sarebbe il modello sbagliato, e il misto si legge come il lineare. Niente soglia: basta che
  # sbagli meno, e gli altri devono battere lui (lezione 161)
  if (isTRUE(.RM$unita_note) && "misto" %in% cn && s$errori[["misto"]] < s$errori[[base]]) s$chi <- scegli_da_perdite(L, "misto", setdiff(cn, c("misto", "conteggi", grep("^noto", cn, value = TRUE))), rad)$chi
  sfida_noto(s, L, base, cn, rad, cfg) }
# IL GIA' NOTO E' IL PUNTO FERMO: l'onere della prova sta alle novita'. Una formula nota cede solo a un'evidenza netta (errore almeno 2% piu'
# basso e vantaggio oltre DUE errori standard), e la sostituzione va approvata da chi decide (decisioni$supera_noto = true). Finche' non
# e' approvata si consegna il gia' noto e l'evidenza resta come proposta (lezione 167, regola dell'utente). Con obiettivo interpretativo
# lo sfidante e' solo il percorso del corso (leggibile); con obiettivo "effetto" la formula nota e' un confronto e non si consegna (lezione 169)
sfida_noto <- function(s, L, base, conc, rad, cfg) {
  nt <- grep("^noto", conc, value = TRUE); if (!length(nt) || identical(cfg$obiettivo, "effetto")) return(s)
  b <- nt[which.min(s$errori[nt])]; cn <- c(base, if (!identical(cfg$obiettivo, "interpretativo")) setdiff(conc, nt))
  z <- scegli_da_perdite(L, b, cn, rad, zs = 2); s$noto <- b; s$sfidante <- if (z$chi == b) NULL else z$chi; s$sfida <- z$diff; s$chi <- if (is.null(s$sfidante) || !isTRUE(cfg$decisioni$supera_noto)) b else s$sfidante; s }
gara <- function(st, div, cfg, cvr = NULL, lo = NULL, tipo = "quantitativa", base = "finale", dove = NULL) {
  F <- if (tipo == "binaria") "8_logistica" else "9_verifica"; ps <- if (tipo == "binaria") "L.13" else "9.10"
  P <- corri_gara(pezzi_gara(st, div, cvr, dove, lo), cfg, tipo); if (nrow(P) < 20) return(NULL)
  s <- scegli_gara(P, base, cfg, tipo); met <- intersect(names(nomi_gara), names(P))
  tab <- t(sapply(met, function(k) if (tipo == "binaria") metriche_logit(P$y, P[[k]], P$.naive, mean(P$.naive)) else metriche_reg(P$y, P[[k]], P$.naive, P$.media)))
  guida <- if (tipo == "binaria") "Brier" else if (identical(cfg$metrica, "media")) "RMSE" else "MAE"
  solo_confronto <- !identical(cfg$obiettivo %||% "previsivo", "previsivo"); chi <- if (solo_confronto && is.null(s$noto)) base else s$chi
  salva_tab(round(tab, 4), if (tipo == "binaria") "8_gara" else "9_gara")
  registra(F, ps, "gara tra metodi", paste(sprintf("%s %.4g", met, s$errori[met]), collapse = "; "),
           sprintf("%s sugli stessi %d casi mai visti; un concorrente vince se migliora di oltre il 2%% e di oltre %s della differenza caso per caso", guida, nrow(P), if (nrow(P) < 300) "due errori standard (pochi casi)" else "un errore standard"),
           if (solo_confronto && is.null(s$noto)) sprintf("obiettivo %s: la gara dice solo quanto si potrebbe prevedere meglio (%s); si consegna il percorso del corso", cfg$obiettivo, nome_metodo(s$chi, cfg)) else
             if (!is.null(s$noto)) sprintf("si consegna: %s (vedi 9.17)", nome_metodo(chi, cfg)) else
             if (chi == base) "nessun concorrente fa davvero meglio: resta il percorso del corso, che si legge meglio" else
             sprintf("vince %s: errore %.0f%% piu' basso (%.1f errori standard)", nome_metodo(chi, cfg), 100 * s$diff[chi, "guadagno"], s$diff[chi, "z"]), "AUTO")
  if (!is.null(s$noto)) registra_sfida(F, s, cfg)
  list(P = P, tab = tab, chi = chi, base = base, migliore = s$sfidante %||% s$chi, diff = s$diff, guida = guida, tipo = tipo, noto = s$noto, sfidante = s$sfidante, sfida = s$sfida)
}

# ---------------------------------------------------------------------
# INTERVALLI DI PREVISIONE (conformal, Vovk et al. 2005; per fasce di previsione: Mondrian). Si usano gli errori sui casi mai
# visti, quindi valgono per qualunque metodo e senza ipotesi di normalita'. Fasce: chi prevede tanto sbaglia anche di piu'
# ---------------------------------------------------------------------
fasce_errore <- function(yo, yh, liv = 0.9) {
  n <- length(yo); B <- max(1, min(8, floor(n / 60))); a <- (1 - liv) / 2
  br <- if (B > 1) unique(quantile(yh, seq(0, 1, length.out = B + 1), names = FALSE)) else range(yh); B <- max(1, length(br) - 1)
  g <- if (B > 1) cut(yh, br, include.lowest = TRUE, labels = FALSE) else rep(1L, n); e <- yo - yh
  q <- t(sapply(seq_len(B), function(b) { r <- sort(e[g == b]); m <- length(r); c(yh = median(yh[g == b]), basso = r[max(1, floor((m + 1) * a))], alto = r[min(m, ceiling((m + 1) * (1 - a)))], n = m) }))
  as.data.frame(q)
}
applica_fasce <- function(f, yh, lim = c(-Inf, Inf)) { ap <- function(v) if (nrow(f) == 1) rep(v, length(yh)) else approx(f$yh, v, yh, rule = 2, ties = mean)$y
  data.frame(previsto = yh, basso = pmin(pmax(yh + ap(f$basso), lim[1]), lim[2]), alto = pmax(pmin(yh + ap(f$alto), lim[2]), lim[1])) }
intervalli <- function(P, metodo, liv = 0.9, lim = c(-Inf, Inf), seed = 1) {
  yo <- P$y; yh <- P[[metodo]]; set.seed(seed); n <- length(yo); g <- gruppi_di(rownames(P)) %||% rownames(P); u <- unique(g)
  cop <- matrix(NA_real_, 20, 4)                # copertura misurata: fasce imparate su meta' dei casi, controllate sull'altra
  for (r in 1:20) { a <- g %in% sample(u, floor(length(u) / 2)); if (sum(a) < 10 || sum(!a) < 10) next
    z <- applica_fasce(fasce_errore(yo[a], yh[a], liv), yh[!a], lim); d <- yo[!a] >= z$basso & yo[!a] <= z$alto; t <- cut(rank(yh[!a], ties.method = "first"), 3, labels = FALSE)
    cop[r, ] <- c(mean(d), tapply(d, factor(t, 1:3), mean)) }
  f <- fasce_errore(yo, yh, liv); z <- applica_fasce(f, yh, lim); cm <- colMeans(cop, na.rm = TRUE)
  list(fasce = f, livello = liv, copertura = cm[1], copertura_fasce = setNames(cm[2:4], c("previsioni basse", "medie", "alte")), ampiezza = median(z$alto - z$basso), lim = lim, n = n)
}
registra_intervalli <- function(iv, y) registra("9_verifica", "9.12", "intervallo della singola previsione",
  sprintf("intervallo al %.0f%%: ampiezza tipica %.4g; copertura misurata %.1f%% (previsioni basse %.0f%%, medie %.0f%%, alte %.0f%%)", 100 * iv$livello, iv$ampiezza, 100 * iv$copertura, 100 * iv$copertura_fasce[1], 100 * iv$copertura_fasce[2], 100 * iv$copertura_fasce[3]),
  "errori osservati sui casi mai visti, per fasce di previsione (conformal): nessuna ipotesi di normalita'; copertura controllata su meta' dei casi tenuta da parte",
  if (abs(iv$copertura - iv$livello) > 0.04) "ATTENZIONE: la copertura misurata si allontana da quella dichiarata, usare gli intervalli con cautela" else "la copertura dichiarata regge", if (abs(iv$copertura - iv$livello) > 0.04) "PROPOSTA" else "AUTO")

# ---------------------------------------------------------------------
# P-VALUE ONESTI: dopo aver scelto il modello sui dati, i p-value sugli stessi dati sono troppo ottimisti.
#   con una verifica: la formula scelta si ristima SOLO sui casi che non hanno partecipato alla scelta (data splitting, Cox 1975)
#   con pochi dati:   test della x nel modello con tutte le candidate, dove nessuna scelta e' stata fatta (Harrell 2015)
# ---------------------------------------------------------------------
wald_var <- function(m, nomi, V) { b <- coef(m); as <- attr(model.matrix(m), "assign"); tl <- termini(m); k <- which(sapply(tl, function(t) any(var_base(t) %in% nomi)))
  i <- which(as %in% k & !is.na(b)); i <- i[names(b)[i] %in% rownames(V)]; if (!length(i)) return(NA_real_); bb <- b[i]; VV <- V[names(bb), names(bb), drop = FALSE]
  s <- tryCatch(as.numeric(t(bb) %*% MASS::ginv(VV) %*% bb), error = function(e) NA_real_); pchisq(s, length(bb), lower.tail = FALSE) }
p_onesti <- function(st, div, cfg, m_fin, lo = NULL) {
  bin <- !is.null(lo); F <- if (bin) "8_logistica" else "9_verifica"; vb <- function(m) vcovHC(m, type = "HC1"); vv <- function(m) if (bin) vb(m) else vc_rob(m)
  x <- unique(sub("_og$", "", unlist(lapply(termini(m_fin), var_base)))); if (!length(x)) return(NULL); vq <- .RM$quiet
  if (length(div$val)) { .RM$quiet <- TRUE; dv <- do.call(rbind, unname(lapply(div$val, function(z) if (bin) applica_logit(z, st, lo) else applica_stato(z, st)))); .RM$quiet <- vq
    f <- formula(if (bin) lo$g else st$fit4); m <- tryCatch(suppressWarnings(if (bin) glmx(f, droplevels(dv)) else lmx(f, droplevels(dv))), error = function(e) NULL); come <- sprintf("formula ristimata sui soli %d casi che non hanno partecipato alla scelta", nrow(dv))
  } else { d <- st$d_imp; if (bin) d$.yb <- evento_binario(d, st$y, lo$soglia, lo$evento %||% ""); xx <- setdiff(x_iniziali(d, st$y), ".yb")
    # forma decisa prima di guardare y: curva (spline a 3 gradi) per ogni quantitativa se i dati bastano, retta altrimenti
    cu <- sapply(xx, function(v) is.numeric(d[[v]]) && length(unique(d[[v]])) >= 10); np <- sum(sapply(xx, function(v) if (is.numeric(d[[v]])) 1 else nlevels(d[[v]]) - 1)) + 2 * sum(cu); ne <- if (bin) min(table(d$.yb)) else nrow(d)
    tt <- if (ne >= 10 * np) ifelse(cu, sprintf("splines::ns(%s, 3)", xx), xx) else xx; stima <- function(t) tryCatch(suppressWarnings(if (bin) glmx(f_da_termini(".yb", t), d) else lmx(f_da_termini(st$y, t), d)), error = function(e) NULL)
    m <- stima(tt) %||% stima(xx); come <- "pochi dati: test nel modello con tutte le x candidate e forme fissate prima, dove non e' stata fatta nessuna scelta" }
  if (is.null(m)) return(NULL); Vf <- vv(m_fin); Vm <- vv(m)
  t <- data.frame(variabile = x, p_dopo_la_scelta = sapply(x, function(v) wald_var(m_fin, c(v, paste0(v, "_og")), Vf)), p_onesto = sapply(x, function(v) wald_var(m, c(v, paste0(v, "_og")), Vm)), row.names = NULL)
  t$lettura <- ifelse(is.na(t$p_onesto), "non verificabile", ifelse(t$p_onesto < 0.05, "confermata", ifelse(t$p_dopo_la_scelta < 0.05, "da non dare per certa", "debole"))); t <- t[order(t$p_onesto), ]
  salva_tab(t, if (bin) "8_p_onesti" else "9_p_onesti"); nd <- t$variabile[t$lettura == "da non dare per certa"]
  registra(F, if (bin) "L.14" else "9.11", "p-value onesti", sprintf("%d variabili nel modello: %d confermate%s", nrow(t), sum(t$lettura == "confermata"), if (length(nd)) paste0("; da non dare per certe: ", paste(nd, collapse = ", ")) else ""),
           paste("i p-value dopo una selezione sono ottimisti;", come), if (length(nd)) "nel racconto dei risultati queste variabili vanno dichiarate incerte" else "-", "AUTO")
  attr(t, "come") <- come; t
}

# ---------------------------------------------------------------------
# CONSEGNA: il modello scelto, stimato su tutti i dati, in un file che rm_prevedi.R sa usare sui casi nuovi
# ---------------------------------------------------------------------
stato_minimo <- function(st) st[intersect(c("y", "stato_prep", "pesi_ab", "d_imp", "cfg", "quote_def", "mappe", "lambda"), names(st))]
prevedi_modello <- function(mc, dv, quale = "consegnato") { o <- if (quale == "corso") mc$corso else mc
  if (o$chi %in% c("iniziale", "finale")) { if (mc$tipo == "binaria") prev_glm(o$modello, dv) else prev_lm(o$modello, dv, if (o$chi == "iniziale") 1 else mc$st$lambda) } else prevedi_conc(o$modello, dv) }
prepara_consegna <- function(st, div, cfg, ga, m_fin, lo = NULL) {
  tipo <- ga$tipo; bin <- tipo == "binaria"; vq <- .RM$quiet; .RM$quiet <- TRUE; on.exit(.RM$quiet <- vq); ap <- function(z) if (bin) applica_logit(z, st, lo) else applica_stato(z, st)
  yn <- if (bin) ".yb" else st$y; d0 <- st$d_imp; if (bin) d0$.yb <- evento_binario(d0, st$y, lo$soglia, lo$evento %||% "")
  d2 <- if (bin) lo$d else st$d2; nuovi <- if (length(div$val)) do.call(rbind, unname(lapply(div$val, ap))) else NULL
  unisci <- function(d) { if (is.null(nuovi)) return(d); k <- intersect(names(d), names(nuovi)); r <- rbind(d[k], nuovi[k]); rownames(r) <- c(rownames(d), rownames(nuovi)); r }
  max_r <- 20000; tutti <- function(d) { d <- unisci(d); if (nrow(d) > max_r) { set.seed(1); d <- d[sort(sample(nrow(d), max_r)), ] }; d }
  fit_di <- function(chi) if (chi == "finale") m_fin else if (chi == "iniziale") { xi <- setdiff(x_iniziali(d0, st$y), ".yb"); if (bin) suppressWarnings(glmx(f_da_termini(".yb", xi), unisci(d0))) else lmx(formula(st$fit0), unisci(d0)) } else {
    s2 <- st; s2$scala_gam <- ga$scala; r <- stima_concorrenti(s2, cfg, tipo, quali = if (chi == "gam") c("elastic", "gam") else chi, dati = tutti(if (chi %in% c("conteggi", "misto")) d2 else d0), y = yn, lo = lo); r[[chi]] }
  m <- fit_di(ga$chi); chi <- ga$chi; if (is.null(m)) { chi <- ga$base; m <- fit_di(chi) }
  lim <- if (bin) c(0, 1) else { r <- range(d0[[st$y]]); c(if (r[1] >= 0) 0 else -Inf, Inf) }
  sm <- stato_minimo(st); sm$d_imp <- d0; cfg$.etichette_usate <- .RM$etichette_usate
  mc <- list(tipo = tipo, y = st$y, chi = chi, modello = m, st = sm, cfg = cfg, lo = if (bin) list(soglia = lo$soglia, evento = lo$evento, mappe_b = lo$mappe_b) else NULL, corso = list(chi = ga$base, modello = if (chi == ga$base) m else fit_di(ga$base)))
  if (!bin) { l <- cfg$livello_intervallo %||% 0.9; mc$intervalli <- intervalli(ga$P, chi, l, lim); mc$corso$intervalli <- intervalli(ga$P, ga$base, l, lim) }
  saveRDS(mc, file.path(cfg$output, "modello_consegnato.rds")); mc
}

# cambiando una x devono cambiare anche le colonne calcolate da lei (piu' cemento = rapporto acqua/cemento piu' basso): senza, il
# calcestruzzo diceva "piu' cemento, meno resistenza" (lezione 159). Si rilancia codice_preparazione solo se e' ripetibile, cioe' se
# sui dati gia' preparati non cambia nulla; se la x e' lei stessa una colonna calcolata, resta il valore imposto
ricalcola_di <- function(cfg, d) { k <- cfg$codice_preparazione %||% ""; if (!nzchar(k)) return(function(z, v) z)
  rifai <- function(d) tryCatch({ eval(parse(text = k)); d }, error = function(e) NULL); prova <- rifai(d); if (is.null(prova) || !isTRUE(all.equal(prova, d, check.attributes = FALSE))) return(function(z, v) z)
  function(z, v) { r <- rifai(z); if (is.null(r) || nrow(r) != nrow(z) || !isTRUE(all.equal(r[[v]], z[[v]]))) z else r } }
# lettura di un modello qualunque: quanto peggiora la previsione se si mescola una x, e quanto cambia y tra valori tipici della x
leggi_modello <- function(mc, div, cfg, max_n = 1500) {
  vq <- .RM$quiet; .RM$quiet <- TRUE; on.exit(.RM$quiet <- vq); d <- if (length(div$val)) div$val[[1]] else div$build; set.seed(1); if (nrow(d) > max_n) d <- d[sample(nrow(d), max_n), ]
  bin <- mc$tipo == "binaria"; ap <- function(z) if (bin) applica_logit(z, mc$st, mc$lo) else applica_stato(z, mc$st); pr <- function(z) prevedi_modello(mc, ap(z)); p0 <- pr(d); yo <- ap(d)[[if (bin) ".yb" else mc$y]]
  ri <- ricalcola_di(mc$cfg, d); pe <- function(p) if (bin) mean((yo - p)^2) else errore_guida(yo, p, cfg); e0 <- pe(p0); x <- intersect(names(d), c(setdiff(mc$st$stato_prep$colonne, c(mc$y, ".w")), names(mc$st$stato_prep$effetti_gruppo)))
  r <- lapply(x, function(v) { z <- d[[v]]; e <- mean(sapply(1:3, function(i) { a <- d; a[[v]] <- sample(z); pe(pr(ri(a, v))) })); u <- unique(z[!is.na(z)]); if (length(u) < 2) return(NULL)
    if (is.numeric(z) && length(u) > 2) { q <- signif(quantile(z, c(.25, .75), na.rm = TRUE, names = FALSE), 3); if (q[1] == q[2]) q <- signif(range(z, na.rm = TRUE), 3); da <- q[1]; a <- q[2] } else { tb <- sort(table(z), decreasing = TRUE); da <- names(tb)[1]; a <- names(tb)[2]; if (is.numeric(z)) { w <- sort(u); da <- w[1]; a <- w[2] } }
    A <- B <- d; A[[v]] <- da; B[[v]] <- a; data.frame(variabile = v, peso_pct = round(100 * (e / e0 - 1), 1), da = as.character(da), a = as.character(a), effetto = mean(pr(ri(B, v))) - mean(pr(ri(A, v)))) })
  r <- do.call(rbind, r); if (is.null(r)) return(NULL); r <- r[order(-r$peso_pct), ]; rownames(r) <- NULL; .RM$quiet <- vq; salva_tab(r, if (bin) "8_lettura_consegnato" else "9_lettura_consegnato"); r
}

# l'esito della gara si aggiunge alla riga di esperienza.csv: col tempo dice quando conviene ogni metodo
esperienza_gara <- function(cfg, ga, tipo_riga) { f <- file.path(cfg$output, "esperienza.csv"); if (!file.exists(f)) return(invisible()); e <- read.csv(f, stringsAsFactors = FALSE); i <- which(e$tipo == tipo_riga); if (!length(i)) return(invisible())
  for (k in c("conteggi", "misto", "elastic", "gam")) { if (!paste0("gara_", k) %in% names(e)) e[[paste0("gara_", k)]] <- NA_real_; if (k %in% rownames(ga$tab)) e[[paste0("gara_", k)]][i] <- ga$tab[k, ga$guida] }
  if (!"gara_corso" %in% names(e)) e$gara_corso <- NA_real_; e$gara_corso[i] <- ga$tab[ga$base, ga$guida]; e$consegnato[i] <- ga$chi; write.csv(e, f, row.names = FALSE) }
registra_sfida <- function(F, s, cfg) { ap <- isTRUE(cfg$decisioni$supera_noto); k <- s$sfidante
  registra(F, "9.17", "il gia' noto messo alla prova", if (is.null(k)) paste(sprintf("%s: errore %+.1f%% (%.1f errori standard)", rownames(s$sfida), -100 * s$sfida[, "guadagno"], s$sfida[, "z"]), collapse = "; ") else sprintf("%s sbaglia il %.0f%% in meno di %s (%.1f errori standard)", nome_metodo(k, cfg), 100 * s$sfida[k, "guadagno"], nome_metodo(s$noto, cfg), s$sfida[k, "z"]),
    "l'onere della prova sta alle novita': almeno 2% di errore in meno e oltre due errori standard, sui casi mai visti", if (is.null(k)) "nessuna evidenza netta contro: resta la formula gia' nota" else if (ap) "evidenza approvata: si consegna il metodo nuovo" else "NUOVA EVIDENZA DA APPROVARE: per ora si consegna la formula nota; per accettare il metodo nuovo decisioni$supera_noto = true", if (is.null(k)) "AUTO" else if (ap) "UTENTE" else "PROPOSTA") }
# quanto pesa l'unita': quota di varianza tra unita' e pendenze che cambiano da un'unita' all'altra. Vale per ogni obiettivo
racconta_misto <- function(st, cfg, lo, tipo, mc) {
  vq <- .RM$quiet; .RM$quiet <- TRUE; m <- if (mc$chi == "misto") mc$modello else stima_concorrenti(st, cfg, tipo, quali = "misto", dati = if (tipo == "binaria") lo$d else NULL, y = if (tipo == "binaria") ".yb" else st$y, lo = lo)$misto; .RM$quiet <- vq; if (is.null(m)) return(NULL)
  s <- as.data.frame(lme4::VarCorr(m$fit)); pe <- lapply(m$pendenze, function(v) { b <- tryCatch({ a <- m$fit; dn <- eval(a@call$data); eps <- 1e-3 * m$sc[[v]][2]; d1 <- dn; d1[[v]] <- d1[[v]] + eps; mean(predict(a, d1, re.form = NA) - predict(a, dn, re.form = NA)) / eps }, error = function(e) NA); data.frame(variabile = v, effetto_medio = b, sd_tra_unita = s$sdcor[s$grp == ".g" & s$var1 == paste0(".s_", v) & is.na(s$var2)][1] / m$sc[[v]][2]) })
  pe <- do.call(rbind, pe); registra(if (tipo == "binaria") "8_logistica" else "9_verifica", "9.15", "quanto conta l'unita'", sprintf("%d unita'; a parita' di x il %.0f%% della variabilita' rimasta e' tra unita'%s", length(m$unita), 100 * m$icc, if (length(m$pendenze)) paste0("; l'effetto di ", paste(m$pendenze, collapse = ", "), " cambia da unita' a unita'") else ""),
    "modello misto con intercetta casuale; pendenza casuale se l'AIC scende di 10", if (length(m$pendenze)) "un solo numero per quell'effetto e' una media: dire quanto varia tra le unita'" else if (isTRUE(m$icc > 0.1)) "le unita' differiscono per ragioni che le x non spiegano" else "le x spiegano quasi tutte le differenze tra unita'", "AUTO")
  list(icc = m$icc, n = length(m$unita), pendenze = pe, note = isTRUE(.RM$unita_note)) }
# dopo la scelta iniziale/finale: gara, consegna, intervalli, p-value onesti. Aggiorna st$consegna
gara_e_consegna <- function(st, div, cfg, cvr = NULL, lo = NULL, m_fin, tipo, dove = NULL) {
  bin <- tipo == "binaria"; base <- st$consegna$chi %||% "finale"
  if (tipo == "conteggio") registra("9_verifica", "9.10a", "y e' un conteggio", sprintf("%s: valori interi da %d a %d, %.0f%% di zeri", st$y, min(st$d[[st$y]]), max(st$d[[st$y]]), 100 * mean(st$d[[st$y]] == 0)),
    "i conteggi hanno varianza che cresce con la media: in gara entra anche la regressione binomiale negativa", "config tipo_y = \"quantitativa\" per escluderla; `esposizione` se i casi sono osservati per tempi diversi", "AUTO")
  .RM$errori_note <- NULL; ga <- gara(st, div, cfg, cvr, lo, tipo, base, dove); if (length(.RM$errori_note)) registra(if (bin) "8_logistica" else "9_verifica", "9.16", "formule gia' note non stimabili", paste(.RM$errori_note, collapse = "; "), "devono usare le colonne preparate", "correggere contesto$formule_note", "PROPOSTA"); if (is.null(ga)) return(st)
  mc <- prepara_consegna(st, div, cfg, ga, m_fin, lo); ga$chi <- mc$chi; if (!bin) registra_intervalli(mc$intervalli, st$y)
  if (!is.null(.RM$gruppi)) st$misto <- tryCatch(racconta_misto(st, cfg, lo, tipo, mc), error = function(e) { message("unita': ", conditionMessage(e)); NULL })
  st$p_onesti <- tryCatch(p_onesti(st, div, cfg, m_fin, lo), error = function(e) { message("p-value onesti: ", conditionMessage(e)); NULL })
  if (!isTRUE(cfg$veloce)) st$lettura <- tryCatch(leggi_modello(mc, div, cfg), error = function(e) { message("lettura del modello: ", conditionMessage(e)); NULL })
  esperienza_gara(cfg, ga, if (bin) "binaria" else "quantitativa")
  if (grepl("^noto", mc$chi)) { z <- as.data.frame(coef(summary(mc$modello$fit))); st$noto <- list(testo = mc$modello$testo, coef = data.frame(termine = rownames(z), b = z[, 1], SE = z[, 2], row.names = NULL)) }
  if (tipo == "conteggio" && "conteggi" == mc$chi) st$irr <- mc$modello$fit
  st$gara <- ga[intersect(c("tab", "chi", "base", "migliore", "diff", "guida", "tipo", "noto", "sfidante", "sfida"), names(ga))]; st$gara$n <- nrow(ga$P); st$intervalli <- mc$intervalli
  if (mc$chi != base) { st$consegna$chi <- mc$chi; st$consegna$cons <- ga$tab[mc$chi, ]; st$consegna$base <- ga$tab[base, ]; st$consegna$nome <- nome_metodo(mc$chi, cfg)
    st$consegna$motivo <- if (grepl("^noto", mc$chi)) (if (is.null(ga$sfidante)) "e' la formula gia' nota e nessun altro metodo la smentisce in modo netto sui casi mai visti" else sprintf("e' la formula gia' nota; un altro metodo (%s) sbaglia il %.0f%% in meno: evidenza nuova, da approvare prima di sostituirla", nome_metodo(ga$sfidante, cfg), 100 * ga$sfida[ga$sfidante, "guadagno"])) else sprintf("nella gara tra metodi sbaglia il %.0f%% in meno del miglior modello del percorso del corso, %s", 100 * ga$diff[mc$chi, "guadagno"],  if (mc$chi == "misto" && isTRUE(.RM$unita_note)) "perche' usa la storia di ogni unita'" else "oltre il margine del caso") }
  st
}

# ---------------------------------------------------------------------
# IL CONTESTO: cio' che chi conosce il problema si aspetta (config contesto$segni_attesi = {"x": "+"}) contro cio' che dicono i dati.
# Un segno opposto all'atteso non e' un errore del modello: e' una domanda (confondente? dato sbagliato? scoperta?)
# ---------------------------------------------------------------------
controlla_segni <- function(st, cfg) {
  sa <- cfg$contesto$segni_attesi; if (!length(sa)) return(invisible(NULL)); bin <- isTRUE(st$binaria); F <- if (bin) "8_logistica" else "9_verifica"
  l <- st$lettura %||% { m <- readRDS(file.path(cfg$output, "modello_consegnato.rds")); leggi_modello(m, list(build = NULL, val = list(m$st$d_imp)), cfg) }
  for (v in names(sa)) { i <- match(v, l$variabile); if (is.na(i)) { registra(F, "9.13", paste("segno atteso di", v), "la variabile non e' nel modello", "confronto con cio' che si sa del problema", "controllare il nome o perche' e' uscita", "PROPOSTA"); next }
    e <- l$effetto[i]; ok <- sign(e) == if (sa[[v]] %in% c("+", "1")) 1 else -1
    registra(F, "9.13", paste("segno atteso di", v), sprintf("atteso %s, stimato %+.3g (da %s a %s)", sa[[v]], e, l$da[i], l$a[i]), "confronto con cio' che si sa del problema (contesto dichiarato prima di vedere i risultati)",
             if (ok) "concorda" else "NON concorda: cercare un confondente, un errore nei dati o una x che fa da tramite prima di raccontarlo", if (ok) "AUTO" else "PROPOSTA") }
}
