# Funciones compartidas por todos los scripts.
suppressPackageStartupMessages({
  library(dplyr); library(tidyr); library(readxl); library(lubridate)
  library(sandwich); library(lmtest); library(sampleSelection); library(ggplot2)
})
if (!isTRUE(l10n_info()[["UTF-8"]])) invisible(suppressWarnings(Sys.setlocale("LC_CTYPE", "C.UTF-8")))
options(dplyr.summarise.inform = FALSE)
SEMILLA <- 20260728; B_BOOT <- 999

# MCO con errores agrupados por país. Los efectos fijos entran como dummies.
mco <- function(f, d) {
  d <- as.data.frame(d); rownames(d) <- NULL; m <- lm(f, data = d)
  usadas <- as.integer(rownames(model.frame(m)))
  g <- d$pais[usadas]
  V <- vcovCL(m, cluster = g, type = "HC1"); G <- length(unique(g))
  b <- coef(m); ok <- !is.na(b); se <- rep(NA_real_, length(b)); names(se) <- names(b)
  se[names(b)[ok]] <- sqrt(diag(V))[names(b)[ok]]
  list(b = b, se = se, p = 2 * pt(-abs(b / se), df = G - 1), n = nobs(m), G = G,
       r2 = summary(m)$r.squared, gl = G - 1, modelo = m)
}

# Heckit en dos etapas. Devuelve coeficientes, errores analíticos (Heckman, 1979)
# y diagnósticos. Se valida contra sampleSelection::heckit en 02_replica.R.
heckit2 <- function(sel, res, d, analitico = TRUE) {
  vars <- unique(c(all.vars(sel), all.vars(res)))
  d <- d[complete.cases(d[, vars]), ]
  W <- model.matrix(sel, d); y1 <- d[[all.vars(sel)[1]]]
  W <- W[, apply(W, 2, function(z) any(z != 0)), drop = FALSE]
  pr <- suppressWarnings(glm.fit(W, y1, family = binomial("probit")))
  ind <- pr$linear.predictors; lam <- dnorm(ind) / pnorm(ind)
  s <- y1 == 1
  X <- model.matrix(res, d[s, ]); X <- X[, apply(X, 2, function(z) any(z != 0)), drop = FALSE]
  X1 <- X; X <- cbind(X, IMR = lam[s]); y <- d[[all.vars(res)[1]]][s]
  o <- lm.fit(X, y)
  if (anyNA(o$coefficients)) { X <- X[, !is.na(o$coefficients)]; X1 <- X[, colnames(X) != "IMR"]; o <- lm.fit(X, y) }
  b <- o$coefficients; if (!"IMR" %in% names(b)) stop("IMR colineal")
  bl <- b[["IMR"]]; e <- o$residuals
  del <- lam[s] * (lam[s] + ind[s]); sig2 <- sum(e^2) / sum(s) + bl^2 * mean(del); rho <- bl / sqrt(sig2)
  out <- list(b = b, n = nrow(d), n1 = sum(s), G = n_distinct(d$pais), sigma = sqrt(sig2), rho = rho)
  if (analitico && !anyNA(b)) {
    XX <- solve(crossprod(X)); Vg <- chol2inv(pr$qr$qr[seq_len(pr$rank), seq_len(pr$rank), drop = FALSE])
    XDW <- crossprod(X, del * W[s, ][, pr$qr$pivot[seq_len(pr$rank)]])
    V <- sig2 * XX %*% (crossprod(X, (1 - rho^2 * del) * X) + rho^2 * XDW %*% Vg %*% t(XDW)) %*% XX
    out$se <- setNames(sqrt(diag(V)), names(b)); out$p <- 2 * pnorm(-abs(b / out$se))
    out$cor_ba2 <- if ("BA2" %in% colnames(X)) cor(X[, "BA2"], lam[s]) else NA
    out$pr2 <- 1 - pr$deviance / pr$null.deviance; out$auc <- auc(pr$fitted.values, y1)
    # Versión del script de Python entregado (ponderador equivocado)
    D2 <- crossprod(X, (-del - lam[s]^2) * W[s, ][, pr$qr$pivot[seq_len(pr$rank)]])
    V2 <- sig2 * XX + bl^2 * XX %*% D2 %*% Vg %*% t(D2) %*% XX
    out$se_python <- setNames(sqrt(diag(V2)), names(b))
    out$r2_imr <- 1 - sum(lm.fit(X1, lam[s])$residuals^2) / sum((lam[s] - mean(lam[s]))^2)
  }
  out
}

# Bootstrap por bloques de país: re-muestrea países enteros y repite AMBAS etapas.
boot_heckit <- function(sel, res, d, claves = c("BA2", "IMR"), B = B_BOOT) {
  set.seed(SEMILLA)
  vars <- unique(c(all.vars(sel), all.vars(res)))
  d <- as.data.frame(d[complete.cases(d[, vars]), ]); idx <- split(seq_len(nrow(d)), d$pais)
  M <- replicate(B, {
    r <- tryCatch(heckit2(sel, res, d[unlist(idx[sample(length(idx), replace = TRUE)]), ], FALSE)$b[claves],
                  error = function(e) setNames(rep(NA_real_, length(claves)), claves)); r })
  list(se = apply(M, 1, sd, na.rm = TRUE), ic = apply(M, 1, quantile, c(.025, .975), na.rm = TRUE),
       fallas = mean(is.na(M[1, ])))
}
auc <- function(p, y) { r <- rank(p); a <- sum(y == 1); (sum(r[y == 1]) - a * (a + 1) / 2) / (a * sum(y == 0)) }

# --- Salida a LaTeX: ningún número del informe se escribe a mano -------------
fmt <- function(x, d = 3) { r <- formatC(x, format = "f", digits = d, big.mark = "", decimal.mark = "{,}")
  ifelse(x < 0, paste0("$-$", sub("^-", "", r)), r) }
ent <- function(x) formatC(x, format = "d", big.mark = ".", decimal.mark = ",")
est <- function(p) ifelse(is.na(p), "", ifelse(p < .01, "$^{***}$", ifelse(p < .05, "$^{**}$", ifelse(p < .10, "$^{*}$", ""))))
.num <- new.env(); num <- function(nombre, valor) assign(nombre, valor, envir = .num)
guardar_numeros <- function(archivo) { k <- sort(ls(.num))
  writeLines(sprintf("\\newcommand{\\%s}{%s\\xspace}", k, vapply(k, get, "", envir = .num)), archivo) }
fila <- function(etq, ms, v, d = 3) c(
  paste0(etq, " & ", paste(vapply(ms, function(m) if (v %in% names(m$b)) paste0(fmt(m$b[[v]], d), est(m$p[[v]])) else "", ""), collapse = " & "), " \\\\"),
  paste0(" & ", paste(vapply(ms, function(m) if (v %in% names(m$b)) paste0("(", fmt(m$se[[v]], d), ")") else "", ""), collapse = " & "), " \\\\[2pt]"))
linea <- function(etq, x) paste0(etq, " & ", paste(x, collapse = " & "), " \\\\")
