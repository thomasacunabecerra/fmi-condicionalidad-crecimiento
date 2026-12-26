# Reproduce lo entregado en julio y mide, de a un cambio por vez, qué mueve cada error.
source("R/00_funciones.R")
prep <- function(p) p %>% rename(pais = `Country Code`, crec = NGDP_RPCH, elec = electoral) %>% arrange(pais, year) %>% group_by(pais) %>%
  mutate(deuda_1 = lag(GGXWDG_NGDP), fiscal_1 = lag(GGXCNL_NGDP), cc_1 = lag(BCA_NGDPD), crec_1 = lag(crec)) %>% ungroup()
e <- prep(read.csv("datos/entregado/panel_fmi_paisanio.csv", check.names = FALSE))
n <- read.csv("datos/procesados/panel_1980_2019.csv")
S <- IMFn ~ deuda_1 + fiscal_1 + cc_1 + crec_1 + elec; O <- crec ~ BA2 + deuda_1 + fiscal_1; OC <- crec ~ BA2 + deuda_1 + fiscal_1 + cc_1 + crec_1

pk <- heckit(S, O, data = e, method = "2step"); cp <- coef(summary(pk)); h0 <- heckit2(S, O, e)
stopifnot(abs(h0$b["BA2"] - cp["BA2", 1]) < 1e-6, abs(h0$se["IMR"] - cp["invMillsRatio", 2]) < 0.005)   # función propia = paquete
stopifnot(round(h0$b["BA2"], 4) == .0368, round(h0$b["IMR"], 2) == 1.59, h0$n == 3383, h0$n1 == 1237)  # = diapositivas
ml <- heckit(S, O, data = e, method = "ml")
usada <- e[complete.cases(e[, c("IMFn","deuda_1","fiscal_1","cc_1","crec_1","elec","crec","BA2")]), ]
ll0 <- as.numeric(logLik(glm(S, binomial("probit"), usada))) + as.numeric(logLik(lm(O, usada, subset = IMFn == 1)))
lr <- 2 * (as.numeric(logLik(ml)) - ll0); p_lr <- pchisq(lr, 1, lower.tail = FALSE)
m0 <- lm(O, filter(e, IMFn == 1)); m1 <- lm(O, filter(usada, IMFn == 1)); r0 <- cor.test(~ BA2 + crec, filter(e, IMFn == 1))
hC <- heckit2(S, OC, e)
h1 <- heckit2(S, O, filter(e, year <= 2019)); h2 <- heckit2(S, O, n); h3 <- heckit2(S, OC, n)
h4 <- heckit2(S, O, filter(n, !avanzada))
ms <- list(h0, h1, h2, h4, h3); bs <- list(boot_heckit(S, O, e), boot_heckit(S, O, filter(e, year <= 2019)), boot_heckit(S, O, n), boot_heckit(S, O, filter(n, !avanzada)), boot_heckit(S, OC, n))
saveRDS(list(ms = ms, bs = bs), "datos/procesados/heckit_etapas.rds")
ic <- function(b, v, d = 2) paste0("[", fmt(b$ic[1, v], d), "; ", fmt(b$ic[2, v], d), "]")
writeLines(c("\\begin{tabular}{lccccc}\\toprule",
  " & (1) & (2) & (3) & (4) & (5) \\\\", " & Entregado & Hasta 2019 & DPI completo & Sin avanzadas & Todos los controles \\\\ \\midrule",
  fila("Condiciones vinculantes", ms, "BA2"), fila("Razón inversa de Mills", ms, "IMR", 2),
  linea("\\quad IC 95\\,\\% bootstrap", vapply(bs, ic, "", v = "IMR")), "\\midrule",
  linea("$\\hat\\rho$", vapply(ms, function(m) fmt(m$rho, 2), "")),
  linea("$R^2$ de $\\hat\\lambda$ sobre los controles", vapply(ms, function(m) fmt(m$r2_imr, 2), "")),
  linea("Observaciones (total)", vapply(ms, function(m) ent(m$n), "")), linea("Observaciones (bajo programa)", vapply(ms, function(m) ent(m$n1), "")),
  linea("Países", vapply(ms, function(m) ent(m$G), "")), "\\bottomrule\\end{tabular}"), "resultados/tablas/heckit.tex")

i <- function(m, v, d) fmt(m$b[[v]], d)
num("repN", ent(h0$n)); num("repBA", i(h0,"BA2",4)); num("repIMR", i(h0,"IMR",2)); num("repIMRse", fmt(h0$se[["IMR"]],2)); num("repIMRp", fmt(h0$p[["IMR"]],2)); num("repIMRpy", fmt(h0$se_python[["IMR"]],2))
num("repMCO", fmt(coef(m1)[["BA2"]],4)); num("repRho", fmt(h0$rho,2)); num("repPRdos", fmt(h0$pr2,3)); num("repAUC", fmt(h0$auc,2)); num("repCorBA", fmt(h0$cor_ba2,2))
num("repMLp", fmt(coef(summary(ml))["rho",4],2)); num("repLR", fmt(lr,2)); num("repLRp", fmt(p_lr,3)); num("repR", fmt(unname(r0$estimate),3)); num("repRp", fmt(r0$p.value,3))
num("cortaIMR", i(h1,"IMR",2)); num("cortaIMRp", fmt(h1$p[["IMR"]],3)); num("dpiIMR", i(h2,"IMR",2)); num("dpiIMRp", fmt(h2$p[["IMR"]],2)); num("fullIMR", i(h3,"IMR",1)); num("fullRho", fmt(h3$rho,2)); num("fullRdos", fmt(h3$r2_imr,2))
num("entFullIMR", i(hC,"IMR",1)); num("entFullRho", fmt(hC$rho,2)); num("lagCrecP", fmt(hC$p[["crec_1"]],2))
num("obsPostProbit", ent(sum(usada$year > 2019))); num("obsPostSel", ent(sum(usada$year > 2019 & usada$IMFn == 1))); num("filasPost", ent(sum(e$year > 2019))); num("filasEnt", ent(nrow(e))); num("anioMax", as.character(max(e$year)))
num("pctEnt", fmt(100*mean(e$IMFn),1)); num("pctCorr", fmt(100*mean(n$IMFn),1)); num("nuncaEnt", ent(sum(tapply(usada$IMFn, usada$pais, max) == 0))); num("paisesEnt", ent(n_distinct(usada$pais)))
u2 <- n[complete.cases(n[, c("IMFn","deuda_1","fiscal_1","cc_1","crec_1","elec","crec")]), ]; num("paisesCorr", ent(n_distinct(u2$pais))); num("nuncaCorr", ent(sum(tapply(u2$IMFn, u2$pais, max) == 0)))
cat("MCO entregado: N =", nobs(m0), " deuda p =", summary(m0)$coef["deuda_1", 4], " constante =", coef(m0)[1], "\n")
num("mcoDeudaP", fmt(summary(m0)$coef["deuda_1",4],3)); num("repDeuda", i(h0,"deuda_1",3))
guardar_numeros("resultados/numeros_replica.tex")
print(round(summary(m0)$coef, 4)); print(round(summary(m1)$coef, 4))
