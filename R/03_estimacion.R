# Estimación sobre la muestra corregida. El orden de las columnas se fijó por razones
# económicas (controles -> shocks comunes -> heterogeneidad fija), no por el resultado.
source("R/00_funciones.R")
p <- read.csv("datos/procesados/panel_1980_2019.csv") %>% mutate(fy = factor(year), fc = factor(pais))
q <- filter(p, IMFn == 1); X <- c("deuda_1","fiscal_1","cc_1","crec_1")
f <- function(v, ..., y = "crec") reformulate(c(v, ...), y)
base <- q[complete.cases(q[, c("crec","BA2",X)]), ]; ds <- sd(base$BA2)
cols <- list(mco(f("BA2","deuda_1","fiscal_1"), base), mco(f("BA2",X), base), mco(f("BA2",X,"fy"), base), mco(f("BA2",X,"fc"), base), mco(f("BA2",X,"fy","fc"), base))
writeLines(c("\\begin{tabular}{lccccc}\\toprule"," & (1) & (2) & (3) & (4) & (5) \\\\ \\midrule",
  fila("Condiciones vinculantes", cols, "BA2"), fila("Deuda/PBI$_{t-1}$", cols, "deuda_1"), fila("Resultado fiscal/PBI$_{t-1}$", cols, "fiscal_1"),
  fila("Cuenta corriente/PBI$_{t-1}$", cols, "cc_1"), fila("Crecimiento$_{t-1}$", cols, "crec_1"), "\\midrule",
  linea("Efectos fijos de año", c("No","No","Sí","No","Sí")), linea("Efectos fijos de país", c("No","No","No","Sí","Sí")),
  linea("Observaciones", vapply(cols, function(m) ent(m$n), "")), linea("Países", vapply(cols, function(m) ent(m$G), "")),
  linea("$R^2$", vapply(cols, function(m) fmt(m$r2, 2), "")), "\\bottomrule\\end{tabular}"), "resultados/tablas/mco.tex")

w <- base; a <- quantile(w$crec, c(.01,.99)); w$crec <- pmin(pmax(w$crec, a[1]), a[2])
base$tiene <- as.numeric(base$BA2 > 0)
r <- list(
  c("Base: efectos de país y año", "BA2"), c("Crecimiento recortado al 1\\,\\%", "BA2"), c("Sin facilidades sin condicionalidad ex post", "BA2"),
  c("Controla por meses de programa", "BA2"), c("Solo años con 12 meses de programa", "BA2"), c("Solo años con al menos una condición", "BA2"),
  c("Condiciones de $t-1$", "BA2_1"), c("Crecimiento de $t+1$", "BA2"), c("Placebo: crecimiento de $t-1$", "BA2"), c("Sin controles macro, misma muestra", "BA2"), c("Sin controles macro, muestra ampliada", "BA2"))
M <- list(cols[[5]], mco(f("BA2",X,"fy","fc"), w), mco(f("BA2",X,"fy","fc"), filter(base, IMFc == 1)), mco(f("BA2",X,"IMFm","fy","fc"), base),
  mco(f("BA2",X,"fy","fc"), filter(base, IMFm == 12)), mco(f("BA2",X,"fy","fc"), filter(base, BA2 > 0)),
  mco(f("BA2_1",X,"fy","fc"), filter(p, IMFn_1 == 1)), mco(f("BA2",X,"fy","fc", y = "crec_f1"), q),
  mco(f("BA2",setdiff(X,"crec_1"),"fy","fc", y = "crec_1"), base), mco(f("BA2","fy","fc"), base), mco(f("BA2","fy","fc"), q))
rob <- bind_rows(Map(function(k, m) data.frame(esp = k[1], b = m$b[[k[2]]], se = m$se[[k[2]]], p = m$p[[k[2]]], n = m$n, G = m$G, gl = m$gl), r, M)) %>%
  mutate(lo = b - qt(.975, gl) * se, hi = b + qt(.975, gl) * se)
write.csv(rob, "resultados/tablas/robustez.csv", row.names = FALSE)
writeLines(c("\\begin{tabular}{lccccc}\\toprule","Especificación & Coef. & E.E. & IC 95\\,\\% & Obs. & Países \\\\ \\midrule",
  sprintf("%s & %s%s & %s & [%s; %s] & %s & %s \\\\", rob$esp, fmt(rob$b), est(rob$p), fmt(rob$se), fmt(rob$lo), fmt(rob$hi), ent(rob$n), ent(rob$G)), "\\bottomrule\\end{tabular}"), "resultados/tablas/robustez.tex")

tip <- mco(f(c("cuant","estruc"),X,"fy","fc"), base); marg <- mco(f(c("tiene","BA2"),X,"fy","fc"), base)
dif <- { V <- vcovCL(tip$modelo, base$pais); k <- c("cuant","estruc"); d <- diff(tip$b[k]); unname(2*pt(-abs(d/sqrt(V[k[1],k[1]]+V[k[2],k[2]]-2*V[k[1],k[2]])), tip$gl)) }
S <- IMFn ~ deuda_1 + fiscal_1 + cc_1 + crec_1 + elec
dp <- p[complete.cases(p[, all.vars(S)]), ]; dp9 <- filter(dp, year >= 1990)
pr <- glm(update(S, . ~ . + fy), binomial("probit"), dp9); ct <- coeftest(pr, vcovCL(pr, dp9$pais)); pr0 <- glm(S, binomial("probit"), dp); ct0 <- coeftest(pr0, vcovCL(pr0, dp$pais))
mk <- function(ct, m) list(b = ct[,1], se = ct[,2], p = ct[,4], n = nobs(m), pr2 = 1 - m$deviance/m$null.deviance, auc = auc(fitted(m), m$y))
sp <- list(mk(ct0, pr0), mk(ct, pr))
writeLines(c("\\begin{tabular}{lcc}\\toprule"," & (1) & (2) \\\\ \\midrule", fila("Deuda/PBI$_{t-1}$", sp, "deuda_1"), fila("Resultado fiscal/PBI$_{t-1}$", sp, "fiscal_1"), fila("Cuenta corriente/PBI$_{t-1}$", sp, "cc_1"),
  fila("Crecimiento$_{t-1}$", sp, "crec_1"), fila("Año electoral", sp, "elec"), "\\midrule", linea("Efectos fijos de año", c("No","Sí")), linea("Observaciones", vapply(sp, function(m) ent(m$n), "")),
  linea("Pseudo-$R^2$", vapply(sp, function(m) fmt(m$pr2, 3), "")), linea("AUC", vapply(sp, function(m) fmt(m$auc, 2), "")), "\\bottomrule\\end{tabular}"), "resultados/tablas/probit.tex")
# Tabla del informe: nuestro modelo (mismas ecuaciones de julio) sobre los datos corregidos.
# MCO y Heckit usan las mismas filas; en Heckit los errores salen de remuestrear países.
O <- crec ~ BA2 + deuda_1 + fiscal_1
dh <- p[complete.cases(p[, unique(c(all.vars(S), all.vars(O)))]), ]
hk <- heckit2(S, O, dh); bk <- boot_heckit(S, O, dh, claves = names(hk$b))
hk$se <- setNames(bk$se, names(hk$b)); hk$p <- 2 * pnorm(-abs(hk$b / hk$se))
mc <- mco(O, filter(dh, IMFn == 1)); tr <- list(mc, hk, cols[[5]])
writeLines(c("\\begin{tabular}{lccc}\\toprule", " & MCO & Heckit & MCO con efectos \\\\", " & & (dos etapas) & de país y año \\\\ \\midrule",
  fila("BA2 (condiciones vinculantes)", tr, "BA2"), fila("Deuda/PBI$_{t-1}$", tr, "deuda_1"), fila("Resultado fiscal$_{t-1}$", tr, "fiscal_1"),
  fila("Cuenta corriente$_{t-1}$", tr, "cc_1"), fila("Crecimiento$_{t-1}$", tr, "crec_1"), fila("Razón inversa de Mills ($\\hat\\lambda$)", tr, "IMR"), "\\midrule",
  linea("Observaciones bajo programa", c(ent(mc$n), ent(hk$n1), ent(cols[[5]]$n))), linea("Países", c(ent(mc$G), ent(n_distinct(dh$pais[dh$IMFn == 1])), ent(cols[[5]]$G))), "\\bottomrule\\end{tabular}"), "resultados/tablas/resultados.tex")
s1 <- sp[1]
writeLines(c("\\begin{tabular}{lc}\\toprule", "Variable & Coeficiente \\\\ \\midrule", fila("Deuda/PBI$_{t-1}$", s1, "deuda_1"), fila("Resultado fiscal$_{t-1}$", s1, "fiscal_1"),
  fila("Cuenta corriente$_{t-1}$", s1, "cc_1"), fila("Crecimiento$_{t-1}$", s1, "crec_1"), fila("Año electoral", s1, "elec"), "\\midrule",
  linea("Observaciones", ent(s1[[1]]$n)), linea("Países", ent(n_distinct(dp$pais))), "\\bottomrule\\end{tabular}"), "resultados/tablas/seleccion.tex")
num("hkBA", fmt(hk$b[["BA2"]])); num("hkMCO", fmt(mc$b[["BA2"]])); num("hkIMR", fmt(hk$b[["IMR"]],2)); num("hkIMRp", fmt(hk$p[["IMR"]],2))
num("hkLo", fmt(bk$ic[1,"IMR"],1)); num("hkHi", fmt(bk$ic[2,"IMR"],1)); num("hkBAdiez", fmt(10*hk$b[["BA2"]],1)); num("hkN", ent(hk$n)); num("hkNuno", ent(hk$n1))
saveRDS(list(rob = rob, base = base, X = X), "datos/procesados/estimacion.rds")

b5 <- rob[1, ]; g <- function(i, c, d = 3) fmt(rob[[c]][i], d)
num("sdBA", fmt(ds,1)); num("medBA", fmt(mean(base$BA2),1)); num("pobBA", fmt(cols[[1]]$b[["BA2"]],3)); num("anioBA", fmt(cols[[3]]$b[["BA2"]],3)); num("feBA", g(1,"b")); num("feSE", g(1,"se")); num("feP", g(1,"p")); num("feLo", g(1,"lo")); num("feHi", g(1,"hi"))
num("feDiez", fmt(10*b5$b,2)); num("feDiezLo", fmt(10*b5$lo,2)); num("feDiezHi", fmt(10*b5$hi,2)); num("feSD", fmt(ds*b5$b,2)); num("obsBase", ent(b5$n)); num("paisBase", ent(b5$G))
num("posBA", g(6,"b")); num("posP", g(6,"p",2)); num("posN", ent(rob$n[6])); num("lagBA", g(7,"b")); num("lagP", g(7,"p",2)); num("leadP", g(8,"p",2)); num("placBA", g(9,"b")); num("placP", g(9,"p",2)); num("mismaBA", g(10,"b")); num("mismaP", g(10,"p",3)); num("ampBA", g(11,"b")); num("ampP", g(11,"p",2)); num("ampN", ent(rob$n[11])); num("doceP", g(5,"p",2)); num("mesesP", g(4,"p",3))
num("cuantBA", fmt(tip$b[["cuant"]])); num("cuantP", fmt(tip$p[["cuant"]])); num("estrBA", fmt(tip$b[["estruc"]])); num("estrP", fmt(tip$p[["estruc"]],2)); num("tipDifP", fmt(dif,2))
num("margBA", fmt(marg$b[["tiene"]],2)); num("margP", fmt(marg$p[["tiene"]],2)); num("margInt", fmt(marg$b[["BA2"]],3)); num("margIntP", fmt(marg$p[["BA2"]],2))
num("ceros", fmt(100*mean(base$BA2==0),0)); num("nPais", ent(n_distinct(p$pais))); num("nFilas", ent(nrow(p))); num("previoNoventa", ent(sum(base$year < 1990)))
num("elecP", fmt(ct0["elec",4],2)); num("probPR", fmt(sp[[1]]$pr2,3)); num("probAUC", fmt(sp[[1]]$auc,2)); num("probCC", fmt(sp[[1]]$b[["cc_1"]],3))
num("crecCon", fmt(mean(q$crec,na.rm=TRUE),2)); num("crecSin", fmt(mean(p$crec[p$IMFn==0],na.rm=TRUE),2))
guardar_numeros("resultados/numeros_estimacion.tex"); print(rob[, c(1:5)]); print(sapply(sp, `[[`, "auc"))
