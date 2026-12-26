# Construye el panel país-año corregido, 1980-2019, desde los archivos crudos.
source("R/00_funciones.R")
AN0 <- 1980; AN1 <- 2019   # cobertura de IMF Monitor. El WEO trae proyecciones hasta 2031.
crudo <- function(f) file.path("datos/crudos", f)

## 1. Programas -> meses de vigencia por año -----------------------------------
prog <- suppressWarnings(read_excel(crudo("IMFMonitor_Programs.xlsx"), sheet = "Dataset"))
mes_num <- c(Jan=1,Feb=2,Mar=3,Apr=4,May=5,Jun=6,Jul=7,Aug=8,Sep=9,Oct=10,Nov=11,Dec=12)
fecha_txt <- function(x) {   # "Sep 25, 2010", sin depender del idioma del sistema
  m <- regmatches(x, regexec("([A-Za-z]{3})\\s*([0-9]{1,2}),\\s*([0-9]{4})", x))
  as.Date(vapply(m, function(z) if (length(z) == 4)
    sprintf("%s-%02d-%02d", z[4], mes_num[[z[2]]], as.integer(z[3])) else NA_character_, ""))
}
prog <- prog %>% transmute(pais = `Country Code`, tipo = `Arrangement Type`,
    ini = as.Date(`Arrangement Date`), dur = suppressWarnings(as.numeric(`Arrangement Duration`)),
    fin = coalesce(fecha_txt(`Arrangement Expiration Date`), ini %m+% months(dur), ini))
stopifnot(!anyNA(prog$fin), all(prog$fin >= prog$ini))
# Facilidades con condicionalidad ex post recurrente. Quedan afuera las de desembolso
# único (CCFF, BSFF, ENDA, EPCA, RCF, RFI, STF...) y las líneas precautorias (FCL, PLL).
CON_COND <- c("SBA","EFF","SAF","ESAF","PRGF","ECF","ESF","SCF")
meses <- prog %>% rowwise() %>%
  reframe(pais, tipo, mes = seq(floor_date(ini, "month"), floor_date(fin, "month"), by = "month")) %>%
  mutate(year = year(mes))
part <- meses %>% group_by(pais, year) %>%
  summarise(IMFm = n_distinct(mes), IMFn = 1L, IMFc = as.integer(any(tipo %in% CON_COND)))

## 2. Condiciones -> conteos ---------------------------------------------------
cond <- suppressWarnings(read_excel(crudo("IMFMonitor_Conditionality_Raw.xlsx"), sheet = "Dataset"))
fuera <- c("Rescheduled","Upgraded","Rescheduled, Upgraded","Withdrawn","Withdrawn, Rescheduled")
ba <- cond %>% filter(!`Condition Implementation Status` %in% fuera) %>%
  mutate(tau = if_else(`Condition Type` %in% c("QPC","IB"), coalesce(as.numeric(`Condition Number Applicable`), 1), 1),
         vinc = `Condition Type` %in% c("QPC","PA","SPC","PC")) %>%
  group_by(pais = `Country Code`, year = `Condition Year`) %>%
  summarise(BA1 = sum(tau), BA2 = sum(tau[vinc]), BA2_dist = sum(vinc),
            cuant = sum(tau[`Condition Type` == "QPC"]), estruc = sum(tau[`Condition Type` %in% c("PA","SPC","PC")]))

## 3. Macro (WEO, descargado el 13/7/2026; ver 01b_descargar_weo.R) -------------
weo <- read.csv(crudo("backbone_macro_weo.csv"), check.names = FALSE) %>%
  rename(pais = `Country Code`, crec = NGDP_RPCH, infl = PCPIPCH, fiscal = GGXCNL_NGDP, deuda = GGXWDG_NGDP, cc = BCA_NGDPD) %>%
  mutate(pais = recode(pais, UVK = "XKX", WBG = "PSE"))
agregados <- c("ADVEC","AFQ","APQ","AS5","AZQ","CAQ","CBQ","CMQ","DA","EAQ","EDE","EEQ","EU","EUQ","EURO","MAE",
  "MECA","MEQ","NAQ","NMQ","OAE","OEMDC","PIQ","SAQ","SEQ","SMQ","SSA","SSQ","WE","WEOWORLD","WEQ","WHQ")
weo <- weo %>% filter(!pais %in% agregados); stopifnot(all(nchar(weo$pais) == 3))
AVANZADAS <- c("AND","AUS","AUT","BEL","CAN","CHE","CYP","CZE","DEU","DNK","ESP","EST","FIN","FRA","GBR","GRC","HKG","HRV",
  "IRL","ISL","ISR","ITA","JPN","KOR","LTU","LUX","LVA","MAC","MLT","NLD","NOR","NZL","PRI","PRT","SGP","SMR","SVK","SVN","SWE","TWN","USA")

## 4. Elecciones (DPI). `ifs` ya es un código de tres letras: se usa directo ----
dpi <- read_excel(crudo("DPI2023.xlsx")) %>%
  transmute(nombre = countryname, year = year(year), leg = na_if(as.numeric(legelec), -999), eje = na_if(as.numeric(exelec), -999),
            pais = recode(ifs, CSK="CZE", ROM="ROU", SSW="SWZ", TMP="TLS", ZAR="COD", YSR="SRB")) %>%
  filter(!nombre %in% c("Turk Cyprus","GDR","Soviet Union","Yemen (AR)","Yemen (PDR)","PRK"),
         !(nombre == "Swaziland" & year >= 2019), !(nombre == "Yugoslavia" & year < 1992)) %>%
  # 1 si hubo alguna; 0 solo si ambas están observadas y son 0; si no, faltante (no cero)
  mutate(elec = case_when(leg == 1 | eje == 1 ~ 1, leg == 0 & eje == 0 ~ 0)) %>% select(pais, year, elec)
stopifnot(!any(duplicated(dpi[c("pais","year")])))

## 5. Unión, rezagos y recorte --------------------------------------------------
panel <- weo %>% left_join(part, by = c("pais","year")) %>% left_join(ba, by = c("pais","year")) %>%
  left_join(dpi, by = c("pais","year")) %>%
  mutate(across(c(IMFm, IMFn, IMFc, BA1, BA2, BA2_dist, cuant, estruc), ~ coalesce(as.numeric(.x), 0)), avanzada = pais %in% AVANZADAS) %>%
  arrange(pais, year) %>% group_by(pais) %>%
  mutate(across(c(crec, infl, fiscal, deuda, cc, BA2, IMFn, elec), ~ if_else(lag(year) == year - 1, lag(.x), NA_real_), .names = "{.col}_1"),
         crec_f1 = if_else(lead(year) == year + 1, lead(crec), NA_real_)) %>% ungroup() %>%
  mutate(crec_f1 = if_else(year + 1 <= AN1, crec_f1, NA_real_)) %>% filter(between(year, AN0, AN1))
stopifnot(!any(duplicated(panel[c("pais","year")])))
write.csv(panel, "datos/procesados/panel_1980_2019.csv", row.names = FALSE)
cat("Panel:", n_distinct(panel$pais), "países,", nrow(panel), "país-año;", round(100 * mean(panel$IMFn), 1), "% bajo programa\n")
