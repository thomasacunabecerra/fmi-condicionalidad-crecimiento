# OPCIONAL. Baja otra vez las series del WEO. No forma parte de run_all.R: el FMI revisa los
# datos dos veces por año y una descarga nueva cambia los resultados. El CSV del repositorio
# es la descarga del 13/7/2026.
library(jsonlite); library(dplyr)
baja <- function(ind) { v <- fromJSON(paste0("https://www.imf.org/external/datamapper/api/v1/", ind))$values[[ind]]
  bind_rows(lapply(names(v), function(p) tibble(`Country Code` = p, year = as.integer(names(v[[p]])), !!ind := as.numeric(unlist(v[[p]]))))) }
s <- lapply(c("NGDP_RPCH","PCPIPCH","GGXCNL_NGDP","GGXWDG_NGDP","BCA_NGDPD"), baja)
write.csv(Reduce(function(a, b) full_join(a, b, by = c("Country Code","year")), s), "datos/crudos/backbone_macro_weo_nuevo.csv", row.names = FALSE)
