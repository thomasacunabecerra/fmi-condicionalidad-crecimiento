# Reproduce todo desde los datos crudos:  Rscript run_all.R
for (s in c("01_panel", "02_replica", "03_estimacion", "04_figuras")) { cat("\n==", s, "\n"); if (system2("Rscript", file.path("R", paste0(s, ".R"))) != 0) stop("Falló ", s) }
if (nzchar(Sys.which("pdflatex"))) {
  # El informe toma tablas, figuras y números de una copia local de resultados/
  dir.create("informe/generado", showWarnings = FALSE)
  file.copy(c(list.files("resultados", "[.]tex$", full.names = TRUE), list.files("resultados/tablas", "[.]tex$", full.names = TRUE), list.files("resultados/figuras", full.names = TRUE)), "informe/generado", overwrite = TRUE)
  setwd("informe")
  for (i in 1:3) if (system2("pdflatex", c("-interaction=nonstopmode", "-halt-on-error", "informe.tex"), stdout = FALSE) != 0) stop("Falló LaTeX")
  unlink(c("informe.aux", "informe.log", "informe.out")); cat("\nInforme: informe/informe.pdf\n") } else cat("\nSin pdflatex: el informe no se recompiló\n")
