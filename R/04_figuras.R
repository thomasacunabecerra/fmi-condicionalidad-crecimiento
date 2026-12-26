source("R/00_funciones.R")
AZ <- "#1F4E79"; NA_ <- "#C55A11"; GR <- "grey45"
theme_set(theme_minimal(base_size = 10, base_family = "sans") + theme(panel.grid.minor = element_blank(), plot.title = element_blank(), legend.position = "top", axis.title = element_text(size = 9)))
co <- function(x) format(x, decimal.mark = ",", trim = TRUE); g <- function(n, p, h) ggsave(file.path("resultados/figuras", n), p, width = 6.3, height = h, device = cairo_pdf)
e <- read.csv("datos/entregado/panel_fmi_paisanio.csv", check.names = FALSE) %>% group_by(year) %>% summarise(v = 100 * mean(IMFn))
g("cobertura.pdf", ggplot(e, aes(year, v)) + annotate("rect", xmin = 2019.5, xmax = 2031.5, ymin = 0, ymax = 45, fill = NA_, alpha = .12) +
  geom_col(aes(fill = year > 2019), width = .8, show.legend = FALSE) + scale_fill_manual(values = c(AZ, NA_)) +
  annotate("text", x = 2025.5, y = 40, label = "Fuera de la cobertura\nde IMF Monitor", size = 3, colour = NA_) + labs(x = NULL, y = "% de países bajo programa"), 2.7)
z <- readRDS("datos/procesados/estimacion.rds"); r <- z$rob; r$esp <- gsub("\\\\,", " ", gsub("\\\\%", "%", gsub("\\$", "", r$esp))); r$esp <- factor(r$esp, rev(r$esp))
g("robustez.pdf", ggplot(r, aes(b, esp)) + geom_vline(xintercept = 0, colour = GR, linetype = 2) + geom_errorbarh(aes(xmin = lo, xmax = hi), height = .2, colour = AZ) +
  geom_point(colour = AZ, size = 2) + scale_x_continuous(labels = co) + labs(x = "Puntos de crecimiento por condición adicional (IC 95 %)", y = NULL), 3.4)
b <- z$base; m0 <- lm(reformulate(c(z$X, "fy", "fc"), "crec"), b); b$res <- resid(m0) 
b$tr <- cut(b$BA2, c(-1, 0, 10, 20, 30, 40, Inf), labels = c("0", "1–10", "11–20", "21–30", "31–40", "más de 40"))
md <- mco(reformulate(c("tr", z$X, "fy", "fc"), "crec"), b); k <- grep("^tr", names(md$b))
d <- data.frame(tr = factor(levels(b$tr), levels(b$tr)), b = c(0, md$b[k]), se = c(0, md$se[k]), n = as.integer(table(b$tr))); write.csv(d, "resultados/tablas/tramos.csv", row.names = FALSE)
g("tramos.pdf", ggplot(d, aes(tr, b)) + geom_hline(yintercept = 0, colour = GR, linetype = 2) + geom_errorbar(aes(ymin = b - 1.98 * se, ymax = b + 1.98 * se), width = .15, colour = AZ) +
  geom_point(colour = AZ, size = 2.2) + geom_text(aes(label = paste0("n = ", n), y = -1.9), size = 2.9, colour = GR) + scale_y_continuous(labels = co) + labs(x = "Condiciones vinculantes en el año", y = "Diferencia de crecimiento\nrespecto de cero condiciones (p.p.)"), 2.8)
print(d)
