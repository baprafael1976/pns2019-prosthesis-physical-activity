# 07_graphical_abstract.R: resumo gráfico (obrigatório na CDOE). Paleta acessível a daltônicos (Okabe-Ito).
source(file.path(if (length(commandArgs(TRUE))) commandArgs(TRUE)[1] else ".", "codigo_R", "00_comum.R"))
p <- svyby(~ativo, ~perda_cat + protese, dp, svymean, na.rm = TRUE)
p <- p[order(p$perda_cat, p$protese), ]
t2 <- read.csv(file.path(SAIDA, "Table2_prevalence_ratios.csv"), check.names = FALSE)
pr <- sub(" \\(", "\n(", t2[["PR model 2 (95% CI)"]][2:4])
desenha <- function() {
  par(mar = c(0, 0, 0, 0), family = "sans", bg = "white")
  plot(NA, xlim = c(0, 16), ylim = c(0, 9), axes = FALSE, xlab = "", ylab = "")
  text(8, 8.55, "Dental prosthesis use and leisure-time physical activity in adults with tooth loss", font = 2, cex = 1.15)
  text(8, 8.0, "Brazilian National Health Survey 2019  |  67,911 adults  |  survey-weighted, fully adjusted", cex = 0.85, col = "grey30")
  # painel de barras
  base <- 1.75; esc <- 4.6 / 40
  cols <- c("#BBBBBB", "#0072B2"); grupos <- c("1-12 teeth lost", "13-31 teeth lost", "Edentulous"); x0 <- c(1.3, 4.3, 7.3)
  segments(0.9, base, 10.1, base); for (v in c(10, 20, 30)) { segments(0.9, base + v * esc, 10.1, base + v * esc, col = "grey90"); text(0.75, base + v * esc, paste0(v, "%"), cex = 0.7, adj = 1, col = "grey40") }
  for (i in 1:3) for (j in 1:2) { v <- 100 * p$ativo[(i - 1) * 2 + j]; xl <- x0[i] + (j - 1) * 1.15
    rect(xl, base, xl + 1.05, base + v * esc, col = cols[j], border = NA); text(xl + 0.525, base + v * esc + 0.25, sprintf("%.1f%%", v), cex = 0.8, font = 2) }
  text(x0 + 1.1, base - 0.35, grupos, cex = 0.85)
  text(x0 + 1.1, base - 0.85, paste0("Ratio ", gsub("\n", " ", pr)), cex = 0.72, col = "#0072B2", font = 2)
  text(0.9, 6.55, "Sufficiently active in leisure time (>=150 min/week)", adj = 0, cex = 0.85, font = 2)
  legend(5.6, 7.35, c("No prosthesis", "Prosthesis"), fill = cols, border = NA, bty = "n", horiz = TRUE, cex = 0.85)
  # mensagem
  rect(10.7, 1.4, 15.8, 6.9, col = "#F2F7FB", border = "#0072B2", lwd = 1.5)
  text(13.25, 6.35, "Key findings", font = 2, cex = 1.0, col = "#0072B2")
  msg <- c("Prosthesis users were more\noften physically active", "The association grew with\nthe extent of tooth loss", "Edentulous adults with a\nprosthesis: about twice as active", "Partly in line with less\ndifficulty eating")
  text(10.95, c(5.5, 4.4, 3.3, 2.2), msg, adj = 0, cex = 0.8)
  points(rep(10.85, 4), c(5.65, 4.55, 3.45, 2.35), pch = 16, col = "#0072B2", cex = 0.6)
  text(8, 0.2, "Ratio: prevalence ratio with 95% confidence interval, adjusted for sociodemographic factors, smoking, dental care use and chronic conditions.", cex = 0.62, col = "grey30") }
png(file.path(SAIDA, "Graphical_abstract.png"), width = 10, height = 5.6, units = "in", res = 300, type = "quartz"); desenha(); invisible(dev.off())
tiff(file.path(SAIDA, "Graphical_abstract.tif"), width = 10, height = 5.6, units = "in", res = 300, type = "quartz"); desenha(); invisible(dev.off())
