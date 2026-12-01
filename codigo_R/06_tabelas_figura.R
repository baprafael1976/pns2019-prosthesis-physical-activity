# 06_tabelas_figura.R: tabelas finais em inglês (CSV) e Figura 1 (forest plot das razões de prevalência).
source(file.path(if (length(commandArgs(TRUE))) commandArgs(TRUE)[1] else ".", "codigo_R", "00_comum.R"))
v <- dp$variables

# ---------- Tabela 1: n (% ponderado) por uso de prótese, adultos com perda dentária ----------
rotulos <- list(
  perda_cat = c("1-12 (funcional)" = "1-12 teeth lost", "13-31" = "13-31 teeth lost", "edêntulo" = "Edentulous"),
  idade_cat = c("18-39" = "18-39", "40-59" = "40-59", "60+" = "60 or older"),
  sexo = c(homem = "Men", mulher = "Women"),
  cor = c(branca = "White", parda = "Brown (pardo)", preta = "Black", outra = "Asian or Indigenous"),
  escolaridade = c(sem_instr = "No schooling", fund_inc = "Incomplete primary", fund_comp = "Primary or incomplete secondary", medio_mais = "Secondary or higher"),
  renda_q = c(Q1 = "Q1 (lowest)", Q2 = "Q2", Q3 = "Q3", Q4 = "Q4", Q5 = "Q5 (highest)"),
  regiao = c(Norte = "North", Nordeste = "Northeast", Sudeste = "Southeast", Sul = "South", "Centro-Oeste" = "Centre-West"),
  urbano = c(urbano = "Urban", rural = "Rural"),
  fumo = c(nao = "No", sim = "Yes"),
  dentista = c(ate1a = "Within 1 year", "1a3a" = "1 to 3 years", mais3a_nunca = "More than 3 years or never"),
  plano_odonto = c(nao = "No", sim = "Yes"),
  n_cronicas_cat = c("0" = "None", "1" = "One", "2+" = "Two or more"),
  dif_comer_cat = c(nenhuma = "None", leve = "Mild", regular_mais = "Moderate or worse"))
titulos <- c(perda_cat = "Tooth loss", idade_cat = "Age, years", sexo = "Sex", cor = "Skin colour", escolaridade = "Education",
  renda_q = "Household income per capita, quintile", regiao = "Region", urbano = "Area", fumo = "Current smoking",
  dentista = "Last dental visit", plano_odonto = "Dental insurance", n_cronicas_cat = "Diagnosed chronic conditions",
  dif_comer_cat = "Difficulty eating due to teeth or dentures")
cel <- function(n, p) sprintf("%s (%.1f)", format(n, big.mark = ","), p)
t1 <- data.frame(Characteristic = "Participants, n", Total = format(nrow(v), big.mark = ","),
  `No prosthesis` = format(sum(v$protese == 0), big.mark = ","), `Prosthesis` = format(sum(v$protese == 1), big.mark = ","), check.names = FALSE)
idm <- svyby(~idade, ~protese, dp, svymean); idt <- svymean(~idade, dp)
t1 <- rbind(t1, data.frame(Characteristic = "Age, mean (SE)", Total = sprintf("%.1f (%.2f)", coef(idt), SE(idt)),
  `No prosthesis` = sprintf("%.1f (%.2f)", idm$idade[1], idm$se[1]), Prosthesis = sprintf("%.1f (%.2f)", idm$idade[2], idm$se[2]), check.names = FALSE))
for (k in names(titulos)) {
  t1 <- rbind(t1, data.frame(Characteristic = titulos[k], Total = "", `No prosthesis` = "", Prosthesis = "", check.names = FALSE))
  pt <- 100 * prop.table(svytable(as.formula(paste("~", k)), dp)); pg <- 100 * prop.table(svytable(as.formula(paste("~", k, "+ protese")), dp), 2)
  for (lv in names(rotulos[[k]])) {
    nn <- c(sum(v[[k]] == lv, na.rm = TRUE), sum(v[[k]] == lv & v$protese == 0, na.rm = TRUE), sum(v[[k]] == lv & v$protese == 1, na.rm = TRUE))
    t1 <- rbind(t1, data.frame(Characteristic = paste0("  ", rotulos[[k]][lv]), Total = cel(nn[1], pt[lv]),
      `No prosthesis` = cel(nn[2], pg[lv, "0"]), Prosthesis = cel(nn[3], pg[lv, "1"]), check.names = FALSE)) } }
act <- svyby(~ativo, ~protese, dp, svymean, na.rm = TRUE); actt <- svymean(~ativo, dp, na.rm = TRUE)
t1 <- rbind(t1, data.frame(Characteristic = "Sufficient leisure-time physical activity, % (95% CI)",
  Total = sprintf("%.1f (%.1f-%.1f)", 100 * coef(actt), 100 * confint(actt)[1], 100 * confint(actt)[2]),
  `No prosthesis` = sprintf("%.1f (%.1f-%.1f)", 100 * act$ativo[1], 100 * (act$ativo[1] - 1.96 * act$se[1]), 100 * (act$ativo[1] + 1.96 * act$se[1])),
  Prosthesis = sprintf("%.1f (%.1f-%.1f)", 100 * act$ativo[2], 100 * (act$ativo[2] - 1.96 * act$se[2]), 100 * (act$ativo[2] + 1.96 * act$se[2])), check.names = FALSE))
write.csv(t1, file.path(SAIDA, "Table1_characteristics.csv"), row.names = FALSE)

# ---------- Tabela 2: prevalência e RP por categoria de perda (bruta, M1, M4) ----------
grupos <- list("Any tooth loss" = list(d = dp, f = "+ perda_cat"),
  "1-12 teeth lost" = list(d = subset(dp, perda_cat == "1-12 (funcional)"), f = ""),
  "13-31 teeth lost" = list(d = subset(dp, perda_cat == "13-31"), f = ""),
  "Edentulous" = list(d = subset(dp, perda_cat == "edêntulo"), f = ""))
t2 <- NULL; fig <- NULL
for (g in names(grupos)) { d <- grupos[[g]]$d; f <- grupos[[g]]$f
  pr <- svyby(~ativo, ~protese, d, svymean, na.rm = TRUE); nn <- table(d$variables$protese)
  e <- lapply(c("M0", "M1", "M4"), function(k) est(rp_glm(paste("ativo ~ protese", f, BLOCOS[[k]]), d)))
  t2 <- rbind(t2, data.frame(Group = g, `n without / with prosthesis` = paste(format(nn["0"], big.mark = ","), "/", format(nn["1"], big.mark = ",")),
    `Active, % without prosthesis` = sprintf("%.1f", 100 * pr$ativo[1]), `Active, % with prosthesis` = sprintf("%.1f", 100 * pr$ativo[2]),
    `Crude PR (95% CI)` = fmt(e[[1]]), `PR model 1 (95% CI)` = fmt(e[[2]]), `PR model 2 (95% CI)` = fmt(e[[3]]), check.names = FALSE))
  fig <- rbind(fig, data.frame(rotulo = g, secao = "Tooth loss", rp = e[[3]][1], li = e[[3]][2], ls = e[[3]][3], n0 = nn[["0"]], n1 = nn[["1"]])) }
write.csv(t2, file.path(SAIDA, "Table2_prevalence_ratios.csv"), row.names = FALSE)

# Subgrupos para a figura (M4, todos com perda)
M4_ss <- gsub("\\+ sexo ", "", M4)
sub <- list("18-39 years" = list(subset(dp, idade_cat == "18-39"), M4), "40-59 years" = list(subset(dp, idade_cat == "40-59"), M4),
  "60 years or older" = list(subset(dp, idade_cat == "60+"), M4), "Men" = list(subset(dp, sexo == "homem"), M4_ss), "Women" = list(subset(dp, sexo == "mulher"), M4_ss))
for (g in names(sub)) { d <- sub[[g]][[1]]; e <- est(rp_glm(paste("ativo ~ protese + perda_cat", sub[[g]][[2]]), d)); pr <- svyby(~ativo, ~protese, d, svymean, na.rm = TRUE)
  nn <- table(d$variables$protese)
  fig <- rbind(fig, data.frame(rotulo = g, secao = ifelse(grepl("years", g), "Age", "Sex"), rp = e[1], li = e[2], ls = e[3], n0 = nn[["0"]], n1 = nn[["1"]])) }
write.csv(fig, file.path(SAIDA, "Figure1_data.csv"), row.names = FALSE)

# ---------- Tabela 3: sensibilidade + IMC ----------
s <- read.csv(file.path(SAIDA, "tabela3_sensibilidade.csv"), check.names = FALSE, row.names = 1)
rownames(s) <- c("Main analysis: >=150 min/week", "Any leisure-time activity", "Minutes per week (ratio of means)",
  "Further adjusted for difficulty eating", "Restricted to no chronic condition", "Restricted to 18-59 years")
colnames(s) <- c("Any tooth loss", "1-12 teeth lost", "13-31 teeth lost", "Edentulous")
write.csv(s, file.path(SAIDA, "Table3_sensitivity.csv"))

# ---------- Figura 1 ----------
desenha <- function() {
  par(mar = c(4.5, 0.5, 1, 0.5), family = "sans"); n <- nrow(fig)
  secoes <- unique(fig$secao); y <- numeric(0); yy <- 0; ycab <- numeric(0)
  for (sc in secoes) { yy <- yy + 1; ycab <- c(ycab, yy); for (i in which(fig$secao == sc)) { yy <- yy + 1; y[i] <- yy }; yy <- yy + 0.4 }
  y <- max(yy) + 1 - y; ycab <- max(yy) + 1 - ycab
  xl <- c(0.6, 5); plot(NA, xlim = c(-2.2, 1.9), ylim = c(0.5, max(yy) + 1.2), axes = FALSE, xlab = "", ylab = "")
  lx <- function(x) log(x) / log(5) * 1.4  # escala log comprimida na faixa [0.6, 5]
  abline(v = lx(1), lty = 2, col = "grey50")
  segments(lx(fig$li), y, lx(pmin(fig$ls, 5)), y, lwd = 1.6); points(lx(fig$rp), y, pch = 15, cex = 1.2)
  ticks <- c(0.75, 1, 1.5, 2, 3, 5); axis(1, at = lx(ticks), labels = ticks, cex.axis = 0.85)
  mtext("Prevalence ratio (95% CI), log scale", side = 1, line = 2.6, at = lx(1.6), cex = 0.85)
  text(-2.2, ycab, secoes, adj = 0, font = 2, cex = 0.9); text(-2.1, y, fig$rotulo, adj = 0, cex = 0.85)
  text(-0.75, y, paste(format(fig$n0, big.mark = ","), "/", format(fig$n1, big.mark = ",")), cex = 0.85)
  text(-0.75, max(yy) + 1.1, "n without / with\nprosthesis", cex = 0.75, font = 2)
  text(1.9, y, sprintf("%.2f (%.2f; %.2f)", fig$rp, fig$li, fig$ls), adj = 1, cex = 0.85)
  text(1.9, max(yy) + 1.1, "PR (95% CI)", adj = 1, cex = 0.75, font = 2) }
pdf(file.path(SAIDA, "Figure1_forest.pdf"), width = 8, height = 5); desenha(); invisible(dev.off())
png(file.path(SAIDA, "Figure1_forest.png"), width = 8, height = 5, units = "in", res = 300, type = "quartz"); desenha(); invisible(dev.off())
tiff(file.path(SAIDA, "Figure1_forest.tif"), width = 8, height = 5, units = "in", res = 600, type = "quartz", compression = "lzw"); desenha(); invisible(dev.off())
print(t2); print(fig)
