# descritiva.R: estatística descritiva da base analítica (PNS 2019) e gráficos de apoio.
# Uso (a partir da pasta do projeto): Rscript descritiva/descritiva.R
# Entrada: analise/base_analitica.csv   Saída: descritiva/*.csv, descritiva/tabela_descritiva.md, descritiva/graficos/*.png
suppressMessages(library(survey)); options(survey.lonely.psu = "adjust")
BASE <- "."; OUT <- file.path(BASE, "descritiva"); GR <- file.path(OUT, "graficos")
dir.create(GR, recursive = TRUE, showWarnings = FALSE)
b <- read.csv(file.path(BASE, "analise", "base_analitica.csv"), stringsAsFactors = FALSE, na.strings = "")

# ------------------------------------------------------------------ preparo
b$perda_orig <- b$perda_cat
NIV_PERDA <- c("0 perdidos", "1-12 (funcional)", "13-31", "edêntulo")
ROT_PERDA <- c("Nenhum dente\nperdido", "1–12 perdidos", "13–31 perdidos", "Edêntulo")
b$perda_cat <- factor(b$perda_orig, NIV_PERDA, ROT_PERDA)
b$imc <- ifelse(b$antropo == 1 & !is.na(b$peso_kg) & !is.na(b$altura_cm), b$peso_kg / (b$altura_cm / 100)^2, NA)
b$dif_cat <- ifelse(b$dif_comer == 1, "nenhuma", ifelse(b$dif_comer == 2, "leve", "regular_mais"))
b$minuto_pos <- ifelse(b$min_eq > 0, b$min_eq, NA)
an <- subset(b, perda_orig != "0 perdidos" & !is.na(cor))                               # amostra analítica (perda dentária)
ant <- subset(b, !is.na(imc) & !is.na(peso_antropo) & !is.na(cor))                      # subamostra com antropometria
des <- svydesign(ids = ~upa, strata = ~estrato, weights = ~peso, data = b, nest = TRUE)
dp  <- subset(des, perda_orig != "0 perdidos" & !is.na(cor))
cat("Adultos:", nrow(b), "| com perda dentária (analítica):", nrow(an), "| com antropometria:", nrow(ant), "\n")

# ------------------------------------------------------------------ tabela numérica
modo  <- function(x) { x <- x[!is.na(x)]; t <- table(x); as.numeric(names(t)[which.max(t)]) }
wmean <- function(x, w) { i <- !is.na(x); sum(x[i] * w[i]) / sum(w[i]) }
wsd   <- function(x, w) { i <- !is.na(x); m <- wmean(x, w); sqrt(sum(w[i] * (x[i] - m)^2) / sum(w[i])) }
num_row <- function(x, w, rot, grupo) { i <- !is.na(x); q <- quantile(x[i], c(.25, .75), names = FALSE)
  data.frame(Grupo = grupo, Variável = rot, n = sum(i), Ausentes = sum(!i), Média = mean(x[i]), DP = sd(x[i]),
    Mediana = median(x[i]), Moda = modo(x), Mínimo = min(x[i]), Máximo = max(x[i]), P25 = q[1], P75 = q[2],
    `Média pond.` = wmean(x, w), `DP pond.` = wsd(x, w), check.names = FALSE, stringsAsFactors = FALSE) }
G1 <- "Todos os adultos (18+)"; G2 <- "Adultos com perda dentária (amostra analítica)"; G3 <- "Subamostra com antropometria medida"
tn <- rbind(
  num_row(b$idade, b$peso, "Idade (anos)", G1),
  num_row(b$perdidos, b$peso, "Dentes perdidos (0–32)", G1),
  num_row(b$min_eq, b$peso, "Lazer: minutos/semana (vigorosa em dobro)", G1),
  num_row(b$minuto_pos, b$peso, "Lazer: minutos/semana, só quem pratica (>0)", G1),
  num_row(b$n_cronicas, b$peso, "Doenças crônicas autorreferidas (0–13)", G1),
  num_row(an$idade, an$peso, "Idade (anos)", G2),
  num_row(an$perdidos, an$peso, "Dentes perdidos (1–32)", G2),
  num_row(an$min_eq, an$peso, "Lazer: minutos/semana (vigorosa em dobro)", G2),
  num_row(an$minuto_pos, an$peso, "Lazer: minutos/semana, só quem pratica (>0)", G2),
  num_row(an$n_cronicas, an$peso, "Doenças crônicas autorreferidas (0–13)", G2),
  num_row(ant$idade, ant$peso_antropo, "Idade (anos)", G3),
  num_row(ant$peso_kg, ant$peso_antropo, "Peso (kg)", G3),
  num_row(ant$altura_cm, ant$peso_antropo, "Altura (cm)", G3),
  num_row(ant$imc, ant$peso_antropo, "IMC (kg/m²)", G3))
num_cols <- setdiff(names(tn), c("Grupo", "Variável", "n", "Ausentes"))
tn_out <- tn; tn_out[num_cols] <- lapply(tn_out[num_cols], round, 2)
write.csv(tn_out, file.path(OUT, "tabela_numericas.csv"), row.names = FALSE, fileEncoding = "UTF-8")

# ------------------------------------------------------------------ tabela categórica
cat_row <- function(x, w, rot, labs, grupo) { x <- as.character(x); lv <- names(labs)
  n <- sapply(lv, function(l) sum(x == l, na.rm = TRUE)); pw <- sapply(lv, function(l) sum(w[which(x == l)]))
  data.frame(Grupo = grupo, Variável = rot, Categoria = unname(labs), n = as.integer(n),
    `% amostra` = round(100 * n / sum(n), 1), `% ponderado` = round(100 * pw / sum(pw), 1),
    Moda = ifelse(n == max(n), "●", ""), Ausentes = c(sum(is.na(x)), rep(NA, length(lv) - 1)),
    check.names = FALSE, stringsAsFactors = FALSE, row.names = NULL) }
L <- list(
  sexo = c(homem = "Homem", mulher = "Mulher"),
  idade_cat = c("18-39" = "18–39 anos", "40-59" = "40–59 anos", "60+" = "60 anos ou mais"),
  cor = c(branca = "Branca", parda = "Parda", preta = "Preta", outra = "Amarela ou indígena"),
  escolaridade = c(sem_instr = "Sem instrução", fund_inc = "Fundamental incompleto", fund_comp = "Fundamental completo/médio incompleto", medio_mais = "Médio completo ou mais"),
  renda_q = c(Q1 = "Q1 (menor renda)", Q2 = "Q2", Q3 = "Q3", Q4 = "Q4", Q5 = "Q5 (maior renda)"),
  regiao = c(Norte = "Norte", Nordeste = "Nordeste", Sudeste = "Sudeste", Sul = "Sul", "Centro-Oeste" = "Centro-Oeste"),
  urbano = c(urbano = "Urbano", rural = "Rural"),
  ocupado = c(sim = "Ocupado", nao = "Desocupado", fora_ft = "Fora da força de trabalho"),
  fumo = c(nao = "Não fumante", sim = "Fumante atual"),
  dentista = c(ate1a = "Até 1 ano", "1a3a" = "1 a 3 anos", mais3a_nunca = "Mais de 3 anos ou nunca"),
  plano_odonto = c(nao = "Não", sim = "Sim"),
  n_cronicas_cat = c("0" = "Nenhuma", "1" = "Uma", "2+" = "Duas ou mais"),
  dif_cat = c(nenhuma = "Nenhuma", leve = "Leve", regular_mais = "Regular ou maior"),
  ativo = c("1" = "Suficiente (≥150 min/sem)", "0" = "Insuficiente (<150 min/sem)"))
TIT <- c(sexo = "Sexo", idade_cat = "Faixa etária", cor = "Cor ou raça", escolaridade = "Escolaridade", renda_q = "Renda domiciliar per capita (quintis)",
  regiao = "Região", urbano = "Situação do domicílio", ocupado = "Ocupação", fumo = "Tabagismo", dentista = "Última consulta ao dentista",
  plano_odonto = "Plano odontológico", n_cronicas_cat = "Doenças crônicas autorreferidas", dif_cat = "Dificuldade para comer (dentes/prótese)",
  ativo = "Atividade física no lazer")
tc <- do.call(rbind, lapply(names(L), function(k) cat_row(b[[k]], b$peso, TIT[[k]], L[[k]], G1)))
tc <- rbind(tc, cat_row(b$perda_orig, b$peso, "Perda dentária", setNames(c("Nenhum dente perdido", "1–12 perdidos", "13–31 perdidos", "Edêntulo"), NIV_PERDA), G1))
tc <- rbind(tc, cat_row(an$protese, an$peso, "Uso de prótese dentária", c("1" = "Usa prótese", "0" = "Não usa prótese"), G2))
write.csv(tc, file.path(OUT, "tabela_categoricas.csv"), row.names = FALSE, fileEncoding = "UTF-8")

# versão em Markdown
md <- function(df) { f <- function(x) ifelse(is.na(x), "", format(x, trim = TRUE, big.mark = ",", nsmall = 0))
  df[] <- lapply(df, function(c) if (is.numeric(c)) ifelse(is.na(c), "", ifelse(c == round(c) & abs(c) < 1e6, format(c, big.mark = ","), format(round(c, 2), nsmall = 2))) else as.character(c))
  c(paste0("| ", paste(names(df), collapse = " | "), " |"), paste0("|", paste(rep("---", ncol(df)), collapse = "|"), "|"),
    apply(df, 1, function(r) paste0("| ", paste(r, collapse = " | "), " |"))) }
sec <- c("# Estatística descritiva — PNS 2019, saúde bucal e atividade física", "",
  "Média, DP, mediana, moda, mínimo, máximo e quartis (P25, P75) são da amostra, sem ponderar; as duas últimas colunas trazem média e DP ponderados pelo peso amostral da PNS.", "")
for (g in c(G1, G2, G3)) sec <- c(sec, paste("##", g, "— variáveis numéricas"), "", md(tn_out[tn_out$Grupo == g, -1]), "")
sec <- c(sec, "## Variáveis categóricas (moda = categoria mais frequente, marcada com ●)", "")
for (v in unique(tc$Variável)) sec <- c(sec, paste0("**", v, "**"), "", md(tc[tc$Variável == v, c("Categoria", "n", "% amostra", "% ponderado", "Moda", "Ausentes")]), "")
writeLines(sec, file.path(OUT, "tabela_descritiva.md"))

# ------------------------------------------------------------------ gráficos
COR <- c(azul = "#0072B2", laranja = "#E69F00", verde = "#009E73", rosa = "#CC79A7", verm = "#D55E00", celeste = "#56B4E9", cinza = "#999999", amarelo = "#F0E442")
png_ <- function(nome, w, h) png(file.path(GR, nome), width = w, height = h, units = "in", res = 200, type = "quartz", family = "sans")
wp <- function(x, w, labs) { t <- tapply(w, factor(x, names(labs)), sum); t[is.na(t)] <- 0; 100 * t / sum(t) }   # % ponderado
hbar <- function(x, w, labs, titulo, col) { p <- wp(x, w, labs); n <- length(p)
  lab <- sapply(strwrap(unname(labs), 22, simplify = FALSE), paste, collapse = "\n")
  par(mar = c(3, 9.5, 2.2, 3)); bp <- barplot(rev(as.numeric(p)), horiz = TRUE, col = col, border = NA, xlim = c(0, max(p) * 1.25), names.arg = NA, axes = FALSE)
  axis(2, at = bp, labels = rev(lab), las = 1, tick = FALSE, cex.axis = 0.85); axis(1, cex.axis = 0.8)
  text(rev(as.numeric(p)), bp, sprintf("%.1f%%", rev(as.numeric(p))), pos = 4, cex = 0.8); title(titulo, adj = 0, cex.main = 1, font.main = 2) }

# 1. Pirâmide etária
fx <- cut(b$idade, c(17, 24, 29, 34, 39, 44, 49, 54, 59, 64, 69, 74, 79, Inf), labels = c("18–24", "25–29", "30–34", "35–39", "40–44", "45–49", "50–54", "55–59", "60–64", "65–69", "70–74", "75–79", "80 ou mais"))
pm <- 100 * tapply(b$peso[b$sexo == "homem"], fx[b$sexo == "homem"], sum) / sum(b$peso); pf <- 100 * tapply(b$peso[b$sexo == "mulher"], fx[b$sexo == "mulher"], sum) / sum(b$peso)
png_("01_piramide_etaria.png", 8, 6); par(mar = c(4, 5, 3, 1)); mx <- ceiling(max(pm, pf)); nb <- length(pm)
plot(NA, xlim = c(-mx, mx), ylim = c(0, nb), axes = FALSE, xlab = "% da população adulta (ponderado)", ylab = "")
rect(-pm, seq_len(nb) - 0.9, 0, seq_len(nb) - 0.1, col = COR["azul"], border = NA); rect(0, seq_len(nb) - 0.9, pf, seq_len(nb) - 0.1, col = COR["laranja"], border = NA)
axis(1, at = seq(-mx, mx, 2), labels = abs(seq(-mx, mx, 2))); axis(2, at = seq_len(nb) - 0.5, labels = levels(fx), las = 1, tick = FALSE, cex.axis = 0.85)
legend("topright", c("Homens", "Mulheres"), fill = COR[c("azul", "laranja")], border = NA, bty = "n")
title("Distribuição por idade e sexo, adultos 18+ (PNS 2019)", adj = 0, cex.main = 1.05); invisible(dev.off())

# 2. Perfil sociodemográfico (barras horizontais)
png_("02_perfil_sociodemografico.png", 11, 11); par(mfrow = c(3, 2))
for (k in c("escolaridade", "renda_q", "regiao", "cor", "ocupado", "dentista"))
  hbar(b[[k]], b$peso, L[[k]], paste0("(", letters[match(k, c("escolaridade", "renda_q", "regiao", "cor", "ocupado", "dentista"))], ") ", TIT[[k]]), COR["azul"])
invisible(dev.off())

# 3. Pizzas (composições com poucas categorias)
pizza <- function(x, w, labs, titulo, cols) { p <- wp(x, w, labs)
  pie(p, labels = paste0(unname(labs), "\n", sprintf("%.1f%%", p)), col = cols, border = "white", clockwise = TRUE, init.angle = 90, cex = 0.9); title(titulo, cex.main = 1, font.main = 2) }
png_("03_composicao_pizza.png", 10, 8); par(mfrow = c(2, 2), mar = c(1, 2, 3, 2))
pizza(b$sexo, b$peso, L$sexo, "Sexo", COR[c("azul", "laranja")])
pizza(b$urbano, b$peso, L$urbano, "Situação do domicílio", COR[c("verde", "amarelo")])
pizza(b$ativo, b$peso, setNames(c("Suficiente\n(≥150 min/sem)", "Insuficiente\n(<150 min/sem)"), c("1", "0")), "Atividade física no lazer", COR[c("verde", "cinza")])
pizza(an$protese, an$peso, c("1" = "Usa prótese", "0" = "Não usa prótese"), "Uso de prótese (adultos com perda dentária)", COR[c("azul", "verm")])
invisible(dev.off())

# 4. Perda dentária: distribuição, por idade e uso de prótese
png_("04_perda_dentaria.png", 14, 5.2); par(mfrow = c(1, 3), mar = c(5, 4.5, 3, 1))
p <- wp(b$perda_orig, b$peso, setNames(ROT_PERDA, NIV_PERDA)); bp <- barplot(p, names.arg = ROT_PERDA, col = COR["azul"], border = NA, ylim = c(0, max(p) * 1.15), ylab = "% da população adulta (ponderado)", cex.names = 0.85)
text(bp, p, sprintf("%.1f%%", p), pos = 3, cex = 0.9); title("(a) Perda dentária", adj = 0, cex.main = 1, font.main = 2)
tb <- tapply(b$peso, list(b$perda_orig, b$idade_cat), sum)[NIV_PERDA, c("18-39", "40-59", "60+")]; tb <- 100 * sweep(tb, 2, colSums(tb), "/")
bp <- barplot(tb, col = COR[c("celeste", "verde", "laranja", "verm")], border = "white", names.arg = c("18–39", "40–59", "60+"), ylab = "% dentro da faixa etária", xlab = "Faixa etária (anos)", xlim = c(0, 5.4))
legend("right", rev(c("Nenhum perdido", "1–12", "13–31", "Edêntulo")), fill = rev(COR[c("celeste", "verde", "laranja", "verm")]), bty = "n", cex = 0.85)
title("(b) Perda dentária por faixa etária", adj = 0, cex.main = 1, font.main = 2)
pp <- sapply(c("1-12 (funcional)", "13-31", "edêntulo"), function(g) 100 * wmean(an$protese[an$perda_orig == g], an$peso[an$perda_orig == g]))
bp <- barplot(pp, names.arg = c("1–12 perdidos", "13–31 perdidos", "Edêntulo"), col = COR["verm"], border = NA, ylim = c(0, 100), ylab = "% que usa prótese (ponderado)", cex.names = 0.9)
text(bp, pp, sprintf("%.1f%%", pp), pos = 3, cex = 0.9); title("(c) Uso de prótese entre quem perdeu dentes", adj = 0, cex.main = 1, font.main = 2)
invisible(dev.off())

# 5. Histograma de dentes perdidos
png_("05_histograma_dentes_perdidos.png", 9, 5.2); par(mar = c(4.5, 5, 3, 1))
h <- hist(b$perdidos, breaks = seq(-0.5, 32.5, 1), col = COR["azul"], border = "white", main = "", xlab = "Dentes perdidos (0 a 32)", ylab = "Número de adultos (amostra)", las = 1)
abline(v = c(mean(b$perdidos), median(b$perdidos)), col = c(COR["verm"], "black"), lty = c(1, 2), lwd = 2)
legend("top", c(sprintf("Média = %.1f", mean(b$perdidos)), sprintf("Mediana = %.0f", median(b$perdidos))), col = c(COR["verm"], "black"), lty = c(1, 2), lwd = 2, bty = "n")
title("Distribuição do número de dentes perdidos (n = 88.531)", adj = 0, cex.main = 1.05); invisible(dev.off())

# 6. Dispersão: idade × dentes perdidos
set.seed(2019); s <- b[sample(nrow(b), 12000), ]
png_("06_dispersao_idade_dentes_perdidos.png", 8.5, 6); par(mar = c(4.5, 5, 3, 1))
plot(jitter(s$idade, 1), jitter(s$perdidos, 1.2), pch = 16, cex = 0.5, col = adjustcolor(COR["azul"], 0.12), xlab = "Idade (anos)", ylab = "Dentes perdidos", las = 1)
ia <- sort(unique(b$idade)); mw <- sapply(ia, function(a) wmean(b$perdidos[b$idade == a], b$peso[b$idade == a]))
lines(lowess(ia, mw, f = 0.2), col = COR["verm"], lwd = 3)
legend("topleft", c("12.000 adultos sorteados", "Média ponderada por idade (suavizada)"), pch = c(16, NA), lty = c(NA, 1), lwd = c(NA, 3), col = c(COR["azul"], COR["verm"]), bty = "n", pt.cex = c(1, 1))
title("Dentes perdidos aumentam com a idade", adj = 0, cex.main = 1.05); invisible(dev.off())

# 7. Caixas: dentes perdidos por escolaridade; idade por categoria de perda
png_("07_boxplots.png", 12, 5.5); par(mfrow = c(1, 2), mar = c(5, 4.5, 3, 1))
esc <- factor(b$escolaridade, names(L$escolaridade), c("Sem\ninstrução", "Fund.\nincompleto", "Fund. compl./\nmédio incompl.", "Médio compl.\nou mais"))
boxplot(b$perdidos ~ esc, col = COR["celeste"], border = "grey25", las = 1, xlab = "", ylab = "Dentes perdidos", cex.axis = 0.85, outline = FALSE)
title("(a) Dentes perdidos por escolaridade", adj = 0, cex.main = 1, font.main = 2)
boxplot(b$idade ~ b$perda_cat, col = COR["laranja"], border = "grey25", las = 1, xlab = "", ylab = "Idade (anos)", cex.axis = 0.85, outline = FALSE)
title("(b) Idade por categoria de perda dentária", adj = 0, cex.main = 1, font.main = 2); invisible(dev.off())

# 8. Atividade física no lazer
png_("08_atividade_fisica_lazer.png", 11, 5.2); par(mfrow = c(1, 2), mar = c(5, 4.5, 3, 1))
cl <- cut(b$min_eq, c(-1, 0, 149, Inf), labels = c("Nenhuma", "1–149 min", "≥150 min"))
p <- 100 * tapply(b$peso, cl, sum) / sum(b$peso); bp <- barplot(p, col = COR[c("cinza", "amarelo", "verde")], border = NA, ylim = c(0, 100), ylab = "% da população adulta (ponderado)", xlab = "Minutos/semana de atividade no lazer")
text(bp, p, sprintf("%.1f%%", p), pos = 3); title("(a) Nível de atividade no lazer", adj = 0, cex.main = 1, font.main = 2)
mp <- b$min_eq[b$min_eq > 0]; hist(pmin(mp, 1200), breaks = seq(0, 1200, 30), col = COR["azul"], border = "white", main = "", xlab = "Minutos/semana (somente quem pratica; truncado em 1.200)", ylab = "Número de adultos", las = 1)
abline(v = 150, col = COR["verm"], lwd = 2, lty = 2); text(330, par("usr")[4] * 0.92, "← limiar de 150 min/sem", adj = 0, col = COR["verm"], cex = 0.9)
title(sprintf("(b) Entre quem pratica (n = %s)", format(length(mp), big.mark = ".")), adj = 0, cex.main = 1, font.main = 2); invisible(dev.off())

# 9. Atividade suficiente por perda × prótese (resultado principal, com IC95%)
r <- svyby(~ativo, ~perda_orig + protese, dp, svymean, na.rm = TRUE); ci <- confint(r) * 100; r$p <- 100 * r$ativo
g3 <- c("1-12 (funcional)", "13-31", "edêntulo"); M <- sapply(0:1, function(pr) sapply(g3, function(g) r$p[r$perda_orig == g & r$protese == pr]))
LI <- sapply(0:1, function(pr) sapply(g3, function(g) ci[r$perda_orig == g & r$protese == pr, 1])); LS <- sapply(0:1, function(pr) sapply(g3, function(g) ci[r$perda_orig == g & r$protese == pr, 2]))
png_("09_atividade_por_perda_protese.png", 8.5, 5.5); par(mar = c(4.5, 5, 3, 1))
bp <- barplot(t(M), beside = TRUE, col = c("#BBBBBB", COR["azul"]), border = NA, ylim = c(0, max(LS) * 1.4), names.arg = c("1–12 perdidos", "13–31 perdidos", "Edêntulo"), ylab = "% com ≥150 min/semana de lazer", las = 1)
arrows(bp, t(LI), bp, t(LS), angle = 90, code = 3, length = 0.04); text(bp, t(LS), sprintf("%.1f%%", t(M)), pos = 3, cex = 0.85)
legend("topleft", c("Sem prótese", "Com prótese"), fill = c("#BBBBBB", COR["azul"]), border = NA, bty = "n")
title("Atividade suficiente no lazer, segundo perda dentária e prótese (média ponderada, IC95%)", adj = 0, cex.main = 0.95); invisible(dev.off())

# 10. IMC e relação altura × peso (subamostra com antropometria)
png_("10_antropometria_imc.png", 12, 5.5); par(mfrow = c(1, 2), mar = c(4.5, 4.5, 3, 1))
hist(ant$imc[ant$imc < 50], breaks = seq(10, 50, 1), col = COR["verde"], border = "white", main = "", xlab = "IMC (kg/m²)", ylab = "Número de adultos", las = 1)
abline(v = c(18.5, 25, 30), lty = 2, lwd = 2, col = "grey30"); text(c(18.5, 25, 30), par("usr")[4] * 0.97, c("18,5", "25", "30"), pos = 4, cex = 0.85)
title(sprintf("(a) IMC medido (n = %s; média %.1f)", format(nrow(ant), big.mark = "."), mean(ant$imc)), adj = 0, cex.main = 1, font.main = 2)
plot(ant$altura_cm, ant$peso_kg, pch = 16, cex = 0.55, col = adjustcolor(ifelse(ant$sexo == "homem", COR["azul"], COR["laranja"]), 0.35), xlab = "Altura (cm)", ylab = "Peso (kg)", las = 1)
legend("topleft", c("Homens", "Mulheres"), pch = 16, col = COR[c("azul", "laranja")], bty = "n"); title("(b) Altura × peso, por sexo", adj = 0, cex.main = 1, font.main = 2); invisible(dev.off())

# 11. Doenças crônicas e dificuldade para comer segundo a idade / perda dentária
png_("11_cronicas_e_dificuldade_para_comer.png", 12, 5.2); par(mfrow = c(1, 2), mar = c(5, 4.5, 3, 1))
mc <- sapply(c("18-39", "40-59", "60+"), function(a) wmean(b$n_cronicas[b$idade_cat == a], b$peso[b$idade_cat == a]))
bp <- barplot(mc, names.arg = c("18–39", "40–59", "60+"), col = COR["rosa"], border = NA, ylim = c(0, max(mc) * 1.2), xlab = "Faixa etária (anos)", ylab = "Média de doenças crônicas (ponderada)")
text(bp, mc, sprintf("%.2f", mc), pos = 3); title("(a) Doenças crônicas por faixa etária", adj = 0, cex.main = 1, font.main = 2)
dd <- sapply(c("1-12 (funcional)", "13-31", "edêntulo"), function(g) 100 * wmean(as.numeric(an$dif_comer[an$perda_orig == g] >= 3), an$peso[an$perda_orig == g]))
bp <- barplot(dd, names.arg = c("1–12 perdidos", "13–31 perdidos", "Edêntulo"), col = COR["verm"], border = NA, ylim = c(0, max(dd) * 1.2), ylab = "% com dificuldade regular ou maior (ponderado)")
text(bp, dd, sprintf("%.1f%%", dd), pos = 3); title("(b) Dificuldade para comer por perda dentária", adj = 0, cex.main = 1, font.main = 2); invisible(dev.off())
cat("Pronto:", length(list.files(GR)), "gráficos em", GR, "\n")
