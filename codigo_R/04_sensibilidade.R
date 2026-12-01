# 04_sensibilidade.R: desfechos alternativos, dificuldade para comer como mediador,
# restrição a quem não tem doença crônica e a 18-59 anos, E-values.
source(file.path(if (length(commandArgs(TRUE))) commandArgs(TRUE)[1] else ".", "codigo_R", "00_comum.R"))
sink(file.path(SAIDA, "04_sensibilidade.txt"), split = TRUE)
M4_semcron <- sub(" \\+ n_cronicas_cat", "", M4)
roda <- function(y, extra = "", base = M4, d = dp) c(
  geral = fmt(est(rp_glm(paste(y, "~ protese + perda_cat", base, extra), d))),
  sapply(ESTR, function(p) fmt(est(rp_glm(paste(y, "~ protese", base, extra), subset(d, perda_cat == p))))))
tab <- rbind(
  "Principal: >=150 min/sem no lazer"       = roda("ativo"),
  "S1: qualquer atividade no lazer"         = roda("algum_lazer"),
  "S2: minutos/sem (razão de médias)"       = roda("min_eq"),
  "S3: + dificuldade para comer (mediador)" = roda("ativo", "+ dif_comer_cat"),
  "S4: só sem doença crônica"               = roda("ativo", base = M4_semcron, d = subset(dp, n_cronicas == 0)),
  "S5: só 18-59 anos"                       = roda("ativo", d = subset(dp, idade < 60)))
print(noquote(tab)); write.csv(tab, file.path(SAIDA, "tabela3_sensibilidade.csv"))
cat("\nDificuldade regular ou maior para comer (%), por perda × prótese:\n")
print(svyby(~I(as.numeric(dif_comer_cat == "regular_mais")), ~perda_cat + protese, dp, svymean, na.rm = TRUE))
# E-value (VanderWeele & Ding, 2017): RR + sqrt(RR * (RR - 1))
ev <- function(r) r + sqrt(r * (r - 1))
cat("\nE-values (estimativa; limite inferior do IC):\n")
for (k in colnames(tab)) { x <- as.numeric(regmatches(tab[1, k], gregexpr("[0-9.]+", tab[1, k]))[[1]])
  cat(sprintf("%-18s RP %.2f -> E %.2f ; IC inf %.2f -> E %.2f\n", k, x[1], ev(x[1]), x[2], ev(x[2]))) }
sink()
