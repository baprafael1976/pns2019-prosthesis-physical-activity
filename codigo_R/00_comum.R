# 00_comum.R: carrega a base analítica, define níveis de referência, o desenho amostral e funções auxiliares.
# Usado por todos os scripts de análise (source("codigo_R/00_comum.R")).
suppressMessages(library(survey)); options(survey.lonely.psu = "adjust")
args <- commandArgs(trailingOnly = TRUE); BASE <- if (length(args)) args[1] else "."
SAIDA <- file.path(BASE, "resultados"); dir.create(SAIDA, showWarnings = FALSE)
b <- read.csv(file.path(BASE, "analise", "base_analitica.csv"), stringsAsFactors = TRUE, na.strings = "")
b$perda_cat <- factor(b$perda_cat, levels = c("0 perdidos", "1-12 (funcional)", "13-31", "edêntulo"))
b$escolaridade <- relevel(b$escolaridade, "medio_mais"); b$renda_q <- relevel(b$renda_q, "Q5")
b$dentista <- relevel(b$dentista, "ate1a"); b$plano_odonto <- relevel(b$plano_odonto, "nao")
b$n_cronicas_cat <- factor(b$n_cronicas_cat)
b$algum_lazer <- as.numeric(b$min_eq > 0)
b$dif_comer_cat <- factor(ifelse(b$dif_comer == 1, "nenhuma", ifelse(b$dif_comer == 2, "leve", "regular_mais")),
                          levels = c("nenhuma", "leve", "regular_mais"))
# Desenho amostral da PNS 2019: conglomerado = UPA, estrato, peso calibrado do morador selecionado
des <- svydesign(ids = ~upa, strata = ~estrato, weights = ~peso, data = b, nest = TRUE)
dp  <- subset(des, perda_cat != "0 perdidos" & !is.na(cor))   # adultos com ao menos um dente perdido
ESTR <- c("1-12 (funcional)", "13-31", "edêntulo")
# Blocos de ajuste
BLOCOS <- list(
  M0 = "",
  M1 = "+ idade + I(idade^2) + sexo + cor + escolaridade + renda_q + regiao + urbano + ocupado",
  M2 = "+ idade + I(idade^2) + sexo + cor + escolaridade + renda_q + regiao + urbano + ocupado + fumo",
  M3 = "+ idade + I(idade^2) + sexo + cor + escolaridade + renda_q + regiao + urbano + ocupado + fumo + dentista + plano_odonto",
  M4 = "+ idade + I(idade^2) + sexo + cor + escolaridade + renda_q + regiao + urbano + ocupado + fumo + dentista + plano_odonto + n_cronicas_cat")
M4 <- BLOCOS$M4
# Estimativa e IC95% de um termo (exponenciado para razões de prevalência)
est <- function(m, termo = "protese", expo = TRUE) { e <- coef(m)[termo]; s <- sqrt(vcov(m)[termo, termo])
  x <- c(e, e - 1.96 * s, e + 1.96 * s); if (expo) exp(x) else unname(x) }
fmt <- function(x) sprintf("%.2f (%.2f; %.2f)", x[1], x[2], x[3])
rp_glm <- function(formula, design) svyglm(as.formula(formula), design, family = quasipoisson())
