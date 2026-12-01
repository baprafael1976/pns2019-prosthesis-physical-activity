# 02_teste_vai_nao_vai.R: tabela bruta ponderada (sem ajuste) de atividade suficiente no lazer
# por perda dentária e uso de prótese, rodada antes de qualquer modelagem.
source(file.path(if (length(commandArgs(TRUE))) commandArgs(TRUE)[1] else ".", "codigo_R", "00_comum.R"))
sink(file.path(SAIDA, "02_teste_vai_nao_vai.txt"), split = TRUE)
cat("Adultos 18+:", nrow(b), "| % ativo no lazer (ponderado):", round(100 * coef(svymean(~ativo, des, na.rm = TRUE)), 1), "\n\n")
print(round(100 * prop.table(svytable(~perda_cat, des)), 1))
t1 <- svyby(~ativo, ~perda_cat, des, svymean, na.rm = TRUE); t1$n <- as.vector(table(b$perda_cat)); print(t1)
t2 <- svyby(~ativo, ~perda_cat + protese, dp, svymean, na.rm = TRUE); print(t2)
for (f in c("18-39", "40-59", "60+")) { cat("\n[", f, "]\n"); print(svyby(~ativo, ~perda_cat + protese, subset(dp, idade_cat == f), svymean, na.rm = TRUE)) }
sink()
