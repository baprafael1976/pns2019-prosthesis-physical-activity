# 03_modelos_principais.R: Tabela 1 (descritiva) e razões de prevalência (Poisson com variância do desenho)
# de atividade suficiente no lazer segundo uso de prótese, entre adultos com perda dentária; interações.
source(file.path(if (length(commandArgs(TRUE))) commandArgs(TRUE)[1] else ".", "codigo_R", "00_comum.R"))
sink(file.path(SAIDA, "03_modelos_principais.txt"), split = TRUE)
cat("n analítico (com perda dentária):", nrow(dp$variables), "\n\n== Tabela 1 (% ponderado por uso de prótese) ==\n")
for (v in c("perda_cat","idade_cat","sexo","cor","escolaridade","renda_q","regiao","urbano","ocupado","fumo","dentista","plano_odonto","n_cronicas_cat","dif_comer_cat")) {
  t <- svytable(as.formula(paste("~", v, "+ protese")), dp); print(round(100 * prop.table(t, 2), 1)) }
print(table(dp$variables$protese))
print(svyby(~idade, ~protese, dp, svymean))
print(svyby(~ativo, ~perda_cat + protese, dp, svymean, na.rm = TRUE))

cat("\n== RP da prótese (IC95%) por categoria de perda e bloco de ajuste ==\n")
res <- sapply(names(BLOCOS), function(k) c(
  geral = fmt(est(rp_glm(paste("ativo ~ protese + perda_cat", BLOCOS[[k]]), dp))),
  sapply(ESTR, function(p) fmt(est(rp_glm(paste("ativo ~ protese", BLOCOS[[k]]), subset(dp, perda_cat == p)))))))
print(noquote(res)); write.csv(res, file.path(SAIDA, "tabela2_rp_protese.csv"))

cat("\n== Interações (modelo M4) ==\n")
print(regTermTest(rp_glm(paste("ativo ~ protese * perda_cat", M4), dp), ~protese:perda_cat))
print(regTermTest(rp_glm(paste("ativo ~ protese * idade_cat + perda_cat", M4), dp), ~protese:idade_cat))
for (a in c("18-39","40-59","60+")) cat("RP prótese", a, ":", fmt(est(rp_glm(paste("ativo ~ protese + perda_cat", M4), subset(dp, idade_cat == a)))), "\n")
print(regTermTest(rp_glm(paste("ativo ~ protese * sexo + perda_cat", M4), dp), ~protese:sexo))
M4_ss <- gsub("\\+ sexo ", "", M4)
for (s in c("homem","mulher")) { ds <- subset(dp, sexo == s)
  cat(s, "geral:", fmt(est(rp_glm(paste("ativo ~ protese + perda_cat", M4_ss), ds))))
  for (p in ESTR) cat(" |", p, fmt(est(rp_glm(paste("ativo ~ protese", M4_ss), subset(ds, perda_cat == p)))))
  cat("\n") }
print(table(dp$variables$sexo[dp$variables$perda_cat == "edêntulo"], dp$variables$protese[dp$variables$perda_cat == "edêntulo"]))

cat("\n== Gradiente da perda dentária, todos os adultos (M4) ==\n")
m_g <- rp_glm(paste("ativo ~ perda_cat", M4), subset(des, !is.na(cor)))
for (t in grep("perda_cat", names(coef(m_g)), value = TRUE)) cat(t, fmt(est(m_g, t)), "\n")
sink()
