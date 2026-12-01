# 05_imc.R: desfecho secundário, IMC medido (módulo W), na subamostra de antropometria (peso V00301).
source(file.path(if (length(commandArgs(TRUE))) commandArgs(TRUE)[1] else ".", "codigo_R", "00_comum.R"))
sink(file.path(SAIDA, "05_imc.txt"), split = TRUE)
a <- subset(b, antropo == 1 & !is.na(peso_antropo) & !is.na(peso_kg) & !is.na(altura_cm) & !is.na(cor))
a$imc <- a$peso_kg / (a$altura_cm / 100)^2; a$obeso <- as.numeric(a$imc >= 30); a$baixo_peso <- as.numeric(a$imc < 18.5)
cat("n com antropometria medida (18+):", nrow(a), "\n")
da <- svydesign(ids = ~upa, strata = ~estrato, weights = ~peso_antropo, data = a, nest = TRUE)
print(svyby(~imc + obeso + baixo_peso, ~perda_cat + protese, da, svymean, na.rm = TRUE, keep.var = FALSE), digits = 3)
print(table(a$perda_cat, a$protese, useNA = "ifany"))
dpa <- subset(da, perda_cat != "0 perdidos")
tab_imc <- NULL
for (s in list(list("Any tooth loss", dpa), list("13-31 lost or edentulous", subset(dpa, perda_cat %in% c("13-31", "edêntulo"))))) {
  d <- s[[2]]; cat("\n[", s[[1]], "] n =", nrow(d$variables), "\n")
  r <- c(n = nrow(d$variables),
    "BMI difference, kg/m2" = fmt(est(svyglm(as.formula(paste("imc ~ protese + perda_cat", M4)), d), expo = FALSE)),
    "PR obesity (BMI >= 30)" = fmt(est(rp_glm(paste("obeso ~ protese + perda_cat", M4), d))),
    "PR underweight (BMI < 18.5)" = fmt(est(rp_glm(paste("baixo_peso ~ protese + perda_cat", M4), d))))
  print(noquote(r)); tab_imc <- rbind(tab_imc, r); rownames(tab_imc)[nrow(tab_imc)] <- s[[1]] }
write.csv(tab_imc, file.path(SAIDA, "tabela_imc.csv"))
cat("\n== Gradiente de perda dentária (todos os adultos com antropometria), M4 ==\n")
m1 <- svyglm(as.formula(paste("imc ~ perda_cat", M4)), da); m2 <- rp_glm(paste("obeso ~ perda_cat", M4), da)
for (t in grep("perda_cat", names(coef(m1)), value = TRUE)) cat(t, "| dif IMC", fmt(est(m1, t, FALSE)), "| RP obesidade", fmt(est(m2, t)), "\n")
cat("\nProteção ajustada também por atividade no lazer: dif IMC", fmt(est(svyglm(as.formula(paste("imc ~ protese + perda_cat + ativo", M4)), dpa), expo = FALSE)), "\n")
sink()
