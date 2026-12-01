# Roda o fluxo completo a partir da pasta do projeto: Rscript codigo_R/rodar_tudo.R
for (s in c("01_preparar_base.R","02_teste_vai_nao_vai.R","03_modelos_principais.R","04_sensibilidade.R","05_imc.R","06_tabelas_figura.R","07_graphical_abstract.R")) {
  cat("\n>>>", s, "\n"); stopifnot(system2("Rscript", c(file.path("codigo_R", s), ".")) == 0) }
