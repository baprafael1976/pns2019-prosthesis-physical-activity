# 01_preparar_base.R
# Lê os microdados da PNS 2019 (largura fixa) com as posições do input SAS do IBGE,
# deriva perda dentária, uso de prótese, atividade física no lazer, covariáveis e IMC medido,
# e grava a base analítica de adultos (18+) com entrevista individual.
# Entrada: dados_brutos/PNS_2019.txt e documentacao/dic/input_PNS_2019.txt (ftp.ibge.gov.br/PNS/2019/Microdados)
# Saída:   analise/base_analitica.csv
# Uso: Rscript codigo_R/01_preparar_base.R <pasta do projeto>   (padrão: diretório atual)

args <- commandArgs(trailingOnly = TRUE)
BASE <- if (length(args)) args[1] else "."
arq_dados <- file.path(BASE, "dados_brutos", "PNS_2019.txt")
arq_input <- file.path(BASE, "documentacao", "dic", "input_PNS_2019.txt")

# Posições das variáveis a partir do input SAS ("@00001 V0001 $2.")
inp <- readLines(arq_input, encoding = "latin1", warn = FALSE)
m <- regmatches(inp, regexec("^\\s*@0*([0-9]+)\\s+(\\S+)\\s+\\$?([0-9]+)\\.", inp))
m <- do.call(rbind, m[lengths(m) == 4])
pos <- data.frame(var = m[, 3], ini = as.integer(m[, 2]), tam = as.integer(m[, 4]))

VARS <- c("V0001","V0024","UPA_PNS","V0026","C006","C008","C009","VDD004A","VDF003","VDE002",
  "I00101","J01301","P050","U02302","U02303","U02402","U02403","U02501","U006",
  "P034","P035","P03701","P03702","P036","W001","W00103","W00203","V00291","V00301",
  "Q00201","Q03001","Q060","Q06306","Q068","Q074","Q079","Q084","Q088","Q092","Q11604","Q120","Q124")
stopifnot(all(VARS %in% pos$var))
p <- pos[match(VARS, pos$var), ]

linhas <- readLines(arq_dados, encoding = "latin1")
stopifnot(length(linhas) == 293726)
d <- as.data.frame(lapply(seq_len(nrow(p)), function(i)
  trimws(substring(linhas, p$ini[i], p$ini[i] + p$tam[i] - 1))), col.names = VARS, stringsAsFactors = FALSE)
rm(linhas); invisible(gc())
num <- setdiff(VARS, c("V0024", "UPA_PNS"))
d[num] <- lapply(d[num], function(x) suppressWarnings(as.numeric(x)))

# Adultos com entrevista individual (peso do morador selecionado presente)
d <- d[!is.na(d$V00291) & d$C008 >= 18, ]
cat("Adultos 18+ com entrevista individual:", nrow(d), "\n")

# Perda dentária: por arcada, 1 = nenhum, 2 = alguns (quantidade informada), 3 = todos (16)
perd_arc <- function(st, n) ifelse(st == 1, 0, ifelse(st == 2, ifelse(n <= 16, n, NA), ifelse(st == 3, 16, NA)))
d$perdidos <- perd_arc(d$U02302, d$U02303) + perd_arc(d$U02402, d$U02403)
d$perda_cat <- as.character(cut(d$perdidos, c(-1, 0, 12, 31, 32),
  labels = c("0 perdidos", "1-12 (funcional)", "13-31", "edêntulo")))
d$protese <- ifelse(d$U02501 == 1, 1, ifelse(d$U02501 == 2, 0, NA))

# Atividade física no lazer: minutos/semana; atividades vigorosas (classificação do IBGE) contam em dobro
vig <- c(3, 4, 6, 12, 13, 15)  # corrida, corrida em esteira, ginástica aeróbica, futebol, basquete, tênis
minut <- d$P035 * (ifelse(is.na(d$P03701), 0, d$P03701) * 60 + ifelse(is.na(d$P03702), 0, d$P03702))
minut <- ifelse(d$P034 == 1, minut, 0)
d$min_eq <- ifelse(!is.na(d$P036) & d$P036 %in% vig, 2 * minut, minut)
d$ativo <- ifelse(is.na(d$P034) | d$P034 == 9, NA, as.numeric(d$min_eq >= 150))

# Doenças crônicas (13 diagnósticos autorreferidos do módulo Q)
Q <- c("Q00201","Q03001","Q060","Q06306","Q068","Q074","Q079","Q084","Q088","Q092","Q11604","Q120","Q124")
d$n_cronicas <- rowSums(sapply(d[Q], function(x) !is.na(x) & x == 1))

quintil <- function(x) { r <- rank(x, ties.method = "first", na.last = "keep")
  as.character(cut(r, quantile(r, 0:5/5, na.rm = TRUE), labels = paste0("Q", 1:5), include.lowest = TRUE)) }
rec <- function(x, de, para) para[match(x, de)]

out <- data.frame(
  estrato = d$V0024, upa = d$UPA_PNS, peso = d$V00291,
  ativo = d$ativo, min_eq = d$min_eq,
  perda_cat = d$perda_cat, perdidos = d$perdidos, protese = d$protese,
  dif_comer = ifelse(d$U006 < 9, d$U006, NA),
  idade = d$C008,
  idade_cat = as.character(cut(d$C008, c(17, 39, 59, 200), labels = c("18-39", "40-59", "60+"))),
  sexo = rec(d$C006, 1:2, c("homem", "mulher")),
  cor = rec(d$C009, c(1, 2, 4, 3, 5), c("branca", "preta", "parda", "outra", "outra")),
  escolaridade = as.character(cut(d$VDD004A, c(0, 1, 2, 4, 7), labels = c("sem_instr", "fund_inc", "fund_comp", "medio_mais"))),
  renda_q = quintil(d$VDF003),
  regiao = rec(d$V0001 %/% 10, 1:5, c("Norte", "Nordeste", "Sudeste", "Sul", "Centro-Oeste")),
  urbano = rec(d$V0026, 1:2, c("urbano", "rural")),
  ocupado = ifelse(is.na(d$VDE002), "fora_ft", rec(d$VDE002, 1:2, c("sim", "nao"))),
  fumo = rec(d$P050, 1:3, c("sim", "sim", "nao")),
  dentista = rec(d$J01301, 1:5, c("ate1a", "1a3a", "1a3a", "mais3a_nunca", "mais3a_nunca")),
  plano_odonto = rec(d$I00101, 1:2, c("sim", "nao")),
  n_cronicas = d$n_cronicas,
  n_cronicas_cat = as.character(cut(d$n_cronicas, c(-1, 0, 1, 100), labels = c("0", "1", "2+"))),
  antropo = d$W001, peso_kg = ifelse(d$W00103 < 999, d$W00103, NA), altura_cm = ifelse(d$W00203 < 999, d$W00203, NA),
  peso_antropo = d$V00301, stringsAsFactors = FALSE)
dir.create(file.path(BASE, "analise"), showWarnings = FALSE)
write.csv(out, file.path(BASE, "analise", "base_analitica.csv"), row.names = FALSE, na = "")
cat("Base analítica gravada:", nrow(out), "linhas,", ncol(out), "colunas\n")
