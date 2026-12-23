#!/usr/bin/env Rscript
# ------------------------------------------------------------------------------
# IND13 (ICSAP): internações por condições sensíveis à APS, por município de
# residência em PE. Fonte: SIH/SUS, AIH reduzida (RD<UF>aamm.dbc).
#
#   IND13_NUM  AIH com diagnóstico principal na lista da Portaria SAS/MS 221/2008
#              (referencias/icsap_cid10.csv). Fora: AIH de longa permanência
#              (IDENT 5, continuação da mesma internação) e partos.
#
# COMPETENCIA = mês de processamento da AIH (ANO_CMPT/MES_CMPT).
# Inclui residentes de PE internados nos estados vizinhos. Um mês só é publicado
# quando os arquivos de todas essas UFs já foram processados. A coluna OBSERVACAO
# lembra essa regra e informa quantas internações foram fora de PE.
#
# Saída: dados/sih_icsap.csv. Uso: Rscript sih_icsap.R [--reprocessar-tudo]
# ------------------------------------------------------------------------------

source("utils.R")

SIH <- list(
  dir      = "SIHSUS/200801_/Dados/",
  ufs      = c("PE", "AL", "BA", "CE", "PB", "PI"),
  inicio   = "202201",
  minutos  = 200,   # depois disso para; o que faltar fica para a próxima execução
  partes   = file.path(CFG$dir_dados, "partes", "sih"),
  controle = file.path(CFG$dir_dados, "controle", "sih.csv"),
  saida    = file.path(CFG$dir_dados, "sih_icsap.csv")
)

# Procedimentos de parto (normal e cesariano).
PARTOS <- c("0310010012", "0310010039", "0310010047", "0310010055",
            "0411010026", "0411010034", "0411010042")

eh_icsap <- function(cid) {
  lista <- ler_csv("referencias/icsap_cid10.csv")
  stopifnot(nrow(lista) == 19L)
  grepl(paste(lista$PADRAO_CID10, collapse = "|"), toupper(cid))
}

contar_icsap <- function(rd, arquivo) {
  rd <- colunas_texto(rd, c("ANO_CMPT", "MES_CMPT", "MUNIC_RES", "DIAG_PRINC", "PROC_REA", "IDENT"), arquivo)
  n <- nrow(rd)
  rd <- rd[startsWith(MUNIC_RES, UF_PE) & IDENT != "5"]
  base <- nrow(rd)
  rd <- rd[eh_icsap(DIAG_PRINC) & !PROC_REA %chin% PARTOS]
  log_msg("  %s: %d AIH; %d de residentes em PE; %d ICSAP", arquivo, n, base, nrow(rd))
  rd[, .(INDICADOR = "IND13_NUM", VALOR = .N),
     by = .(COMPETENCIA = sprintf("%s%02d", ANO_CMPT, as.integer(MES_CMPT)), CO_MUNICIPIO = MUNIC_RES)]
}

main <- function() {
  inicio <- Sys.time()
  dir.create(SIH$partes, recursive = TRUE, showWarnings = FALSE)
  ftp <- listar_dir(SIH$dir)
  padrao <- sprintf("^RD(%s)(\\d{2})(\\d{2})\\.dbc$", paste(SIH$ufs, collapse = "|"))
  ftp <- ftp[grepl(padrao, nome, ignore.case = TRUE)]
  ftp[, `:=`(uf = toupper(sub(padrao, "\\1", nome, ignore.case = TRUE)),
             mes = sub(padrao, "20\\2\\3", nome, ignore.case = TRUE))]
  ftp <- ftp[mes >= SIH$inicio]
  ctrl <- ler_controle(SIH$controle)
  if ("--reprocessar-tudo" %in% commandArgs(trailingOnly = TRUE)) ctrl <- ctrl[0]
  pend <- ftp[!ctrl, on = .(nome, assinatura)]
  setorder(pend, -mes, uf)
  log_msg("SIH: %d arquivos desde %s, %d a processar", nrow(ftp), SIH$inicio, nrow(pend))

  falhas <- character()
  for (i in seq_len(nrow(pend))) {
    if (difftime(Sys.time(), inicio, units = "mins") > SIH$minutos) {
      log_msg("Tempo esgotado: %d arquivos ficam para a próxima execução", nrow(pend) - i + 1L)
      break
    }
    p <- pend[i]
    ok <- tryCatch({
      parte <- contar_icsap(baixar_ler(SIH$dir, p$nome), p$nome)
      gravar_csv(parte, file.path(SIH$partes, paste0(toupper(sub("\\.dbc$", "", p$nome, ignore.case = TRUE)), ".csv")))
      ctrl <- marcar_processado(ctrl, SIH$controle, p$nome, p$assinatura)
      TRUE
    }, error = function(e) { log_msg("ERRO em %s: %s", p$nome, conditionMessage(e)); FALSE })
    if (!ok) falhas <- c(falhas, p$nome)
  }

  prontos <- ftp[nome %chin% ctrl$nome, .(n = uniqueN(uf)), by = mes][n == length(SIH$ufs), sort(mes)]
  if (length(prontos)) {
    arqs <- list.files(SIH$partes, "\\.csv$", full.names = TRUE)
    dt <- rbindlist(lapply(arqs, function(a) ler_csv(a)[, UF_INTERNACAO := substr(basename(a), 3, 4)]))
    dt[, VALOR := as.numeric(VALOR)]
    out <- completar(dt[COMPETENCIA %chin% prontos], prontos, "IND13_NUM")
    fora <- dt[UF_INTERNACAO != "PE", .(FORA = sum(VALOR)), by = .(COMPETENCIA, CO_MUNICIPIO)]
    out[fora, FORA := i.FORA, on = .(COMPETENCIA, CO_MUNICIPIO)]
    out[is.na(FORA), FORA := 0]
    out[, OBSERVACAO := sprintf("Inclui moradores de PE internados em %s. Neste município e mês: %.0f de %.0f internações.",
                                paste(setdiff(SIH$ufs, "PE"), collapse = ", "), FORA, VALOR)]
    log_msg("Internados fora de PE no último mês: %.0f", out[COMPETENCIA == tail(prontos, 1), sum(FORA)])
    out[, FORA := NULL]
    gravar_csv(out, SIH$saida)
    log_msg("%s: %d meses (%s a %s), %d linhas", SIH$saida, length(prontos), prontos[1], tail(prontos, 1), nrow(out))
    print(out[, .(ICSAP = sum(VALOR)), by = COMPETENCIA])
  }
  if (length(falhas)) { log_msg("Falharam: %s", paste(falhas, collapse = ", ")); quit(status = 1) }
}

if (sys.nframe() == 0L) main()
