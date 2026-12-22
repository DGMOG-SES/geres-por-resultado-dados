#!/usr/bin/env Rscript
# ------------------------------------------------------------------------------
# Agravos de notificação (SINAN), por município de PE e mês.
#
#   IND27_NUM  sífilis congênita, exceto casos descartados (residência, notificação)
#   IND27_DEN  sífilis em gestante (residência, notificação)
#   IND30_NUM  contatos examinados de casos novos de hanseníase (residência, diagnóstico)
#   IND30_DEN  contatos registrados desses casos
#   IND31_NUM  contatos examinados de casos novos de tuberculose pulmonar com
#              confirmação laboratorial (residência, diagnóstico)
#   IND31_DEN  contatos registrados desses casos
#   IND32_NUM  notificações de violência com raça/cor válida (município e data de notificação)
#   IND32_DEN  notificações de violência
#
# Usa o arquivo final do ano; enquanto não existe, o preliminar. Os arquivos são
# nacionais; só os registros de PE entram na contagem.
# Meses finais ainda incompletos levam aviso em OBSERVACAO (ver marcar_incompletos).
# Saída: dados/sinan.csv. Uso: Rscript sinan.R [--reprocessar-tudo]
# ------------------------------------------------------------------------------

source("utils.R")

SINAN <- list(
  ano_inicio = 2022L,
  final  = "SINAN/DADOS/FINAIS/",
  prelim = "SINAN/DADOS/PRELIM/",
  partes   = file.path(CFG$dir_dados, "partes", "sinan"),
  controle = file.path(CFG$dir_dados, "controle", "sinan.csv"),
  saida    = file.path(CFG$dir_dados, "sinan.csv")
)

mes_sinan <- function(x) substr(gsub("-", "", x), 1, 6)   # aaaa-mm-dd ou aaaammdd
numero <- function(x) { n <- suppressWarnings(as.numeric(x)); fifelse(is.na(n), 0, n) }

somar <- function(dt, indicador, valor) {
  dt[, .(COMPETENCIA, CO_MUNICIPIO, V = valor)][, .(INDICADOR = indicador, VALOR = sum(V)),
                                                by = .(COMPETENCIA, CO_MUNICIPIO)]
}

preparar <- function(dt, arquivo, municipio, data, extras) {
  dt <- colunas_texto(dt, c(municipio, data, extras), arquivo)
  dt[, `:=`(CO_MUNICIPIO = substr(get(municipio), 1, 6), COMPETENCIA = mes_sinan(get(data)))]
  dt[startsWith(CO_MUNICIPIO, UF_PE)]
}

AGRAVOS <- list(
  SIFC = list(indicadores = "IND27_NUM", contar = function(dt, arq) {
    # EVO_DIAG_N 5 = descartado
    dt <- preparar(dt, arq, "ID_MN_RESI", "DT_NOTIFIC", "EVO_DIAG_N")[EVO_DIAG_N != "5"]
    somar(dt, "IND27_NUM", rep(1, nrow(dt)))
  }),
  SIFG = list(indicadores = "IND27_DEN", contar = function(dt, arq) {
    dt <- preparar(dt, arq, "ID_MN_RESI", "DT_NOTIFIC", character())
    somar(dt, "IND27_DEN", rep(1, nrow(dt)))
  }),
  HANS = list(indicadores = c("IND30_NUM", "IND30_DEN"), contar = function(dt, arq) {
    # MODOENTR 1 = caso novo; TPALTA_N 8 = erro diagnóstico
    dt <- preparar(dt, arq, "ID_MN_RESI", "DT_DIAG", c("MODOENTR", "TPALTA_N", "CONTREG", "CONTEXAM"))
    dt <- dt[MODOENTR == "1" & TPALTA_N != "8"]
    rbind(somar(dt, "IND30_NUM", numero(dt$CONTEXAM)), somar(dt, "IND30_DEN", numero(dt$CONTREG)))
  }),
  TUBE = list(indicadores = c("IND31_NUM", "IND31_DEN"), contar = function(dt, arq) {
    # Caso novo (inclui não sabe e pós-óbito, regra do MS); forma pulmonar ou
    # pulmonar + extrapulmonar; escarro, cultura ou teste molecular positivo;
    # SITUA_ENCE 6 = mudança de diagnóstico
    dt <- preparar(dt, arq, "ID_MN_RESI", "DT_DIAG",
                   c("TRATAMENTO", "FORMA", "BACILOSC_E", "CULTURA_ES", "TEST_MOLEC", "SITUA_ENCE",
                     "NU_CONTATO", "NU_COMU_EX"))
    dt <- dt[TRATAMENTO %chin% c("1", "4", "6") & FORMA %chin% c("1", "3") & SITUA_ENCE != "6" &
               (BACILOSC_E == "1" | CULTURA_ES == "1" | TEST_MOLEC %chin% c("1", "2"))]
    rbind(somar(dt, "IND31_NUM", numero(dt$NU_COMU_EX)), somar(dt, "IND31_DEN", numero(dt$NU_CONTATO)))
  }),
  VIOL = list(indicadores = c("IND32_NUM", "IND32_DEN"), contar = function(dt, arq) {
    dt <- preparar(dt, arq, "ID_MUNICIP", "DT_NOTIFIC", "CS_RACA")
    rbind(somar(dt, "IND32_NUM", as.numeric(dt$CS_RACA %chin% as.character(1:5))),
          somar(dt, "IND32_DEN", rep(1, nrow(dt))))
  })
)

main <- function() {
  ctrl <- ler_controle(SINAN$controle)
  if ("--reprocessar-tudo" %in% commandArgs(trailingOnly = TRUE)) ctrl <- ctrl[0]
  partes <- list(); falhas <- character()
  for (ag in names(AGRAVOS)) {
    arqs <- escolher_por_ano(sprintf("^%sBR(\\d{2})\\.dbc$", ag), SINAN$final, SINAN$prelim, SINAN$ano_inicio)
    lidas <- list()
    for (i in seq_len(nrow(arqs))) {
      a <- arqs[i]
      destino <- file.path(SINAN$partes, sprintf("%s_%d.csv", ag, a$ano))
      if (!(a$assinatura %chin% ctrl$assinatura && file.exists(destino))) {
        ok <- tryCatch({
          dt <- baixar_ler(a$dir, a$nome)
          p <- AGRAVOS[[ag]]$contar(dt, a$nome)
          log_msg("  %s (%s): %d registros no país; PE: %s", a$nome, a$situacao, nrow(dt),
                  p[, .(v = sum(VALOR)), by = INDICADOR][, paste(INDICADOR, v, collapse = "; ")])
          rm(dt); invisible(gc())
          gravar_csv(p, destino)
          ctrl <- marcar_processado(ctrl, SINAN$controle, a$nome, a$assinatura)
          TRUE
        }, error = function(e) { log_msg("ERRO em %s: %s", a$nome, conditionMessage(e)); FALSE })
        if (!ok) { falhas <- c(falhas, a$nome); next }
      }
      lidas[[length(lidas) + 1L]] <- ler_csv(destino)[, VALOR := as.numeric(VALOR)]
    }
    if (!length(lidas)) next
    # O arquivo é do ano de notificação e o caso conta no mês do diagnóstico, que
    # pode ser do ano anterior: por isso soma todos os arquivos antes de separar.
    dt <- rbindlist(lidas)
    ultimo <- max(arqs$ano)
    dt <- dt[COMPETENCIA >= paste0(SINAN$ano_inicio, "01") & COMPETENCIA <= paste0(ultimo, "12")]
    meses <- CJ(a = SINAN$ano_inicio:ultimo, m = 1:12)[, sprintf("%d%02d", a, m)]
    meses <- meses[meses <= max(dt$COMPETENCIA)]
    out <- completar(dt, meses, AGRAVOS[[ag]]$indicadores)
    out <- marcar_incompletos(out, tail(AGRAVOS[[ag]]$indicadores, 1))
    finais <- arqs[situacao == "FINAL", ano]
    out[, SITUACAO := fifelse(as.integer(substr(COMPETENCIA, 1, 4)) %in% finais, "FINAL", "PRELIMINAR")]
    partes[[ag]] <- out
  }
  out <- rbindlist(partes)
  setorder(out, COMPETENCIA, CO_MUNICIPIO, INDICADOR)
  gravar_csv(out, SINAN$saida)
  print(dcast(out, substr(COMPETENCIA, 1, 4) ~ INDICADOR, value.var = "VALOR", fun.aggregate = sum))
  print(dcast(out[COMPETENCIA >= "202501"], COMPETENCIA ~ INDICADOR, value.var = "VALOR", fun.aggregate = sum))
  if (length(falhas)) { log_msg("Falharam: %s", paste(falhas, collapse = ", ")); quit(status = 1) }
}

if (sys.nframe() == 0L) main()
