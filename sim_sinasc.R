#!/usr/bin/env Rscript
# ------------------------------------------------------------------------------
# Nascimentos (SINASC) e óbitos (SIM), por município de residência em PE e mês
# do evento. Usa o arquivo final do ano; enquanto não existe, o preliminar.
#
#   IND14_NUM              nascidos vivos de mães com 7 ou mais consultas de pré-natal
#   IND14_DEN e IND24_DEN  nascidos vivos
#   IND24_NUM e IND34_DEN  óbitos não fetais de menores de 1 ano
#   IND25_DEN              óbitos maternos
#
# Meses finais ainda incompletos levam aviso em OBSERVACAO (ver marcar_incompletos).
# Saída: dados/sinasc_sim.csv. Uso: Rscript sim_sinasc.R [--reprocessar-tudo]
# ------------------------------------------------------------------------------

source("utils.R")

VITAIS <- list(
  ano_inicio = 2022L,
  fontes = list(
    SINASC = list(padrao = "^DNPE(20\\d{2})\\.dbc$", final = "SINASC/1996_/Dados/DNRES/",
                  prelim = "SINASC/PRELIM/DNRES/"),
    SIM    = list(padrao = "^DOPE(20\\d{2})\\.dbc$", final = "SIM/CID10/DORES/",
                  prelim = "SIM/PRELIM/DORES/")
  ),
  partes   = file.path(CFG$dir_dados, "partes", "vitais"),
  controle = file.path(CFG$dir_dados, "controle", "vitais.csv"),
  saida    = file.path(CFG$dir_dados, "sinasc_sim.csv")
)

# ddmmaaaa -> aaaamm
mes_evento <- function(x) paste0(substr(x, 5, 8), substr(x, 3, 4))

contar_sinasc <- function(dt, arquivo) {
  dt <- colunas_texto(dt, c("CODMUNRES", "DTNASC", "CONSULTAS"), arquivo)
  dt <- dt[, .(COMPETENCIA = mes_evento(DTNASC), CO_MUNICIPIO = substr(CODMUNRES, 1, 6), CONSULTAS)]
  rbind(
    dt[, .(INDICADOR = c("IND14_DEN", "IND24_DEN"), VALOR = .N), by = .(COMPETENCIA, CO_MUNICIPIO)],
    dt[CONSULTAS == "4", .(INDICADOR = "IND14_NUM", VALOR = .N), by = .(COMPETENCIA, CO_MUNICIPIO)]
  )
}

# IDADE: 1º dígito = unidade (0 minutos, 1 horas, 2 dias, 3 meses, 4 anos, 5 = 100+).
menor_1_ano <- function(idade) grepl("^[0-3]\\d{2}$", idade) & idade != "000" | idade == "400"

# Óbito materno conforme as notas técnicas do SIM/DATASUS: capítulo O exceto O96
# e O97; A34, F53 e M83.0 salvo se ocorridos após 42 dias; B20-B24, D39.2 e E23.0
# somente com gravidez ou puerpério de até 42 dias informado.
eh_materno <- function(cid, gravidez, puerperio) {
  ate42 <- gravidez == "1" | puerperio == "1"
  (grepl("^O", cid) & !grepl("^O9[67]", cid)) |
    (grepl("^(A34|F53|M830)", cid) & puerperio != "2") |
    (grepl("^(B2[0-4]|D392|E230)", cid) & ate42)
}

contar_sim <- function(dt, arquivo) {
  dt <- colunas_texto(dt, c("TIPOBITO", "DTOBITO", "IDADE", "SEXO", "CODMUNRES", "CAUSABAS",
                            "OBITOGRAV", "OBITOPUERP"), arquivo)
  dt <- dt[TIPOBITO != "1"]
  dt[, `:=`(COMPETENCIA = mes_evento(DTOBITO), CO_MUNICIPIO = substr(CODMUNRES, 1, 6))]
  rbind(
    dt[menor_1_ano(IDADE), .(INDICADOR = c("IND24_NUM", "IND34_DEN"), VALOR = .N), by = .(COMPETENCIA, CO_MUNICIPIO)],
    dt[SEXO %chin% c("2", "F") & eh_materno(CAUSABAS, OBITOGRAV, OBITOPUERP),
       .(INDICADOR = "IND25_DEN", VALOR = .N), by = .(COMPETENCIA, CO_MUNICIPIO)]
  )
}

main <- function() {
  ctrl <- ler_controle(VITAIS$controle)
  if ("--reprocessar-tudo" %in% commandArgs(trailingOnly = TRUE)) ctrl <- ctrl[0]
  partes <- list(); falhas <- character()
  for (f in names(VITAIS$fontes)) {
    da_fonte <- list()
    cfg <- VITAIS$fontes[[f]]
    arqs <- escolher_por_ano(cfg$padrao, cfg$final, cfg$prelim, VITAIS$ano_inicio)
    for (i in seq_len(nrow(arqs))) {
      a <- arqs[i]
      destino <- file.path(VITAIS$partes, sprintf("%s_%d.csv", f, a$ano))
      if (!(a$assinatura %chin% ctrl$assinatura && file.exists(destino))) {
        ok <- tryCatch({
          dt <- baixar_ler(a$dir, a$nome)
          p <- if (f == "SIM") contar_sim(dt, a$nome) else contar_sinasc(dt, a$nome)
          p <- p[substr(COMPETENCIA, 1, 4) == as.character(a$ano)]
          log_msg("  %s (%s): %d registros; %s", a$nome, a$situacao, nrow(dt),
                  p[, .(v = sum(VALOR)), by = INDICADOR][, paste(INDICADOR, v, collapse = "; ")])
          gravar_csv(p, destino)
          ctrl <- marcar_processado(ctrl, VITAIS$controle, a$nome, a$assinatura)
          TRUE
        }, error = function(e) { log_msg("ERRO em %s: %s", a$nome, conditionMessage(e)); FALSE })
        if (!ok) { falhas <- c(falhas, a$nome); next }
      }
      p <- ler_csv(destino)[, VALOR := as.numeric(VALOR)]
      inds <- if (f == "SIM") c("IND24_NUM", "IND25_DEN", "IND34_DEN") else c("IND14_DEN", "IND14_NUM", "IND24_DEN")
      # Em ano preliminar, só até o último mês com registros.
      meses <- sprintf("%d%02d", a$ano, seq_len(as.integer(substr(max(p$COMPETENCIA), 5, 6))))
      da_fonte[[length(da_fonte) + 1L]] <- completar(p, meses, inds)[, SITUACAO := a$situacao]
    }
    if (length(da_fonte)) {
      partes[[f]] <- marcar_incompletos(rbindlist(da_fonte), if (f == "SIM") "IND24_NUM" else "IND14_DEN")
    }
  }
  out <- rbindlist(partes)
  setorder(out, COMPETENCIA, CO_MUNICIPIO, INDICADOR)
  gravar_csv(out, VITAIS$saida)
  print(dcast(out, substr(COMPETENCIA, 1, 4) + SITUACAO ~ INDICADOR, value.var = "VALOR", fun.aggregate = sum))
  print(dcast(out[COMPETENCIA >= "202501"], COMPETENCIA ~ INDICADOR, value.var = "VALOR", fun.aggregate = sum))
  if (length(falhas)) { log_msg("Falharam: %s", paste(falhas, collapse = ", ")); quit(status = 1) }
}

if (sys.nframe() == 0L) main()
