# População residente por município e ano: estimativa do Ministério da Saúde
# (SVSA), publicada no FTP do DATASUS. É o denominador do indicador 13.
# Saída: dados/dim_populacao.csv

source("utils.R")

POP <- list(
  dir      = "IBGE/POPSVS/",
  padrao   = "^POPSBR(\\d{2,4})\\.(zip|dbf|dbc)$",
  inicio   = 2022L,
  controle = file.path(CFG$dir_dados, "controle", "populacao.csv"),
  saida    = file.path(CFG$dir_dados, "dim_populacao.csv")
)

# Soma sexo e idade. Nomes de coluna variam entre os anos.
somar_populacao <- function(dt, arquivo) {
  achar <- function(opcoes) {
    cl <- intersect(opcoes, names(dt))
    if (!length(cl)) stop(arquivo, ": sem coluna ", opcoes[1], "; tem ", paste(names(dt), collapse = ", "))
    cl[1]
  }
  mun <- achar(c("COD_MUN", "MUNIC_RES", "CODMUN"))
  pop <- achar(c("POP", "POPULACAO"))
  out <- dt[, .(CO_MUNICIPIO = substr(trimws(as.character(get(mun))), 1, 6),
                POPULACAO = as.numeric(as.character(get(pop))))]
  out[, .(POPULACAO = sum(POPULACAO)), by = CO_MUNICIPIO]
}

main <- function() {
  # O espelho do FTP não tem esta pasta. Se só ele responder, vale o arquivo que já existe.
  ftp <- tryCatch(listar_dir(POP$dir), error = function(e) {
    if (!file.exists(POP$saida)) stop(e)
    log_msg("População não verificada hoje, mantido o arquivo atual: %s", conditionMessage(e))
    NULL
  })
  if (is.null(ftp)) return(invisible())
  log_msg("Arquivos em %s: %s", POP$dir, paste(tail(sort(ftp$nome), 8), collapse = ", "))
  ftp <- ftp[grepl(POP$padrao, nome, ignore.case = TRUE)]
  ftp[, ano := as.integer(sub(POP$padrao, "\\1", nome, ignore.case = TRUE))]
  ftp[ano < 100L, ano := ano + 2000L]
  ftp <- ftp[ano >= POP$inicio & ano < 2080L]
  setorder(ftp, ano)
  if (!nrow(ftp)) stop("Nenhum arquivo de população desde ", POP$inicio)

  ctrl <- ler_controle(POP$controle)
  atual <- if (file.exists(POP$saida)) ler_csv(POP$saida) else
    data.table(ANO = character(), CO_MUNICIPIO = character(), POPULACAO = character())
  pend <- ftp[!paste(nome, assinatura) %chin% paste(ctrl$nome, ctrl$assinatura)]
  log_msg("População: %d anos, %d a processar", nrow(ftp), nrow(pend))

  mun <- municipios_pe()$CO_MUNICIPIO
  for (i in seq_len(nrow(pend))) {
    p <- pend[i]
    dt <- somar_populacao(baixar_ler(POP$dir, p$nome), p$nome)[CO_MUNICIPIO %chin% mun]
    if (nrow(dt) != 185L || anyNA(dt$POPULACAO) || any(dt$POPULACAO <= 0)) {
      stop(p$nome, ": esperava população dos 185 municípios, veio ", nrow(dt))
    }
    log_msg("%d: PE com %.0f habitantes", p$ano, sum(dt$POPULACAO))
    novo <- dt[, .(ANO = as.character(p$ano), CO_MUNICIPIO, POPULACAO = sprintf("%.0f", POPULACAO))]
    atual <- rbind(atual[ANO != as.character(p$ano)], novo)
    setorder(atual, ANO, CO_MUNICIPIO)
    gravar_csv(atual, POP$saida)
    ctrl <- marcar_processado(ctrl, POP$controle, p$nome, p$assinatura)
  }
}

if (sys.nframe() == 0L) main()
