#!/usr/bin/env Rscript
# IND12: cobertura da Atenção Primária, por município de PE e mês.
# Fonte: Ministério da Saúde, relatorioaps.saude.gov.br (consulta pública).
#
#   CAPACIDADE  pessoas que as equipes conseguem acompanhar (qtCapacidadeEquipe)
#   POPULACAO   população usada pelo Ministério no cálculo (qtPopulacao)
#
# Cobertura = CAPACIDADE / POPULACAO. Pode passar de 100%.
# Saída: dados/cobertura_aps.csv

source("utils.R")

APS <- list(
  url    = "https://relatorioaps-prd.saude.gov.br/cobertura/aps",
  inicio = "202201",
  minimo = 180L,   # mês com menos municípios que isso ainda não foi todo publicado
  saida  = file.path(CFG$dir_dados, "cobertura_aps.csv")
)

baixar_aps <- function(de, ate) {
  url <- sprintf("%s?unidadeGeografica=MUNICIPIO&coUf=%s&nuCompInicio=%s&nuCompFim=%s", APS$url, UF_PE, de, ate)
  com_tentativas(function() {
    r <- curl_fetch_memory(url, handle = new_handle(connecttimeout = 30, timeout = 300))
    if (r$status_code != 200) stop("HTTP ", r$status_code)
    txt <- rawToChar(r$content); Encoding(txt) <- "UTF-8"
    setDT(jsonlite::fromJSON(txt))
  }, "baixar cobertura da APS")
}

main <- function() {
  dt <- baixar_aps(APS$inicio, format(Sys.Date(), "%Y%m"))
  falta <- setdiff(c("nuComp", "coMunicipioIbge", "qtCapacidadeEquipe", "qtPopulacao", "qtCobertura"), names(dt))
  if (length(falta)) stop("A consulta mudou: faltam ", paste(falta, collapse = ", "))
  out <- dt[, .(COMPETENCIA = paste0(substr(nuComp, 4, 7), substr(nuComp, 1, 2)),
                CO_MUNICIPIO = substr(coMunicipioIbge, 1, 6),
                CAPACIDADE = as.numeric(qtCapacidadeEquipe), POPULACAO = as.numeric(qtPopulacao),
                COBERTURA_MS = as.numeric(qtCobertura))]
  out <- out[CO_MUNICIPIO %chin% municipios_pe()$CO_MUNICIPIO]
  out[, N := .N, by = COMPETENCIA]
  out <- out[N >= APS$minimo]
  if (!nrow(out)) stop("Nenhum mês com os municípios de PE")
  if (anyDuplicated(out, by = c("COMPETENCIA", "CO_MUNICIPIO"))) stop("Município repetido no mesmo mês")
  if (anyNA(out) || any(out$POPULACAO <= 0)) stop("Capacidade ou população em branco")
  # Confere a conta com o percentual publicado pelo Ministério.
  dif <- out[abs(100 * CAPACIDADE / POPULACAO - COBERTURA_MS) > 0.02]
  log_msg("Cobertura da APS: %d meses (%s a %s); %d linhas diferentes do percentual publicado",
          uniqueN(out$COMPETENCIA), min(out$COMPETENCIA), max(out$COMPETENCIA), nrow(dif))
  if (nrow(dif)) print(head(dif))
  if (nrow(dif) > 0.01 * nrow(out)) stop("A conta não bate com o percentual do Ministério")
  setorder(out, COMPETENCIA, CO_MUNICIPIO)
  invisible(gravar_csv(out[, .(COMPETENCIA, CO_MUNICIPIO, CAPACIDADE, POPULACAO)], APS$saida))
}

if (sys.nframe() == 0L) main()
