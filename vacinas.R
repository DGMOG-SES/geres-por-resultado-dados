#!/usr/bin/env Rscript
# IND26 (crianças) e IND33 (gestantes): cobertura vacinal por município de PE.
# Fonte: painel de cobertura vacinal do Ministério da Saúde (por residência), aba
# Dados, exportada em .xlsx e colocada na pasta vacinas/. Vale o arquivo mais
# recente de cada tipo, pela data em que foi gerado. O nome do arquivo é livre.
#
# O painel exporta só o percentual. Para somar municípios (GERES e estado) é
# preciso o público-alvo. Ele sai do próprio percentual: 1,0638063806... só pode
# ser 967/909, e as vacinas do mesmo público têm o mesmo denominador. O total de
# PE recalculado é comparado com o total do arquivo; se não bater, nada é publicado.
#
# Saída: dados/vacinas.csv

source("utils.R")

VAC <- list(
  pasta      = "vacinas",
  tolerancia = 0.0005,   # 0,05 ponto percentual
  saida      = file.path(CFG$dir_dados, "vacinas.csv"),
  # Público de outra idade: não entram na conta do denominador comum.
  outro_publico = c("DTP (2° Reforço)", "Febre Amarela (Reforço)", "Varicela - 2° dose", "VSR")
)

# Denominador da menor fração igual a x (frações contínuas).
denominador <- function(x, maximo = 50000) {
  if (is.na(x)) return(NA_real_)
  h <- c(0, 1); k <- c(1, 0); r <- x
  repeat {
    a <- floor(r)
    h <- c(h[2], a * h[2] + h[1]); k <- c(k[2], a * k[2] + k[1])
    if (k[2] > maximo) return(NA_real_)
    if (abs(h[2] / k[2] - x) <= 1e-14 * max(1, x)) return(k[2])
    r <- 1 / (r - a)
  }
}
mdc <- function(a, b) { while (b > 0) { t <- a %% b; a <- b; b <- t }; a }
mmc <- function(v) Reduce(function(a, b) a / mdc(a, b) * b, v[!is.na(v)], 1)

ler_arquivo_ms <- function(arq) {
  xml <- unzip(arq, files = "docProps/core.xml", exdir = tempdir())
  if (!length(xml)) stop(arq, ": arquivo sem data de geração; baixe de novo no painel do Ministério")
  xml <- readChar(xml, file.size(xml), useBytes = TRUE)
  gerado <- sub("(?s).*<dcterms:created[^>]*>(\\d{4}-\\d{2}-\\d{2}).*", "\\1", xml, perl = TRUE)
  if (!grepl("^\\d{4}-\\d{2}-\\d{2}$", gerado)) stop(arq, ": sem data de geração")
  dt <- setDT(suppressMessages(readxl::read_excel(arq, guess_max = 5000)))
  if (!all(c("UF", "Município") %in% names(dt))) stop(arq, ": não é o arquivo por município da aba Dados")
  tipo <- if ("BCG" %in% names(dt)) "IND26" else if ("VSR" %in% names(dt)) "IND33" else stop(arq, ": não achei BCG nem VSR")
  dt <- dt[UF == "PE"]
  list(arquivo = arq, tipo = tipo, gerado = gerado,
       total = dt[`Município` == "Totais"],
       mun = dt[grepl("^\\d{6} - ", `Município`)][, CO_MUNICIPIO := substr(`Município`, 1, 6)])
}

publico_comum <- function(a) {
  cols <- setdiff(names(a$mun)[vapply(a$mun, is.numeric, NA)], VAC$outro_publico)
  m <- vapply(cols, function(cl) vapply(a$mun[[cl]], denominador, 0), numeric(nrow(a$mun)))
  setNames(apply(m, 1, mmc), a$mun$CO_MUNICIPIO)
}

main <- function() {
  arqs <- list.files(VAC$pasta, "\\.xlsx$", full.names = TRUE, ignore.case = TRUE)
  lidos <- lapply(arqs, ler_arquivo_ms)
  mun <- municipios_pe()$CO_MUNICIPIO
  ref <- ler_csv("referencias/vacinas.csv")
  ultimo <- function(tipo) {
    l <- Filter(function(a) a$tipo == tipo, lidos)
    if (!length(l)) stop("Falta o arquivo de ", tipo, " em ", VAC$pasta, "/")
    a <- l[[which.max(as.Date(vapply(l, `[[`, "", "gerado")))]]
    if (!setequal(a$mun$CO_MUNICIPIO, mun)) stop(a$arquivo, ": esperava os 185 municípios de PE")
    log_msg("%s: %s, gerado em %s", tipo, a$arquivo, a$gerado)
    a
  }
  criancas <- ultimo("IND26"); gestantes <- ultimo("IND33")
  base <- publico_comum(criancas)[mun]
  # Gestantes: poucas colunas. O público das crianças ajuda a achar o múltiplo certo.
  g <- publico_comum(gestantes)[mun]
  base33 <- pmax(1, round(base / g)) * g

  out <- rbindlist(lapply(seq_len(nrow(ref)), function(i) {
    r <- ref[i]
    a <- if (r$INDICADOR == "IND26") criancas else gestantes
    if (!r$COLUNA %in% names(a$mun)) stop(a$arquivo, ": falta a coluna ", r$COLUNA)
    cob <- setNames(a$mun[[r$COLUNA]], a$mun$CO_MUNICIPIO)[mun]
    if (anyNA(cob)) stop(a$arquivo, ": ", r$COLUNA, " em branco para algum município")
    pub <- if (r$INDICADOR == "IND26") base else if (r$COLUNA %in% VAC$outro_publico) {
      # VSR tem público próprio, igual ou um pouco menor que o das outras.
      d <- vapply(cob, denominador, 0); pmax(1, floor(base33 / d)) * d
    } else base33
    if (anyNA(pub)) stop(a$arquivo, ": não foi possível achar o público de ", r$COLUNA)
    doses <- cob * pub
    if (any(abs(doses - round(doses)) > 1e-6)) stop(a$arquivo, ": público incompatível em ", r$COLUNA)
    calc <- sum(doses) / sum(pub); oficial <- a$total[[r$COLUNA]]
    log_msg("  %-24s PE %.2f%% (arquivo: %.2f%%), público %.0f", r$VACINA, 100 * calc, 100 * oficial, sum(pub))
    if (abs(calc - oficial) > VAC$tolerancia) stop(a$arquivo, ": o total de PE não bate em ", r$COLUNA)
    data.table(INDICADOR = r$INDICADOR, ORDEM = r$ORDEM, VACINA = r$VACINA, META = r$META, CO_MUNICIPIO = mun,
               DOSES = round(doses), PUBLICO = pub, GERADO_EM = a$gerado)
  }))
  invisible(gravar_csv(out, VAC$saida))
}

if (sys.nframe() == 0L) main()
