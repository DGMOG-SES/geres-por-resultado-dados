# Utilitários comuns: log, gravação atômica, tentativas de rede, leitura do FTP
# e dos arquivos .dbc do DATASUS.

suppressPackageStartupMessages({
  library(data.table)
  library(curl)
})

CFG <- list(
  dir_dados  = Sys.getenv("GERES_DIR_DADOS", "dados"),
  tentativas = 4
)

log_msg <- function(...) {
  cat(format(Sys.time(), "[%Y-%m-%d %H:%M:%S] "), sprintf(...), "\n", sep = "")
}

# Grava em arquivo temporário e renomeia, para nunca deixar arquivo pela metade.
gravar_atomico <- function(escrever, destino) {
  tmp <- paste0(destino, ".tmp")
  escrever(tmp)
  if (file.exists(destino)) file.remove(destino)
  file.rename(tmp, destino)
}

com_tentativas <- function(f, descricao) {
  for (i in seq_len(CFG$tentativas)) {
    res <- tryCatch(f(), error = function(e) e)
    if (!inherits(res, "error")) return(res)
    log_msg("Falha em %s (tentativa %d/%d): %s",
            descricao, i, CFG$tentativas, conditionMessage(res))
    if (i < CFG$tentativas) Sys.sleep(2^i * 5)
  }
  stop("Desisti de ", descricao, " após ", CFG$tentativas, " tentativas")
}

novo_handle <- function() {
  new_handle(connecttimeout = 60, low_speed_limit = 1000, low_speed_time = 180,
             ftp_use_epsv = FALSE)
}

# ---- FTP -----------------------------------------------------------------------

# Interpreta a listagem do FTP. Aceita o formato MS-DOS (usado pelo DATASUS:
# "10-25-24  02:15PM  123456 PAPE2409.dbc") e o formato Unix ("-rw-r--r-- ...").
interpretar_listagem <- function(linhas) {
  linhas <- trimws(linhas[nzchar(trimws(linhas))])
  if (!length(linhas)) return(data.table(nome = character(), tamanho = numeric(), data = character()))
  partes <- strsplit(linhas, "\\s+")
  rbindlist(lapply(partes, function(p) {
    if (grepl("^\\d{2}-\\d{2}-\\d{2,4}$", p[1]) && length(p) >= 4) {
      data.table(nome = paste(p[4:length(p)], collapse = " "),
                 tamanho = suppressWarnings(as.numeric(p[3])),
                 data = paste(p[1], p[2]))
    } else if (length(p) >= 9) {
      data.table(nome = paste(p[9:length(p)], collapse = " "),
                 tamanho = suppressWarnings(as.numeric(p[5])),
                 data = paste(p[6], p[7], p[8]))
    } else {
      NULL
    }
  }))
}


ler_arquivo <- function(caminho) {
  if (grepl("\\.dbc$", caminho, ignore.case = TRUE)) {
    if (requireNamespace("read.dbc", quietly = TRUE)) {
      df <- read.dbc::read.dbc(caminho, as.is = TRUE)
    } else {
      # Alternativa: descompacta com o pyreaddbc (pip install pyreaddbc).
      dbf <- sub("\\.dbc$", ".dbf", caminho, ignore.case = TRUE)
      on.exit(unlink(dbf))
      status <- system2("python3", c("-c", shQuote(sprintf(
        "from pyreaddbc import dbc2dbf; dbc2dbf('%s', '%s')", caminho, dbf))))
      if (status != 0 || !file.exists(dbf)) {
        stop("Não foi possível ler .dbc: instale read.dbc (instalar_pacotes.R) ou pyreaddbc")
      }
      df <- foreign::read.dbf(dbf, as.is = TRUE)
    }
  } else {
    df <- foreign::read.dbf(caminho, as.is = TRUE)
  }
  setDT(df)
}

# ---- Rotina ------------------------------------------------------------------

UF_PE <- "26"

# Lista de um diretório do FTP: nome, tamanho, data e assinatura (muda quando o
# DATASUS republica o arquivo).
listar_ftp <- function(url) {
  res <- com_tentativas(function() curl_fetch_memory(url, handle = novo_handle()), paste("listar", url))
  lst <- interpretar_listagem(strsplit(rawToChar(res$content), "\r?\n")[[1]])
  if (!nrow(lst)) stop("Listagem vazia em ", url)
  lst[, assinatura := paste(nome, tamanho, data, sep = "|")]
  lst[]
}

baixar_ler <- function(url, nome) {
  destino <- file.path(tempdir(), nome)
  on.exit(unlink(destino))
  com_tentativas(function() curl_download(paste0(url, nome), destino, handle = novo_handle(), quiet = TRUE),
                 paste("baixar", nome))
  dt <- ler_arquivo(destino)
  setnames(dt, toupper(names(dt)))
  dt
}

# Seleciona colunas como texto sem espaços; para se faltar alguma.
colunas_texto <- function(dt, cols, arquivo) {
  falta <- setdiff(cols, names(dt))
  if (length(falta)) stop(arquivo, ": faltam as colunas ", paste(falta, collapse = ", "))
  out <- dt[, cols, with = FALSE]
  for (cl in cols) {
    v <- trimws(as.character(out[[cl]])); v[is.na(v)] <- ""
    set(out, j = cl, value = v)
  }
  out
}

municipios_pe <- function() {
  m <- fread("referencias/municipios_pe.csv", colClasses = "character", encoding = "UTF-8")
  stopifnot(nrow(m) == 185L, !anyDuplicated(m$CO_MUNICIPIO))
  m
}

ler_csv <- function(arq) fread(arq, sep = ";", colClasses = "character", encoding = "UTF-8")

# CSV no padrão dos painéis: ';', UTF-8 com BOM.
gravar_csv <- function(dt, destino) {
  dir.create(dirname(destino), recursive = TRUE, showWarnings = FALSE)
  gravar_atomico(function(f) fwrite(dt, f, sep = ";", bom = TRUE, quote = FALSE), destino)
}

ler_controle <- function(arq) {
  if (file.exists(arq)) return(ler_csv(arq))
  data.table(nome = character(), assinatura = character(), processado_em = character())
}

marcar_processado <- function(ctrl, arq, nome_, assinatura_) {
  ctrl <- rbind(ctrl[nome != nome_],
                data.table(nome = nome_, assinatura = assinatura_,
                           processado_em = format(Sys.time(), "%Y-%m-%d %H:%M")))
  setorder(ctrl, nome)
  gravar_csv(ctrl, arq)
  ctrl
}

# Formato final: uma linha por competência, município e indicador, com 0 onde
# não houve registro. Valores de municípios fora da lista de PE são descartados
# e informados no log (ex.: 260000 = município ignorado).
completar <- function(dt, competencias, indicadores) {
  mun <- municipios_pe()$CO_MUNICIPIO
  fora <- dt[!CO_MUNICIPIO %chin% mun]
  if (nrow(fora)) log_msg("Fora da lista de municípios (não publicado): %s registros, códigos %s",
                          sum(fora$VALOR), paste(head(unique(fora$CO_MUNICIPIO), 5), collapse = ", "))
  grade <- CJ(COMPETENCIA = competencias, CO_MUNICIPIO = mun, INDICADOR = indicadores)
  tot <- dt[, .(VALOR = sum(as.numeric(VALOR))), by = .(COMPETENCIA, CO_MUNICIPIO, INDICADOR)]
  out <- tot[grade, on = .(COMPETENCIA, CO_MUNICIPIO, INDICADOR)]
  out[is.na(VALOR), VALOR := 0]
  setcolorder(out, c("COMPETENCIA", "CO_MUNICIPIO", "INDICADOR", "VALOR"))
  setorder(out, COMPETENCIA, CO_MUNICIPIO, INDICADOR)
  out[]
}
