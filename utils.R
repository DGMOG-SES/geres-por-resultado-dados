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

com_tentativas <- function(f, descricao, n = CFG$tentativas) {
  for (i in seq_len(n)) {
    res <- tryCatch(f(), error = function(e) e)
    if (!inherits(res, "error")) return(res)
    log_msg("Falha em %s (tentativa %d/%d): %s",
            descricao, i, n, conditionMessage(res))
    if (i < n) Sys.sleep(2^i * 5)
  }
  stop("Desisti de ", descricao, " após ", n, " tentativas")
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
  if (grepl("\\.zip$", caminho, ignore.case = TRUE)) {
    pasta <- tempfile("zip"); on.exit(unlink(pasta, recursive = TRUE))
    lista <- unzip(caminho, list = TRUE)
    lista <- lista[grepl("\\.(dbf|dbc)$", lista$Name, ignore.case = TRUE), ]
    # Alguns zips trazem mais de uma versão do mesmo dado (ex.: POP25.dbf e
    # POP25_2510.dbf): vale a mais recente.
    if (nrow(lista) > 1L) {
      log_msg("%s contém: %s", basename(caminho),
              paste(sprintf("%s (%s, %.0f bytes)", lista$Name, lista$Date, lista$Length), collapse = "; "))
      lista <- lista[order(lista$Date, nchar(lista$Name), decreasing = TRUE), ][1L, ]
      log_msg("Usando %s", lista$Name)
    }
    dentro <- unzip(caminho, files = lista$Name, exdir = pasta)
    if (length(dentro) != 1L) stop(basename(caminho), ": não achei o arquivo de dados dentro do zip")
    return(ler_arquivo(dentro))
  }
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

# Fonte: FTP oficial do DATASUS, que é lento e às vezes não responde. Nesse caso
# usa o espelho público do FTP (cópia diária dos mesmos arquivos, projeto de
# R. Saldanha/Fiocruz: https://rfsaldanha.github.io/data-projects/s3-datasus-ftp-mirror.html).
# GERES_FONTE=espelho ou GERES_FONTE=ftp força uma das duas.
FTP_BASE     <- "ftp://ftp.datasus.gov.br/dissemin/publicos/"
ESPELHO_BASE <- "https://datasus-ftp-mirror.nyc3.digitaloceanspaces.com/"
FONTE <- new.env()
FONTE$listas <- list()

fonte_atual <- function() {
  if (is.null(FONTE$nome)) {
    FONTE$nome <- Sys.getenv("GERES_FONTE")
    if (!nzchar(FONTE$nome)) {
      h <- new_handle(connecttimeout = 30, timeout = 90, ftp_use_epsv = FALSE)
      ok <- tryCatch(length(curl_fetch_memory(paste0(FTP_BASE, "SIM/"), handle = h)$content) > 0,
                     error = function(e) { log_msg("FTP não respondeu: %s", conditionMessage(e)); FALSE })
      FONTE$nome <- if (ok) "ftp" else "espelho"
    }
    log_msg("Fonte dos arquivos: %s", if (FONTE$nome == "ftp") "FTP do DATASUS" else "espelho do FTP")
  }
  FONTE$nome
}

listar_espelho <- function(dir) {
  achar <- function(tag, x) regmatches(x, gregexpr(sprintf("(?<=<%s>)[^<]*", tag), x, perl = TRUE))[[1]]
  out <- list(); token <- NULL
  repeat {
    url <- paste0(ESPELHO_BASE, "?list-type=2&max-keys=1000&prefix=", curl_escape(dir),
                  if (!is.null(token)) paste0("&continuation-token=", curl_escape(token)))
    x <- com_tentativas(function() {
      r <- curl_fetch_memory(url, handle = new_handle(timeout = 120))
      if (r$status_code != 200) stop("HTTP ", r$status_code)
      rawToChar(r$content)
    }, paste("listar espelho", dir))
    out[[length(out) + 1L]] <- data.table(nome = achar("Key", x), tamanho = as.numeric(achar("Size", x)))
    token <- achar("NextContinuationToken", x)
    if (!length(token)) break
  }
  l <- rbindlist(out)
  l[, nome := substring(nome, nchar(dir) + 1L)]
  l[nzchar(nome) & !grepl("/", nome)]
}

# Se o FTP falhar no meio da rotina, passa para o espelho (a menos que
# GERES_FONTE=ftp) e refaz a operação.
com_reserva <- function(f, descricao) {
  if (fonte_atual() == "ftp") {
    res <- tryCatch(com_tentativas(function() f("ftp"), descricao, 2L), error = function(e) e)
    if (!inherits(res, "error")) return(res)
    if (Sys.getenv("GERES_FONTE") == "ftp") stop(res)
    log_msg("Passando para o espelho do FTP")
    FONTE$nome <- "espelho"
  }
  com_tentativas(function() f("espelho"), descricao)
}

# Lista um diretório (ex.: "SIM/CID10/DORES/"), uma vez só por execução. A
# assinatura (nome e tamanho) muda quando o arquivo é republicado e é igual nas
# duas fontes.
listar_dir <- function(dir) {
  if (is.null(FONTE$listas[[dir]])) {
    lst <- com_reserva(function(fonte) {
      l <- if (fonte == "ftp") {
        h <- new_handle(connecttimeout = 30, timeout = 120, ftp_use_epsv = FALSE)
        res <- curl_fetch_memory(paste0(FTP_BASE, dir), handle = h)
        interpretar_listagem(strsplit(rawToChar(res$content), "\r?\n")[[1]])
      } else {
        listar_espelho(dir)
      }
      if (!nrow(l)) stop("listagem vazia")
      l
    }, paste("listar", dir))
    FONTE$listas[[dir]] <- lst[, .(nome, dir = dir, assinatura = sprintf("%s|%.0f", nome, tamanho))]
  }
  copy(FONTE$listas[[dir]])
}

baixar_ler <- function(dir, nome) {
  destino <- file.path(tempdir(), nome)
  on.exit(unlink(destino))
  com_reserva(function(fonte) {
    h <- new_handle(connecttimeout = 30, timeout = 900, low_speed_limit = 1000, low_speed_time = 90,
                    ftp_use_epsv = FALSE)
    curl_download(paste0(if (fonte == "ftp") FTP_BASE else ESPELHO_BASE, dir, nome), destino,
                  handle = h, quiet = TRUE)
  }, paste("baixar", nome))
  dt <- ler_arquivo(destino)
  setnames(dt, toupper(names(dt)))
  dt
}

# Um arquivo por ano: o final, se existir; senão, o preliminar.
# 'padrao' captura o ano com 2 ou 4 dígitos.
escolher_por_ano <- function(padrao, final, prelim, ano_inicio) {
  um <- function(dir, sit) {
    l <- listar_dir(dir)[grepl(padrao, nome, ignore.case = TRUE)]
    l[, `:=`(ano = as.integer(sub(padrao, "\\1", nome, ignore.case = TRUE)), situacao = rep(sit, .N))]
    l[ano < 100L, ano := ano + 2000L]
  }
  l <- rbind(um(final, "FINAL"), um(prelim, "PRELIMINAR"))[ano >= ano_inicio & ano < 2080L]
  setorder(l, ano, situacao)   # FINAL vem antes de PRELIMINAR
  l <- l[!duplicated(ano)]
  l[, assinatura := paste(situacao, assinatura, sep = "|")]
  l[]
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

# Marca os últimos meses ainda incompletos na coluna OBSERVACAO: aqueles em que o
# total do estado no indicador de referência é menor que metade da média dos 12
# meses anteriores. É atraso de notificação, não queda real.
marcar_incompletos <- function(out, referencia) {
  tot <- out[INDICADOR == referencia, .(V = sum(VALOR)), keyby = COMPETENCIA]
  n <- nrow(tot)
  while (n > 12L && tot$V[n] < 0.5 * mean(tot$V[(n - 12L):(n - 1L)])) n <- n - 1L
  out[, OBSERVACAO := ""]
  if (n < nrow(tot)) {
    media <- mean(tot$V[(n - 11L):n])
    inc <- tot[(n + 1L):nrow(tot)]
    inc[, OBS := sprintf(paste("Mês incompleto: o total do estado está em %.0f%% da média dos 12 meses anteriores,",
                               "porque parte dos registros ainda não chegou ao DATASUS.",
                               "O valor deve aumentar. Não comparar com outros meses."), 100 * V / media)]
    out[inc, OBSERVACAO := i.OBS, on = "COMPETENCIA"]
    log_msg("Meses incompletos (%s): %s", referencia, paste(inc$COMPETENCIA, collapse = ", "))
  }
  out[]
}
