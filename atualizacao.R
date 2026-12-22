# Resumo para o cabeçalho do painel: última competência de cada fonte, último
# mês sem aviso de incompleto e data em que a rotina verificou o DATASUS.
# Saída: dados/atualizacao.csv

source("utils.R")

resumir <- function(arquivo, fontes) {
  dt <- ler_csv(file.path(CFG$dir_dados, arquivo))
  rbindlist(lapply(names(fontes), function(f) {
    x <- dt[INDICADOR == fontes[[f]]]
    completo <- x[!startsWith(OBSERVACAO, "Mês incompleto")]
    data.table(FONTE = f, ULTIMA_COMPETENCIA = max(x$COMPETENCIA),
               ULTIMA_COMPLETA = max(completo$COMPETENCIA))
  }))
}

out <- rbind(
  resumir("sih_icsap.csv", list(SIH = "IND13_NUM")),
  resumir("sinasc_sim.csv", list(SINASC = "IND14_DEN", SIM = "IND24_NUM")),
  resumir("sinan.csv", list(SINAN_SIFILIS = "IND27_DEN", SINAN_HANSENIASE = "IND30_DEN",
                            SINAN_TUBERCULOSE = "IND31_DEN", SINAN_VIOLENCIA = "IND32_DEN"))
)
out[, ATUALIZADO_EM := format(Sys.time(), "%Y-%m-%d", tz = "America/Recife")]
gravar_csv(out, file.path(CFG$dir_dados, "atualizacao.csv"))
print(out)
