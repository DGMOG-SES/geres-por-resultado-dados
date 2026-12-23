# GERES por Resultado: dados abertos do DATASUS e do Ministério da Saúde (Pernambuco)

Números por município de PE para os indicadores do projeto GERES por Resultado,
extraídos de fontes públicas do DATASUS e do Ministério da Saúde pelo GitHub Actions.
O repositório publica só contagens por município e mês, nunca registros individuais.

## Arquivos para o painel e a aplicação (`dados/`)

| Arquivo | Conteúdo |
|---|---|
| `sih_icsap.csv` | Internações por condições sensíveis à APS (indicador 13) |
| `sinasc_sim.csv` | Nascimentos e óbitos (indicadores 14 e 24; denominadores do 25 e do 34) |
| `sinan.csv` | Sífilis, hanseníase, tuberculose e violência (indicadores 27, 30, 31 e 32) |
| `cobertura_aps.csv` | Cobertura da Atenção Primária (indicador 12): capacidade das equipes e população, por mês |
| `vacinas.csv` | Cobertura vacinal de crianças e gestantes (indicadores 26 e 33): doses, público e meta, por vacina |
| `dim_indicador.csv` | Nome, papel (numerador ou denominador) e multiplicador de cada código |
| `dim_municipio.csv` | Município, GERES e região de saúde |
| `dim_populacao.csv` | População por município e ano (estimativa SVSA/Ministério da Saúde, denominador do 13) |
| `atualizacao.csv` | Por fonte: última competência, último mês sem aviso de incompleto e data da última verificação |

Formato: separador `;`, UTF-8 com BOM. Nos arquivos do DATASUS, uma linha por competência, município e
indicador. `COMPETENCIA` é AAAAMM e `CO_MUNICIPIO` tem 6 dígitos. `VALOR` 0 quer dizer
que não houve registro no mês. Em `sinasc_sim.csv` e `sinan.csv`, `SITUACAO` informa se o ano é FINAL ou PRELIMINAR e
`OBSERVACAO` avisa quando o mês está incompleto. Em `sih_icsap.csv`, `OBSERVACAO` informa
quantas internações foram em estados vizinhos.
`dados/partes` e `dados/controle` são de uso interno da rotina.

O indicador se calcula somando numeradores e denominadores do período e dos
municípios escolhidos, e só depois dividindo. Não se deve tirar média de percentuais.

## Critérios

- **12:** consulta pública do Ministério (relatorioaps.saude.gov.br). Cobertura é capacidade
  dividida por população e pode passar de 100%.
- **13:** por mês de processamento da AIH e município de residência, com a lista da
  Portaria SAS/MS 221/2008. Não conta AIH de longa permanência nem partos. Inclui
  residentes de PE internados em AL, BA, CE, PB e PI.
- **26 e 33:** arquivos do painel de cobertura vacinal do Ministério, por residência. O painel
  exporta só percentuais. O público de cada município é deduzido do próprio percentual, e o
  total de PE recalculado é conferido com o do arquivo. Para a VSR, que tem público próprio, o
  público é aproximado (diferença de 0,001 ponto percentual no total do estado).
- **14, 24, 25 e 34:** por mês do evento e município de residência.
- **27:** por mês de notificação e residência, sem os casos descartados.
- **30 e 31:** casos novos por mês de diagnóstico e residência.
- **32:** por mês e município de notificação.
- Os últimos meses do SIM, SINASC e SINAN chegam incompletos ao DATASUS. Quando o total
  do estado é menor que metade da média dos 12 meses anteriores, a coluna `OBSERVACAO`
  traz um aviso. O aviso sai sozinho quando o mês se completa. Dados preliminares sem
  aviso também podem mudar.

## Atualização

### Vacinação

O painel do Ministério não permite baixar os dados automaticamente. Para atualizar, exporte a
aba Dados por município em .xlsx (um arquivo de crianças e um de gestantes) e envie para a pasta
`vacinas/` deste repositório (**Add file**, **Upload files**). A rotina roda sozinha e usa o
arquivo mais recente de cada tipo.

### Demais fontes

Automática, toda segunda-feira de manhã. Só baixa arquivos novos ou republicados. Para rodar
na hora: aba **Actions**, "Atualizar dados do DATASUS", **Run workflow**. A fonte é o
FTP do DATASUS; se ele não responder, é usado o [espelho público do FTP](https://rfsaldanha.github.io/data-projects/s3-datasus-ftp-mirror.html).
