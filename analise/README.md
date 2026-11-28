# Pasta de análise — Guerras Mundiais

| Pasta / arquivo | O que é |
|---|---|
| `originais/` | `dados_completos.ods` e `ProducaoIndustrialItaliana.odt`, sem alterações |
| `dados/guerra_1914_1919.csv` | planilha convertida, recorte da 1ª Guerra |
| `dados/guerra_1938_1948.csv` | planilha convertida, recorte da 2ª Guerra |
| `dados/conclusoes.csv` | conclusões da planilha, conferidas com os números (o app não exibe) |
| `dados/reconstrucao_1938_100.csv` | tabela de reconstrução transcrita do documento (o app não exibe) (1948 "~98–100" registrado como 99) |
| `documentos/ProducaoIndustrialItaliana.md` | documento convertido para Markdown |

Observações
- Zeros da planilha que aparecem como `NA` no banco original foram tratados como "sem dado".
- Variações e índices são recalculados pelo app (`R/30_analise.R`).
- O documento traz texto com links que ainda precisam ser conferidos antes de citar no relatório.
- Se a planilha mudar, os CSVs precisam ser gerados de novo.
