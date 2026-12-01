# Indústria italiana, 1861–1985

Este projeto conta, com dados, como a indústria italiana mudou entre 1861 e 1985. Ele reúne três
setores: **alimentos e bebidas**, **têxteis** e **transporte**.

É o trabalho final da disciplina **CE302 – Elementos de Programação para Estatística**, da UFPR, e
tem duas partes:

- **Painel interativo:** um aplicativo feito em R e Shiny, com gráficos, filtros e tabelas;
- **Relatório:** um texto feito em Quarto, com os gráficos do painel, as explicações e os códigos das
  estatísticas.

## A história que contamos

Duas perguntas guiam o projeto:

1. **Como a produção mudou entre 1861 e 1985?**
2. **O que aconteceu durante as duas guerras mundiais?**

O relatório explica primeiro a evolução geral de cada setor. Os efeitos das guerras ficam para o
final, na parte de Análise. Estes são os principais resultados:

- **Alimentos:** foi o setor com o maior índice de crescimento. O açúcar e a cerveja são os destaques;
- **Têxteis:** outras fibras ganharam espaço, e a seda quase desapareceu dos registros;
- **Transporte:** nos anos 1970, havia menos navios lançados do que um século antes, mas eles eram
  muito maiores. O número de automóveis cresceu bastante;
- **Guerras:** na maioria dos itens comparados, a queda foi maior na Segunda Guerra.

## O que tem em cada página do painel

Para trocar de página, clique nos ícones do menu.

| Página | O que você encontra |
|---|---|
| **Panorama** (ícone "Visão Geral") | Os três setores juntos. O Dashboard 1 mostra a evolução; o Dashboard 2 mostra um ano de perto e compara o crescimento |
| **Alimentos** | Totais, mapa de calor, médias por década e ranking dos produtos |
| **Têxtil** | Produção de fio e tecido, tipos de fibra e comparação entre algodão e seda |
| **Transporte** | Navios, trens, automóveis e outros veículos |
| **Análise** | A Primeira Guerra (1914–1919) e a Segunda Guerra (1938–1948) |
| **Integrantes** | Quem fez o projeto |

**Dicas de uso:**

- passe o mouse nos gráficos para ver os valores;
- no Panorama, mude o ano ou clique em ▶ para ver a evolução. Também dá para clicar no gráfico de
  faixas ou no de crescimento;
- em muitos gráficos, clique em um nome da legenda para esconder ou mostrar uma série.

## Como abrir o painel

1. Instale o [R](https://cran.r-project.org/) (versão 4.1 ou mais nova) e o
   [RStudio](https://posit.co/download/rstudio-desktop/). O projeto foi testado no R 4.5.2.
2. Baixe o projeto: no GitHub, clique em **Code → Download ZIP** e extraia a pasta. Mantenha todos os
   arquivos e pastas juntos.
3. No console do R, instale os pacotes. Isso só precisa ser feito uma vez:

   ```r
   install.packages(c("shiny", "bslib", "tidyverse", "DT", "plotly"))
   ```

4. Abra o arquivo `app.R` no RStudio e clique em **Run App**.

Os dados já estão no projeto. Sem internet, o painel funciona, mas pode aparecer com outra fonte de
letra.

> **Importante:** use o botão **Run App**, e não **Source**. O Shiny carrega sozinho os arquivos da
> pasta `R/`.

## Como abrir o relatório

O arquivo do relatório é `Relatório em quarto - template/relatorio_ce302.qmd`. Para gerar o HTML:

1. Siga os passos 1 a 3 de [Como abrir o painel](#como-abrir-o-painel).
2. Instale também estes pacotes:

   ```r
   install.packages(c("knitr", "rmarkdown"))
   ```

3. Abra o arquivo `.qmd` no RStudio, com internet. O RStudio já costuma vir com o Quarto; se não
   vier, instale pelo [site do Quarto](https://quarto.org/docs/get-started/).
4. Clique em **Render** e escolha **HTML**.
5. Abra o arquivo `relatorio_ce302.html`, criado na mesma pasta, no Chrome ou no Edge.

Não tire o relatório da pasta dele, porque ele usa os arquivos das pastas `R/`, `dados/`, `analise/`
e `www/`.

**PDF:** como os gráficos são interativos, use o HTML. Se precisar de PDF, abra o HTML no navegador,
aperte **Ctrl+P**, escolha **Salvar como PDF** e confira as páginas.

### Como ler os códigos do relatório

| Nome do bloco | O que mostra |
|---|---|
| **Ver código** | Como o gráfico ou a tabela foi feito. Clique para abrir |
| **Código do app** | A conta original, que fica na pasta `R/` |
| **Código da estatística** | A conta feita no relatório. O texto explica os principais resultados |

## Como o projeto está organizado

```text
c302_trabalho_final/
├── app.R                  junta as páginas e abre o painel
├── R/                     códigos do painel
│   ├── 00_pacotes.R       pacotes usados
│   ├── 01_dados.R         leitura e preparação dos dados
│   ├── 02_tema.R          cores e estilo dos gráficos
│   ├── 03_layout.R        menu e estrutura das páginas
│   ├── 10_panorama.R      página Panorama
│   ├── 20_alimentos.R     página Alimentos
│   ├── 21_textil.R        página Têxtil
│   ├── 22_transporte.R    página Transporte
│   ├── 30_analise.R       página Análise (guerras)
│   └── 40_integrantes.R   página Integrantes
├── www/                   visual do painel (CSS) e funcionamento do menu
├── dados/                 dados dos três setores
├── analise/               dados e documentos sobre as guerras
└── Relatório em quarto - template/
    ├── relatorio_ce302.qmd   texto e códigos do relatório
    └── referencias.bib       referências
```

**Por onde começar a ler o código?** Comece por `app.R`, que mostra a ordem das páginas. Depois,
abra na pasta `R/` o arquivo da página que você quer entender.

As pastas `alimentos/`, `Têxtil/` e `app_transportes/` guardam versões separadas de cada setor. A
pasta `Gganimate/` guarda imagens de uma animação. **O painel e o relatório final não precisam
dessas quatro pastas.** A pasta `analise/` tem o seu próprio [README](analise/README.md).

## Os dados

Os dados são do **ISTAT**, o instituto oficial de estatística da Itália, e foram publicados pelo
projeto
[TidyTuesday, em 05/05/2026](https://github.com/rfordatascience/tidytuesday/tree/main/data/2026/2026-05-05).

| Arquivo | Conteúdo | Anos |
|---|---|---|
| `dados/food_beverages.csv` | Alimentos e bebidas | 1871–1985 |
| `dados/textiles.csv` | Fios, tecidos e seda | 1863–1985 |
| `dados/transport.csv` | Navios, trens, automóveis e outros veículos | 1861–1985 |
| `analise/dados/guerra_1914_1919.csv` | Dados usados na página da Primeira Guerra | 1914–1919 |
| `analise/dados/guerra_1938_1948.csv` | Dados usados na página da Segunda Guerra | 1938–1948 |

Os arquivos das guerras foram preparados a partir de uma planilha do grupo. O
[README da análise](analise/README.md) explica essa preparação.

## Cuidados ao interpretar

- **Os produtos têm períodos diferentes.** Nem todos têm dados em todos os anos. Não ter registro não
  significa não ter produzido.
- **As toneladas do Panorama são aproximadas.** Quintais, hectolitros e litros de álcool foram
  convertidos. No transporte, só entra a tonelagem bruta dos navios, que mede o tamanho, e não o peso.
- **Nem tudo é produção.** Os dados dos trens mostram quantos veículos a ferrovia italiana possuía.
  Para os automóveis, a fonte informa apenas a quantidade.
- **Cuidado com mudanças bruscas nos gráficos.** Nos têxteis, os saltos de 1921 e 1934 no Panorama
  vêm, em boa parte, de novos registros. Nos anos 1980, parte da queda dos alimentos vem de séries
  que terminam, mas o açúcar também caiu.
- **O que é o índice?** Ele compara cada valor com uma referência igual a 100. Assim, 120 significa
  20% acima, e 80, 20% abaixo. A referência muda conforme o gráfico: pode ser um ano, o início da
  série ou a média do período.
- **Os dados mostram o que mudou, mas não provam o motivo.**

## Quem fez

Eduardo Lemos Sa, Emmanuelle Maia Peclat, Emily Yatanabe, Kelly Huang e Shirley Espejo.

Departamento de Estatística, UFPR.

O uso de inteligência artificial no trabalho está descrito no fim do relatório.
