# A indústria italiana de 1861 a 1985

Trabalho final da disciplina CE302, Elementos de Programação para Estatística, do Departamento de
Estatística da Universidade Federal do Paraná (UFPR).

## Identificação

| Informação | Descrição |
|---|---|
| Nome do grupo | Produção Italiana |
| Nome do banco de dados | Italian industrial production (TidyTuesday, 5 de maio de 2026) |
| Integrantes | Eduardo Lemos Sa, Emmanuelle Maia Peclat, Emily Yatanabe, Kelly Huang e Shirley Espejo |

## Links

Aplicativo Shiny: COLOQUE AQUI O LINK DO APLICATIVO

Vídeo no YouTube: COLOQUE AQUI O LINK DO VÍDEO

## Apresentação

Este trabalho analisa a evolução da indústria italiana entre 1861 e 1985 em três setores: alimentos e
bebidas, têxteis e transporte. O projeto é composto por um painel interativo, desenvolvido em R e
Shiny, e por um relatório em formato de artigo científico, elaborado em Quarto. O relatório apresenta
os métodos, os resultados, sua discussão e os códigos utilizados na análise.

## Objetivos

O trabalho busca responder a duas perguntas:

1. Como a produção industrial italiana mudou entre 1861 e 1985?
2. Como a produção se comportou durante as duas guerras mundiais?

O relatório apresenta primeiro a evolução geral de cada setor. Os efeitos das guerras são discutidos
ao final dos resultados, na seção sobre as duas guerras mundiais.

## Dados

Os dados são do Instituto Nacional de Estatística da Itália (ISTAT) e foram obtidos no projeto
[TidyTuesday](https://github.com/rfordatascience/tidytuesday/tree/main/data/2026/2026-05-05), na
edição de 5 de maio de 2026.

| Arquivo | Conteúdo | Período |
|---|---|---|
| `dados/food_beverages.csv` | Alimentos e bebidas | 1871 a 1985 |
| `dados/textiles.csv` | Fios, tecidos e seda | 1863 a 1985 |
| `dados/transport.csv` | Navios, veículos ferroviários, automóveis e outros veículos | 1861 a 1985 |
| `analise/dados/guerra_1914_1919.csv` | Dados para a análise da Primeira Guerra Mundial | 1914 a 1919 |
| `analise/dados/guerra_1938_1948.csv` | Dados para a análise da Segunda Guerra Mundial | 1938 a 1948 |

Os dois últimos arquivos foram preparados a partir de uma planilha do grupo, conforme descrito na
[documentação da análise](analise/README.md).

## Métodos

Foram utilizadas medidas de estatística descritiva, como média, mediana, desvio padrão e quartis.
Também foram calculados participações percentuais, taxas de crescimento, correlações de Pearson e de
Spearman, médias móveis e índices. As duas guerras foram comparadas pelo teste de Wilcoxon para dados
pareados.

Nos índices, o valor 100 representa uma referência. Por exemplo, 120 indica um valor 20% acima dela,
e 80, um valor 20% abaixo. Conforme o gráfico, a referência pode ser um ano, o início da série ou a
média do período.

## Principais resultados

O setor de alimentos apresentou o maior índice de crescimento, com destaque para o açúcar e a
cerveja.

No setor têxtil, outras fibras ganharam participação, e a produção registrada de seda diminuiu
muito.

No setor de transporte, foram lançados menos navios nos anos 1970 do que nos anos 1870, mas eles
eram, em média, muito maiores. O número de automóveis também cresceu.

Em 9 dos 13 itens comparados, a queda foi maior na Segunda Guerra Mundial do que na Primeira. No
entanto, o teste de Wilcoxon não indicou diferença estatisticamente significativa entre as guerras
(p = 0,110).

## Painel interativo

O painel está organizado em seis páginas, acessadas pelo menu lateral.

| Página | Conteúdo |
|---|---|
| Panorama | Evolução dos três setores, detalhes do ano escolhido e índice de crescimento |
| Alimentos | Totais, médias por década e ordem dos produtos com maior produção |
| Têxtil | Produção de fios e tecidos, composição das fibras e comparação entre algodão e seda |
| Transporte | Construção naval, veículos ferroviários, automóveis e outros veículos |
| Análise | Comportamento dos itens analisados nos períodos das duas guerras mundiais |
| Integrantes | Participantes do trabalho |

No menu, a página Panorama aparece como "Visão Geral". Ao passar o mouse sobre os gráficos, é
possível consultar os valores. Em algumas páginas, também é possível selecionar anos, produtos ou
períodos.

## Como executar o painel

É necessário instalar o [R](https://cran.r-project.org/), versão 4.1 ou superior, e o
[RStudio](https://posit.co/download/rstudio-desktop/). O projeto foi testado no R 4.5.2.

1. Baixe o projeto e, se ele estiver em um arquivo ZIP, extraia seu conteúdo. Mantenha os nomes e a
   organização das pastas.
2. No console do R, instale os pacotes necessários:

   ```r
   install.packages(c("shiny", "bslib", "tidyverse", "DT", "plotly"))
   ```

3. Abra o arquivo `app.R` no RStudio.
4. Clique em "Run App". Não utilize a opção "Source", pois é o Shiny que carrega os arquivos da pasta
   `R` ao iniciar o painel.

Os dados necessários já estão incluídos no projeto.

## Como gerar o relatório

O relatório utiliza os mesmos dados do painel. Por isso, o arquivo `relatorio_ce302.qmd` deve
permanecer na pasta `Relatório em quarto - template`, junto com `referencias.bib` e `abnt.csl`.

1. Siga os passos 1 e 2 da seção anterior.
2. Instale os pacotes adicionais:

   ```r
   install.packages(c("knitr", "rmarkdown"))
   ```

3. Abra o arquivo `relatorio_ce302.qmd` no RStudio. Se o Quarto não estiver disponível, instale-o
   pelo [site oficial](https://quarto.org/docs/get-started/).
4. Gere o relatório em HTML pela opção "Render".
5. Abra o arquivo `relatorio_ce302.html`, criado na mesma pasta, em um navegador.

O formato HTML é o recomendado, pois mantém os gráficos interativos. Para obter uma versão em PDF,
abra o HTML no navegador, utilize a opção de imprimir e salvar como PDF e confira o resultado.

Os códigos da análise podem ser consultados no relatório. "Ver código" mostra como um gráfico ou uma
tabela foi elaborado, e "Código da estatística" mostra os cálculos estatísticos. Os demais blocos
indicam no título o cálculo ou a verificação que apresentam.

## Organização do projeto

| Arquivo ou pasta | Descrição |
|---|---|
| `app.R` | Arquivo principal, que reúne as páginas e inicia o painel |
| `R` | Preparação dos dados, configuração visual e código de cada página |
| `www` | Arquivos de estilo e funcionamento do menu |
| `dados` | Dados dos três setores |
| `analise` | Dados e documentos da análise das guerras |
| `Relatório em quarto - template` | Relatório, referências bibliográficas e estilo ABNT |

Na pasta `R`, os arquivos com números de 00 a 03 contêm os pacotes, os dados, o tema e a estrutura do
painel. Os demais correspondem às páginas:

| Arquivo | Página |
|---|---|
| `10_panorama.R` | Panorama |
| `20_alimentos.R` | Alimentos |
| `21_textil.R` | Têxtil |
| `22_transporte.R` | Transporte |
| `30_analise.R` | Análise |
| `40_integrantes.R` | Integrantes |

Para compreender o código, recomenda-se começar pelo arquivo `app.R` e, em seguida, consultar o
arquivo da página de interesse.

As pastas `alimentos`, `Têxtil` e `app_transportes` contêm versões separadas dos setores. Essas três
pastas não são necessárias para executar o painel nem para gerar o relatório.

## Limitações

Os períodos disponíveis variam entre os produtos, e algumas séries têm anos sem dados. A ausência
de registro não significa ausência de produção.

As toneladas apresentadas no Panorama são aproximadas, pois alguns produtos tiveram suas unidades
convertidas. No transporte, o total inclui apenas a tonelagem bruta dos navios, que mede seu
tamanho, e não seu peso.

Os dados ferroviários representam os veículos pertencentes à ferrovia italiana, e não a quantidade
fabricada. Para os automóveis, a fonte informa apenas a quantidade, sem especificar se ela
corresponde à produção anual.

No Panorama, boa parte dos aumentos do setor têxtil em 1921 e 1934 resulta da inclusão de novos
registros. Nos anos 1980, parte da queda do setor de alimentos está relacionada ao fim de algumas
séries, embora a produção de açúcar também tenha diminuído.

A análise é descritiva. Os resultados mostram as mudanças ocorridas, mas não permitem determinar
suas causas.

## Uso de inteligência artificial

A declaração sobre o uso de inteligência artificial está disponível ao final do relatório.
