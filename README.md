[README.md](https://github.com/user-attachments/files/35633283/README.md)
# PBF_GINI

Contribuição do Programa Bolsa Família (PBF) para a variação do coeficiente de Gini e efeitos do programa sobre a pobreza e a focalização, com a PNAD Contínua anual (1ª visita). Método do Texto para Discussão 2499 do Ipea (Souza et al., 2019).

## Arquivos

- `pbf_gini.R`: código completo. Baixa os dados do IBGE, calcula todos os indicadores e gera tabelas, anexo e gráficos.
- `metodologia_calculo.pdf`: fórmulas, legenda de cada símbolo e fontes.
- [Passo 0](https://github.com/guilhermebmv/PBF_GINI/blob/main/Passo.0_.Decomposicao.GINI.pdf): origem dos dados no site do IBGE e manual oficial do pacote PNADcIBGE.

## Como rodar

1. Instale o R (e, o RStudio [https://docs.google.com/document/d/1gJ7J1bl7oc7DloVa-N8geRRoIebOoOpbs9fFD1NPtNI/edit?usp=sharing]). 
Sugestão de curso introdutório: https://docs.google.com/document/d/1u_IBS1HTdPffalMF-ucpIi9TDzR4GnaABbpY2vIuR60/edit?usp=sharing
2. Abra `pbf_gini.R`. Se quiser outro período, altere apenas o bloco de configuração no topo do arquivo; o padrão é 2019–2025.
3. Rode o arquivo inteiro. É preciso internet: os microdados e o INPC são baixados do IBGE automaticamente. Cada ano ocupa cerca de 1,5 GB depois de descompactado.

## Saídas (na pasta definida em `pasta`)

- `tabelas/`: tabelas de resultados.
- `anexo/`: cálculo linha por linha do par de anos escolhido, com todas as casas decimais, e a renda de cada fonte em mil grupos da população, para conferência em planilha.
- `graficos/`: gráficos.
- `resultados/`: todas as estimativas, erros-padrão e comparações com os valores publicados pelo IBGE.

## Fontes

- Dados: IBGE, Pesquisa Nacional por Amostra de Domicílios Contínua, microdados anuais, 1ª visita; INPC, SIDRA, tabela 1736.
- Leitura dos dados: pacote PNADcIBGE (Braga; Assunção, 2024).
- Método: Souza, P. H. G. F. et al. Os efeitos do Programa Bolsa Família sobre a pobreza e a desigualdade: um balanço dos primeiros quinze anos. Rio de Janeiro: Ipea, 2019 (Texto para Discussão, n. 2499).
