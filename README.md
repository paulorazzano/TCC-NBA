
# O impacto da folha salarial no desempenho da NBA: modelagem estatística e previsão de resultados

## Identificação

- **Autor:** Paulo Carmino Oliveira Razzano
- **Orientador:** Prof. Dr. Danilo Lourenço Lopes
- **Instituição:** Universidade Federal de São Carlos (UFSCar)
- **Curso:** Bacharelado em Estatística
- **Ano:** 2026

## Sobre o projeto

Este repositório reúne os códigos em R utilizados no Trabalho de Conclusão de Curso, cujo objetivo geral consiste em investigar a relação entre a estrutura salarial das franquias e o desempenho esportivo das equipes da National Basketball Association (NBA).

Nesta primeira etapa do trabalho, são desenvolvidos, avaliados e comparados modelos estatísticos para a previsão das pontuações individuais das equipes e das probabilidades de vitória nas partidas.

## Base de dados

A análise contempla as 1.230 partidas da temporada regular da NBA de 2025/2026, divididas cronologicamente em:

- Treinamento: 989 partidas.
- Teste: 241 partidas.

A base foi construída a partir dos dados disponibilizados no repositório [NBA Data](https://github.com/fuku8/nba-data), com complementações e procedimentos de organização e validação.

## Metodologia

Foram considerados três modelos estatísticos:

- Modelo de Poisson independente, adaptado da abordagem de Lee (1997).
- Modelo Normal independente.
- Modelo de Bradley–Terry (1952).

As análises incluem:

- Caracterização e análise descritiva dos dados.
- Estimação dos parâmetros dos modelos.
- Diagnóstico dos resíduos.
- Investigação da estrutura de variância.
- Bootstrap paramétrico para avaliação da independência condicional.
- Estimação dos efeitos ofensivos e defensivos das equipes.
- Avaliação das previsões de pontuação.
- Avaliação das probabilidades de vitória.
- Curvas ROC e de calibração.
- Comparação preditiva por bootstrap em blocos temporais.

## Principais resultados

| Modelo | Acurácia | Brier Score | Log-Loss | AUC |
|---|---:|---:|---:|---:|
| Baseline | 59,75% | 0,24336 | 0,67983 | 0,50000 |
| Poisson independente | 76,76% | 0,17449 | 0,52955 | 0,83301 |
| Normal independente | 76,76% | 0,17687 | 0,53590 | 0,83287 |
| Bradley–Terry | 78,01% | 0,16341 | 0,50263 | 0,84024 |

O modelo de Bradley–Terry apresentou os resultados mais favoráveis na estimação das probabilidades de vitória, nas condições avaliadas.

## Estrutura do repositório

```text
TCC-NBA/
├── README.md
├── .gitignore
├── analise_nba.R
├── dados/
│   └── dados.xlsx
└── resultados/
    ├── tabelas/
    ├── figuras/
    ├── auxiliares/
    └── sessionInfo.txt
```

## Requisitos computacionais

As análises foram desenvolvidas utilizando a linguagem R.

Versões utilizadas:

| Software ou pacote | Versão |
|---|---|
| R | 4.6.0 |
| ggplot2 | 4.0.4 |
| readxl | 1.5.0 |
| png | 0.1-9 |

Os pacotes necessários são instalados automaticamente pelo script, caso não estejam disponíveis.

## Reprodução dos resultados

1. Faça o download ou clone este repositório.
2. Abra o R ou o RStudio.
3. Defina a pasta principal do repositório como diretório de trabalho.
4. Certifique-se de que a planilha `dados.xlsx` esteja na pasta `dados/`.
5. Execute o comando:

```r
source("analise_nba.R", encoding = "UTF-8")
```

O script executará todas as etapas da análise e salvará automaticamente as tabelas, as figuras e os resultados auxiliares na pasta `resultados/`.

As sementes aleatórias utilizadas nos procedimentos de simulação e reamostragem foram fixadas para favorecer a reprodutibilidade dos resultados.

## Continuidade do trabalho

Na segunda etapa do TCC, pretende-se incorporar covariáveis relacionadas ao desempenho ofensivo e defensivo das equipes e à estrutura salarial das franquias, considerando a folha de pagamento e a concentração salarial dos jogadores.

## Referências metodológicas

- LEE, A. J. Modeling scores in the Premier League: is Manchester United really the best? Chance, v. 10, n. 1, p. 15–19, 1997.
- BRADLEY, R. A.; TERRY, M. E. Rank analysis of incomplete block designs: I. The method of paired comparisons. Biometrika, v. 39, n. 3/4, p. 324–345, 1952.
- DUNN, P. K.; SMYTH, G. K. Randomized quantile residuals. Journal of Computational and Graphical Statistics, v. 5, n. 3, p. 236–244, 1996.
- POLITIS, D. N.; ROMANO, J. P. A circular block-resampling procedure for stationary data. 1992.

---

Universidade Federal de São Carlos — UFSCar  
Departamento de Estatística  
São Carlos — SP, Brasil
