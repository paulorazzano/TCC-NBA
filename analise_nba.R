# 1. Importação, organização e validação da base

pacotes <- c("readxl", "ggplot2", "png")
faltantes <- pacotes[!vapply(pacotes, requireNamespace, logical(1), quietly = TRUE)]
if (length(faltantes)) install.packages(faltantes, repos = "https://cloud.r-project.org")
library(readxl)
library(ggplot2)
if (as.character(packageVersion("ggplot2")) != "4.0.4") {
  message("Versão diferente de ggplot2: a aparência gráfica pode variar.")
}
arquivo_dados <- "dados/dados.xlsx"

if (!file.exists(arquivo_dados)) {
  arquivo_dados <- "dados.xlsx"
}

if (!file.exists(arquivo_dados)) {
  arquivo_dados <- file.choose()
}

dados_nba_tcc <- read_excel(arquivo_dados)
RNGkind("Mersenne-Twister", "Inversion", "Rejection")

D <- as.data.frame(dados_nba_tcc)
D$HOME_TEAM <- as.character(D$HOME_TEAM)
D$AWAY_TEAM <- as.character(D$AWAY_TEAM)
D$GAME_DATE <- if (is.numeric(D$GAME_DATE) && !inherits(D$GAME_DATE, 'POSIXt')) {
  if (inherits(D$GAME_DATE, 'Date')) D$GAME_DATE else as.Date(D$GAME_DATE, origin='1899-12-30')
} else as.Date(D$GAME_DATE)
D <- D[order(D$GAME_DATE, D$GAME_ID), ]
D$periodo <- ifelse(D$GAME_DATE <= as.Date('2026-03-12'), 'treino', 'teste')
if ('amostra' %in% names(D)) stopifnot(all(D$periodo == D$amostra))
tr <- subset(D, periodo == 'treino')
te <- subset(D, periodo == 'teste')
equipes <- sort(unique(c(D$HOME_TEAM, D$AWAY_TEAM)))
stopifnot(nrow(D)==1230, length(equipes)==30, nrow(tr)==989, nrow(te)==241)

saida <- "resultados"
saida_tabelas <- file.path(saida, "tabelas")
saida_figuras <- file.path(saida, "figuras")
saida_aux <- file.path(saida, "auxiliares")
for (pasta in c(saida_tabelas, saida_figuras, saida_aux)) {
  dir.create(pasta, recursive = TRUE, showWarnings = FALSE)
}
tabela <- function(n, x) {
  write.csv2(x, file.path(saida_tabelas, paste0("tabela_", n, ".csv")), row.names = !is.data.frame(x), fileEncoding = "UTF-8")
  invisible(x)
}
auxiliar <- function(n, x) {
  write.csv2(x, file.path(saida_aux, paste0(n, ".csv")), row.names = !is.data.frame(x), fileEncoding = "UTF-8")
  invisible(x)
}

eda_salvar_grafico <- function(arquivo, largura, altura, desenhar) {
  grDevices::png(file.path(saida_figuras, arquivo), width = largura, height = altura,
    units = "in", res = 300, bg = "white")
  on.exit(grDevices::dev.off(), add = TRUE)
  desenhar()
}
figura_diagnostico <- function(arquivo, expr) {
  png(file.path(saida_figuras, arquivo), width = 912, height = 529, res = 96, bg = "white")
  on.exit(dev.off(), add = TRUE)
  force(expr)
}

# 2. Caracterização e qualidade da base (Seção 3.1)

tabela("3_1_variaveis", data.frame(
  Variavel = c("GAME_ID", "GAME_DATE", "HOME_TEAM", "AWAY_TEAM", "HOME_PTS", "AWAY_PTS", "HOME_WIN", "NEUTRAL_SITE", "HOME_ADV"),
  Descricao = c("Identificador da partida", "Data de realização da partida", "Equipe mandante", "Equipe visitante", "Pontuação do mandante", "Pontuação do visitante", "Indicador de vitória do mandante", "Indicador de quadra neutra", "Indicador de mando efetivo"),
  Tipo = c("Identificação", "Temporal", "Qualitativa nominal", "Qualitativa nominal", "Quantitativa discreta", "Quantitativa discreta", "Qualitativa binária", "Qualitativa binária", "Qualitativa binária")
))

auxiliar("divisao_cronologica", data.frame(amostra=c('Treino','Teste'), inicio=c(min(tr$GAME_DATE),
      min(te$GAME_DATE)), fim=c(max(tr$GAME_DATE), max(te$GAME_DATE)), partidas=c(nrow(tr),
      nrow(te)), percentual=100*c(nrow(tr), nrow(te))/nrow(D)))
variaveis <- c('GAME_ID','GAME_DATE','HOME_TEAM','AWAY_TEAM','HOME_PTS','AWAY_PTS',
  'HOME_WL','NEUTRAL_SITE','HOME_WIN','POINT_DIFF','HOME_ADV')
qualidade <- c(ausentes=sum(is.na(D[variaveis])), duplicados=sum(duplicated(dados_nba_tcc)),
  ids_repetidos=sum(duplicated(D$GAME_ID)), mesma_equipe=sum(D$HOME_TEAM==D$AWAY_TEAM),
  negativos=sum(c(D$HOME_PTS, D$AWAY_PTS)<0), nao_inteiros=sum(c(D$HOME_PTS,
      D$AWAY_PTS)%%1!=0), empates=sum(D$HOME_PTS==D$AWAY_PTS), erro_vitoria=sum(D$HOME_WIN!=(D$HOME_PTS>D$AWAY_PTS)),
  erro_diferenca=sum(D$POINT_DIFF!=D$HOME_PTS-D$AWAY_PTS), erro_mando=sum(D$HOME_ADV!=1-D$NEUTRAL_SITE),
  erro_WL=sum(D$HOME_WL!=ifelse(D$HOME_WIN==1,'W','L')))
auxiliar("qualidade", qualidade)
stopifnot(all(qualidade==0))
contagem <- table(factor(D$HOME_TEAM, levels=equipes))+table(factor(D$AWAY_TEAM, levels=equipes))
tabela("3_2_caracterizacao_base", c(partidas=nrow(D), equipes=length(equipes), pontuacoes=2*nrow(D),
    primeira=as.character(min(D$GAME_DATE)), ultima=as.character(max(D$GAME_DATE)),
    datas=length(unique(D$GAME_DATE)), mando=sum(D$HOME_ADV), neutras=sum(D$NEUTRAL_SITE),
    partidas_por_equipe=if(length(unique(contagem))==1) unname(contagem[1]) else NA))
auxiliar("jogos_por_equipe", data.frame(equipe=equipes, casa=as.integer(table(factor(D$HOME_TEAM,
          levels=equipes))), fora=as.integer(table(factor(D$AWAY_TEAM, levels=equipes))),
    total=as.integer(contagem)))

stopifnot(all(contagem == 82))
auxiliar("mando_por_amostra", table(D$periodo, D$NEUTRAL_SITE))

jogos_por_dia <- aggregate(GAME_ID ~ GAME_DATE + periodo, D, length)
names(jogos_por_dia) <- c("Data", "Amostra", "Partidas")
jogos_por_dia$Amostra <- factor(jogos_por_dia$Amostra,
  levels = c("treino", "teste"), labels = c("Treinamento", "Teste"))
grafico_temporal_eda <- ggplot(
  jogos_por_dia,
  aes(
    x = Data,
    y = Partidas,
    fill = Amostra
  )
) +
  geom_col(width = 0.85) +
  scale_fill_manual(
    values = c(
      "Treinamento" = "steelblue",
      "Teste" = "darkorange"
    ),
    name = NULL
  ) +
  scale_x_date(
    date_breaks = "1 month",
    date_labels = "%m/%Y"
  ) +
  scale_y_continuous(
    expand = expansion(mult = c(0, 0.08))
  ) +
  labs(
    title = "Distribuição temporal das partidas",
    subtitle = "Temporada regular da NBA - 2025/2026",
    x = "Data",
    y = "Número de partidas"
  ) +
  theme_bw(base_size = 12) +
  theme(
    plot.title = element_text(
      hjust = 0.5,
      face = "bold"
    ),
    plot.subtitle = element_text(
      hjust = 0.5
    ),
    legend.position = "bottom",
    panel.grid.minor = element_blank(),
    panel.grid.major.x = element_blank()
  )
ggsave(
  filename = file.path(saida_figuras, "eda_distribuicao_temporal_partidas.png"),
  plot = grafico_temporal_eda,
  width = 12,
  height = 5,
  units = "in",
  dpi = 300,
  bg = "white"
)

# 3. Análise descritiva das pontuações (Seção 3.2)

desc <- function(x) {
  z <- x-mean(x)
  m2 <- mean(z^2)
  c(n=length(x), media=mean(x), mediana=median(x), variancia=var(x), dp=sd(x),
    minimo=min(x), Q1=unname(quantile(x, .25)), Q3=unname(quantile(x, .75)), maximo=max(x),
    AIQ=IQR(x), assimetria=mean(z^3)/m2^1.5, excesso_curtose=mean(z^4)/m2^2-3, razao_var_media=var(x)/mean(x))
}
tabela("3_3_descritiva_pontuacoes", cbind(Mandantes=desc(D$HOME_PTS), Visitantes=desc(D$AWAY_PTS), Geral=desc(c(D$HOME_PTS,
        D$AWAY_PTS))))

eda_pontuacoes_longas <- data.frame(Pontuacao = c(D$HOME_PTS, D$AWAY_PTS),
  Condicao = factor(rep(c("Mandantes", "Visitantes"), each = nrow(D)),
    levels = c("Mandantes", "Visitantes")))
eda_grafico_histogramas <- ggplot(
  eda_pontuacoes_longas,
  aes(
    x = Pontuacao,
    y = after_stat(density),
    fill = Condicao
  )
) +
  geom_histogram(
    binwidth = 5,
    boundary = -0.5,
    color = "white",
    alpha = 0.85
  ) +
  facet_wrap(~ Condicao, ncol = 2) +
  scale_fill_manual(
    values = c(
      "Mandantes" = "steelblue",
      "Visitantes" = "darkorange"
    ),
    guide = "none"
  ) +
  scale_x_continuous(
    breaks = seq(60, 160, 20)
  ) +
  labs(
    title = "Histogramas das pontuações",
    x = "Pontuação",
    y = "Densidade"
  ) +
  theme_bw(base_size = 13) +
  theme(
    plot.title = element_text(
      hjust = 0.5,
      face = "bold"
    ),
    strip.text = element_text(face = "bold"),
    panel.grid.minor = element_blank()
  )
ggsave(
  filename = file.path(saida_figuras, "eda_histogramas_pontuacoes.png"),
  plot = eda_grafico_histogramas,
  width = 10,
  height = 5,
  dpi = 300,
  bg = "white"
)

eda_grafico_boxplot <- ggplot(
  eda_pontuacoes_longas,
  aes(
    x = Condicao,
    y = Pontuacao,
    fill = Condicao
  )
) +
  geom_boxplot(
    width = 0.45,
    alpha = 0.65,
    outlier.shape = 21,
    outlier.size = 2,
    outlier.alpha = 0.7
  ) +
  stat_summary(
    fun = mean,
    geom = "point",
    aes(shape = "Média"),
    color = "red",
    size = 3.5
  ) +
  scale_fill_manual(
    values = c(
      "Mandantes" = "steelblue",
      "Visitantes" = "darkorange"
    ),
    guide = "none"
  ) +
  scale_shape_manual(
    values = c(
      "Média" = 18
    ),
    name = NULL
  ) +
  labs(
    title = "Distribuição das pontuações",
    subtitle = "Comparação entre mandantes e visitantes",
    x = NULL,
    y = "Pontuação",
    caption = paste(
      "Linha interna: mediana.",
      "Pontos fora dos bigodes: valores atípicos."
    )
  ) +
  theme_bw(base_size = 13) +
  theme(
    plot.title = element_text(
      hjust = 0.5,
      face = "bold"
    ),
    plot.subtitle = element_text(
      hjust = 0.5
    ),
    legend.position = "bottom",
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank()
  )
ggsave(
  filename = file.path(saida_figuras, "eda_boxplot_pontuacoes.png"),
  plot = eda_grafico_boxplot,
  width = 8,
  height = 7,
  units = "in",
  dpi = 300,
  bg = "white"
)
arquivo_box <- file.path(saida_figuras, "eda_boxplot_pontuacoes.png")
imagem_box <- png::readPNG(arquivo_box)
stopifnot(dim(imagem_box)[1] == 2100, dim(imagem_box)[2] == 2400)
png::writePNG(imagem_box[seq_len(1990), , , drop = FALSE], arquivo_box, dpi = 300)
auxiliar("valores_atipicos", c(atipicos_mandantes=length(boxplot.stats(D$HOME_PTS)$out), atipicos_visitantes=length(boxplot.stats(D$AWAY_PTS)$out)))

# 4. Associação entre as pontuações (Seção 3.3)

auxiliar("cor_pontuacoes", c(Pearson=cor(D$HOME_PTS, D$AWAY_PTS), Spearman=cor(D$HOME_PTS,
      D$AWAY_PTS, method='spearman'), covariancia=cov(D$HOME_PTS, D$AWAY_PTS)))

dados_eda <- D
eda_pontos_total <- c(D$HOME_PTS, D$AWAY_PTS)
eda_cor_pearson <- cor(D$HOME_PTS, D$AWAY_PTS)
eda_limites_dispersao <- c(floor(min(eda_pontos_total)/10)*10,
  ceiling(max(eda_pontos_total)/10)*10)
eda_grafico_associacao <- ggplot(
  dados_eda,
  aes(
    x = HOME_PTS,
    y = AWAY_PTS
  )
) +
  geom_point(
    color = "steelblue",
    alpha = 0.35,
    size = 2
  ) +
  geom_smooth(
    aes(color = "Tendência linear"),
    method = "lm",
    formula = y ~ x,
    se = FALSE,
    linewidth = 1.2
  ) +
  scale_color_manual(
    values = c(
      "Tendência linear" = "red"
    ),
    name = NULL
  ) +
  coord_equal(
    xlim = eda_limites_dispersao,
    ylim = eda_limites_dispersao
  ) +
  labs(
    title = "Relação entre as pontuações",
    subtitle = paste0(
      "Correlação de Pearson = ",
      formatC(
        eda_cor_pearson,
        digits = 4,
        format = "f",
        decimal.mark = ","
      )
    ),
    x = "Pontuação do mandante",
    y = "Pontuação do visitante"
  ) +
  theme_bw(base_size = 13) +
  theme(
    plot.title = element_text(
      hjust = 0.5,
      face = "bold"
    ),
    plot.subtitle = element_text(
      hjust = 0.5
    ),
    legend.position = "bottom",
    panel.grid.minor = element_blank()
  )
ggsave(
  filename = file.path(saida_figuras, "eda_dispersao_pontuacoes.png"),
  plot = eda_grafico_associacao,
  width = 8,
  height = 8,
  dpi = 300,
  bg = "white"
)

# 5. Vantagem de mando de quadra (Seção 3.4)

res_mando <- function(d) c(n=nrow(d), vitorias_casa=sum(d$HOME_WIN), vitorias_fora=sum(1-d$HOME_WIN),
  pct_casa=100*mean(d$HOME_WIN), pct_fora=100*mean(1-d$HOME_WIN), media_casa=mean(d$HOME_PTS),
  media_fora=mean(d$AWAY_PTS))
tabela("3_4_mando_quadra", cbind(Geral=res_mando(D), Com_mando=res_mando(subset(D, HOME_ADV==1)),
    Neutra=res_mando(subset(D, HOME_ADV==0))))
longa <- function(d) rbind(data.frame(equipe=d$HOME_TEAM, adversario=d$AWAY_TEAM,
    pontos=d$HOME_PTS, sofridos=d$AWAY_PTS, win=d$HOME_WIN, local='Casa', mando=d$HOME_ADV,
    neutra=d$NEUTRAL_SITE, periodo=d$periodo, id=d$GAME_ID), data.frame(equipe=d$AWAY_TEAM,
    adversario=d$HOME_TEAM, pontos=d$AWAY_PTS, sofridos=d$HOME_PTS, win=1-d$HOME_WIN,
    local='Fora', mando=0, neutra=d$NEUTRAL_SITE, periodo=d$periodo, id=d$GAME_ID))
L <- longa(D)

casa <- with(subset(L, neutra==0), tapply(win, list(equipe, local), mean))*100
auxiliar("aproveitamento_casa_fora", cbind(casa, diferenca=casa[,'Casa']-casa[,'Fora']))
auxiliar("equipes_mando", c(equipes_maior_aproveitamento_casa=sum(casa[,'Casa']>casa[,'Fora']),
    percentual=100*mean(casa[,'Casa']>casa[,'Fora'])))

eda_comparacao_mando <- data.frame(Equipe = rownames(casa),
  Aproveitamento_Casa = casa[, "Casa"], Aproveitamento_Fora = casa[, "Fora"])
eda_comparacao_mando$Diferenca_Aproveitamento <- with(eda_comparacao_mando,
  Aproveitamento_Casa - Aproveitamento_Fora)
eda_comparacao_mando$Diferenca_Aproveitamento[abs(eda_comparacao_mando$Diferenca_Aproveitamento)<1e-10] <- 0
eda_comparacao_mando <- eda_comparacao_mando[order(-eda_comparacao_mando$Diferenca_Aproveitamento), ]
eda_dados_grafico_mando <- eda_comparacao_mando[order(eda_comparacao_mando$Diferenca_Aproveitamento), ]
eda_plot_aproveitamento_mando <- function() {
  par(mar = c(5, 5, 8, 3))
  plot(
    NA,
    xlim = c(0, 100),
    ylim = c(0, 31),
    yaxt = "n",
    xaxt = "n",
    xlab = "Percentual de vitórias",
    ylab = "",
    main = ""
  )
  axis(
    1,
    at = seq(0, 100, 20),
    labels = paste0(seq(0, 100, 20), "%")
  )
  axis(
    2,
    at = 1:30,
    labels = eda_dados_grafico_mando$Equipe,
    las = 1,
    cex.axis = 0.85
  )
  abline(
    v = seq(0, 100, 20),
    col = "gray90",
    lty = 3
  )
  abline(
    v = 50,
    col = "gray40",
    lty = 2,
    lwd = 1.5
  )
  segments(
    x0 = eda_dados_grafico_mando$Aproveitamento_Casa,
    y0 = 1:30,
    x1 = eda_dados_grafico_mando$Aproveitamento_Fora,
    y1 = 1:30,
    col = "gray65",
    lwd = 2
  )
  points(
    eda_dados_grafico_mando$Aproveitamento_Casa,
    1:30,
    pch = 19,
    col = "steelblue",
    cex = 1.4
  )
  points(
    eda_dados_grafico_mando$Aproveitamento_Fora,
    1:30,
    pch = 21,
    col = "darkorange",
    bg = "darkorange",
    cex = 1
  )
  legend(
    "top",
    inset = c(0, -0.045),
    legend = c("Casa", "Fora"),
    col = c("steelblue", "darkorange"),
    pch = 19,
    horiz = TRUE,
    bty = "n",
    xpd = NA,
    cex = 1
  )
  mtext(
    "Aproveitamento das equipes em casa e fora",
    side = 3,
    line = 5,
    font = 2,
    cex = 1.3
  )
  mtext(
    "Equipes ordenadas pela diferença de aproveitamento",
    side = 3,
    line = 3.5,
    cex = 0.9
  )
}
eda_salvar_grafico("eda_aproveitamento_casa_fora.png", 10, 11, eda_plot_aproveitamento_mando)

# 6. Comparação entre treinamento e teste (Seção 3.5)

res_amostra <- function(d) c(
  n = nrow(d), datas = length(unique(d$GAME_DATE)), neutras = sum(d$NEUTRAL_SITE),
  media_casa = mean(d$HOME_PTS), media_fora = mean(d$AWAY_PTS),
  media_geral = mean(c(d$HOME_PTS, d$AWAY_PTS)),
  dp_casa = sd(d$HOME_PTS), dp_fora = sd(d$AWAY_PTS),
  cor = cor(d$HOME_PTS, d$AWAY_PTS), vitoria = 100 * mean(d$HOME_WIN),
  vitoria_mando = 100 * mean(d$HOME_WIN[d$HOME_ADV == 1])
)
tabela("3_5_treino_teste", cbind(Treino = res_amostra(tr), Teste = res_amostra(te)))

eda_amostra_treino <- tr
eda_amostra_teste <- te
eda_limites_pontuacoes_amostras <- range(D$HOME_PTS, D$AWAY_PTS) + c(-5, 5)
eda_plot_pontuacoes_amostras <- function() {
  par(
    mfrow = c(1, 2),
    mar = c(5, 5, 3, 2),
    oma = c(1, 0, 4, 0)
  )
  boxplot(
    list(
      Treino = eda_amostra_treino$HOME_PTS,
      Teste = eda_amostra_teste$HOME_PTS
    ),
    col = c("steelblue", "darkorange"),
    border = "gray30",
    ylim = eda_limites_pontuacoes_amostras,
    ylab = "Pontuação",
    xlab = "Amostra",
    main = "Mandantes"
  )
  points(
    1:2,
    c(
      mean(eda_amostra_treino$HOME_PTS),
      mean(eda_amostra_teste$HOME_PTS)
    ),
    pch = 18,
    col = "red",
    cex = 1.8
  )
  boxplot(
    list(
      Treino = eda_amostra_treino$AWAY_PTS,
      Teste = eda_amostra_teste$AWAY_PTS
    ),
    col = c("steelblue", "darkorange"),
    border = "gray30",
    ylim = eda_limites_pontuacoes_amostras,
    ylab = "Pontuação",
    xlab = "Amostra",
    main = "Visitantes"
  )
  points(
    1:2,
    c(
      mean(eda_amostra_treino$AWAY_PTS),
      mean(eda_amostra_teste$AWAY_PTS)
    ),
    pch = 18,
    col = "red",
    cex = 1.8
  )
  mtext(
    "Comparação das pontuações entre treino e teste",
    outer = TRUE,
    side = 3,
    line = 2,
    font = 2,
    cex = 1.3
  )
  mtext(
    "Losangos vermelhos: médias",
    outer = TRUE,
    side = 3,
    line = 0.5,
    cex = 0.9
  )
}
eda_salvar_grafico("eda_pontuacoes_treino_teste.png", 11, 7, eda_plot_pontuacoes_amostras)

# 7. Ajuste dos modelos (Seções 4.1, 4.2 e 4.6)

C <- contr.sum(length(equipes))
rownames(C) <- equipes
colnames(C) <- equipes[-length(equipes)]
matriz <- function(d){
  h <- C[d$HOME_TEAM, , drop=FALSE]
  a <- C[d$AWAY_TEAM, , drop=FALSE]
  of <- rbind(h, a)
  df <- rbind(a, h)
  colnames(of) <- paste0('ataque_', colnames(C))
  colnames(df) <- paste0('defesa_', colnames(C))
  f <- h-a
  colnames(f) <- paste0('forca_', colnames(C))
  list(X=cbind(Intercepto=1, HOME_ADV=c(d$HOME_ADV, rep(0, nrow(d))), of, df), BT=cbind(HOME_ADV=d$HOME_ADV,
      f), y=c(d$HOME_PTS, d$AWAY_PTS))
}
A <- matriz(tr)
T <- matriz(te)
X <- A$X
Y <- A$y
XB <- A$BT
stopifnot(qr(X)$rank==60, qr(XB)$rank==30)
dados_poisson_nba <- data.frame(
  Pontos = Y,
  Ataque = factor(c(tr$HOME_TEAM, tr$AWAY_TEAM), levels = equipes),
  Defesa = factor(c(tr$AWAY_TEAM, tr$HOME_TEAM), levels = equipes),
  Casa = c(tr$HOME_ADV, rep(0, nrow(tr)))
)
modelo_poisson <- glm(Pontos ~ Casa + Ataque + Defesa,
  data = dados_poisson_nba, family = poisson(link = 'log'),
  contrasts = list(Ataque = contr.sum, Defesa = contr.sum))
modelo_normal <- glm(Pontos ~ Casa + Ataque + Defesa,
  data = dados_poisson_nba, family = gaussian(link = 'identity'),
  contrasts = list(Ataque = contr.sum, Defesa = contr.sum))
dados_bt_nba <- data.frame(Vitoria = tr$HOME_WIN, XB, check.names = FALSE)
modelo_bt <- glm(Vitoria ~ . - 1, data = dados_bt_nba,
  family = binomial(link = 'logit'))
stopifnot(max(abs(unname(model.matrix(modelo_poisson)) - unname(X))) < 1e-12,
  max(abs(unname(model.matrix(modelo_normal)) - unname(X))) < 1e-12,
  max(abs(unname(model.matrix(modelo_bt)) - unname(XB))) < 1e-12)
stopifnot(modelo_poisson$converged, modelo_bt$converged)
sigma_gl <- sigma(modelo_normal)
sigma_mv <- sqrt(mean(residuals(modelo_normal, type = 'response')^2))
phi <- sum(residuals(modelo_poisson, type='pearson')^2)/df.residual(modelo_poisson)
auxiliar("diagnostico_ajuste", c(sigma_GL=sigma_gl, sigma_MV=sigma_mv, dispersao_Poisson=phi,
    posto_pontuacoes=qr(X)$rank, posto_BT=qr(XB)$rank))
cp <- coef(summary(modelo_poisson))
cn <- coef(summary(modelo_normal))
cb <- coef(summary(modelo_bt))
auxiliar("parametros_poisson", cp[1:2, ])
auxiliar("pontuacoes_referencia", exp(c(sem_mando=cp[1, 1], com_mando=cp[1, 1]+cp[2, 1])))
tabela("4_1_efeito_mando", data.frame(modelo=c('Poisson','Normal'), estimativa=c(cp[2, 1],
      cn[2, 1]), EP=c(cp[2, 2], cn[2, 2]), efeito=c(100*expm1(cp[2, 1]), cn[2, 1]), p=c(cp[2,
        4], cn[2, 4])))
tabela("4_7_mando_bt", cb[1, , drop=FALSE])
auxiliar("interpretacao_mando_bt", c(OR=exp(cb[1, 1]), prob_iguais=plogis(cb[1, 1])))
muP <- fitted(modelo_poisson)
muN <- fitted(modelo_normal)
pBTtr <- fitted(modelo_bt)
rmse <- function(y, p)sqrt(mean((y-p)^2))
mae <- function(y, p)mean(abs(y-p))

auxiliar("coeficientes_poisson", cp)
auxiliar("coeficientes_normal", cn)
auxiliar("coeficientes_bt", cb)
stopifnot(modelo_normal$converged)

# 8. Diagnóstico dos modelos de pontuação (Seção 4.3)

clip <- function(p)pmin(pmax(p, 1e-15), 1-1e-15)
set.seed(1997)
rqP <- qnorm(clip(runif(length(Y), ppois(Y-1, muP), ppois(Y, muP))))
rP <- residuals(modelo_poisson, type='pearson')
rN <- residuals(modelo_normal, type='response')/sigma_gl
rqN <- rN
estat_r <- function(r)c(media=mean(r), variancia=var(r), dp=sd(r), pct_extremos=100*mean(abs(r)>1.96))
tabela("4_2_residuos_quantilicos", cbind(Referencia=c(0, 1, 1, 5), Poisson=estat_r(rqP), Normal=estat_r(rqN)))
res_poisson <- rqP
res_normal <- rqN
mu_poisson <- muP
mu_normal <- muN
figura_diagnostico("residuos_poisson_normal.png", {
par(mfrow = c(2, 2))
qqnorm(
  res_poisson,
  main = "QQ-Plot - Poisson",
  pch = 16,
  cex = 0.5
)
abline(0, 1, col = "red", lwd = 2)
qqnorm(
  res_normal,
  main = "QQ-Plot - Normal",
  pch = 16,
  cex = 0.5
)
abline(0, 1, col = "red", lwd = 2)
plot(
  mu_poisson,
  res_poisson,
  main = "Residuos - Poisson",
  xlab = "Valores ajustados",
  ylab = "Residuos quantilicos",
  pch = 16,
  cex = 0.5
)
abline(h = 0, lty = 2, col = "red")
lines(lowess(mu_poisson, res_poisson),
      col = "blue", lwd = 2)
plot(
  mu_normal,
  res_normal,
  main = "Residuos - Normal",
  xlab = "Valores ajustados",
  ylab = "Residuos quantilicos",
  pch = 16,
  cex = 0.5
)
abline(h = 0, lty = 2, col = "red")
lines(lowess(mu_normal, res_normal),
      col = "blue", lwd = 2)
par(mfrow = c(1, 1))
})
rPadP <- rstandard(modelo_poisson, type='pearson')
rPadN <- rstandard(modelo_normal, type='pearson')

r_poisson <- rPadP
r_normal <- rPadN
figura_diagnostico("scale_location_poisson_normal.png", {
par(mfrow = c(1, 2))
plot(
  mu_poisson,
  sqrt(abs(r_poisson)),
  main = "Scale-Location - Poisson",
  xlab = "Valores ajustados",
  ylab = "Raiz dos residuos absolutos",
  pch = 16,
  cex = 0.5
)
lines(
  lowess(mu_poisson, sqrt(abs(r_poisson))),
  col = "red",
  lwd = 2
)
plot(
  mu_normal,
  sqrt(abs(r_normal)),
  main = "Scale-Location - Normal",
  xlab = "Valores ajustados",
  ylab = "Raiz dos residuos absolutos",
  pch = 16,
  cex = 0.5
)
lines(
  lowess(mu_normal, sqrt(abs(r_normal))),
  col = "red",
  lwd = 2
)
par(mfrow = c(1, 1))
})
grupos <- cut(muN, quantile(muN, seq(0, 1, .2)), include.lowest=TRUE)
tabela("4_3_estrutura_variancia", cbind(Poisson=tapply(rPadP^2, grupos, mean), Normal=tapply(rPadN^2,
      grupos, mean)))
n <- nrow(tr)
iH <- seq_len(n)
iA <- n+iH
corpar <- function(r)cor(r[iH], r[iA])
obsP <- corpar(rP)
obsN <- corpar(rN)
auxiliar("correlacoes_residuais", c(Poisson=obsP, Normal=obsN))

# 9. Bootstrap paramétrico da independência condicional (Seção 4.3.3)

B_param <- 2000L
set.seed(1997)
simular_correlacao <- function(modelo, distribuicao, B) {
  mu <- fitted(modelo)
  correlacoes <- numeric(B)
  for (b in seq_len(B)) {
    dados_sim <- dados_poisson_nba
    if (distribuicao == 'Poisson') {
      dados_sim$Pontos <- rpois(length(mu), lambda = mu)
    } else {
      dados_sim$Pontos <- rnorm(length(mu), mean = mu, sd = sigma(modelo))
    }
    modelo_sim <- update(modelo, data = dados_sim)
    if (!modelo_sim$converged) stop('Falha de convergência no bootstrap: ',
      distribuicao, ' repetição ', b)
    correlacoes[b] <- corpar(residuals(modelo_sim, type = 'pearson'))
  }
  correlacoes
}
bootP <- simular_correlacao(modelo_poisson, 'Poisson', B_param)
bootN <- simular_correlacao(modelo_normal, 'Normal', B_param)
boot_res <- function(b, obs)c(B=length(b), cor_observada=obs, media=mean(b), Q025=unname(quantile(b,
      .025)), Q975=unname(quantile(b, .975)), p=(1+sum(abs(b)>=abs(obs)))/(length(b)+1))
tabela("4_4_bootstrap_independencia", cbind(Poisson=boot_res(bootP, obsP), Normal=boot_res(bootN, obsN)))

cor_sim_poisson <- bootP
cor_sim_normal <- bootN
r_obs_poisson <- obsP
r_obs_normal <- obsN
limites_x <- range(
  cor_sim_poisson,
  cor_sim_normal,
  r_obs_poisson,
  r_obs_normal
) + c(-0.02, 0.02)
png(
  file.path(saida_figuras, "simulacao_independencia_poisson_normal.png"),
  width = 3000,
  height = 1500,
  res = 300
)
par(mfrow = c(1, 2))
hist(
  cor_sim_poisson,
  breaks = 30,
  main = "Simulação - Poisson",
  xlab = "Correlação residual",
  ylab = "Frequência",
  col = "lightgray",
  border = "black",
  xlim = limites_x
)
abline(
  v = r_obs_poisson,
  col = "red",
  lwd = 2
)
legend(
  "topright",
  legend = c("Correlação observada"),
  col = "red",
  lty = 1,
  lwd = 2,
  bty = "n",
  cex = 0.8
)
hist(
  cor_sim_normal,
  breaks = 30,
  main = "Simulação - Normal",
  xlab = "Correlação residual",
  ylab = "Frequência",
  col = "lightgray",
  border = "black",
  xlim = limites_x
)
abline(
  v = r_obs_normal,
  col = "red",
  lwd = 2
)
legend(
  "topright",
  legend = c("Correlação observada"),
  col = "red",
  lty = 1,
  lwd = 2,
  bty = "n",
  cex = 0.8
)
par(mfrow = c(1, 1))
dev.off()

# 10. Efeitos ofensivos, defensivos e forças das equipes (Seção 4.4)

recupera <- function(b)c(unname(b), -sum(b))
efeitos <- data.frame(equipe=equipes, ataque_P=recupera(coef(modelo_poisson)[3:31]),
  defesa_P=recupera(coef(modelo_poisson)[32:60]), ataque_N=recupera(coef(modelo_normal)[3:31]),
  defesa_N=recupera(coef(modelo_normal)[32:60]))
efeitos$multiplicador_ataque_P <- exp(efeitos$ataque_P)
efeitos$multiplicador_defesa_P <- exp(efeitos$defesa_P)
efeitos$forca_P <- efeitos$ataque_P-efeitos$defesa_P
efeitos$forca_N <- efeitos$ataque_N-efeitos$defesa_N
auxiliar("efeitos_todas_equipes", efeitos)

destaques <- c("DEN", "BKN", "BOS", "UTA", "OKC", "WAS")
tabela("4_5_efeitos_equipes", efeitos[match(destaques, efeitos$equipe),
  c("equipe", "ataque_P", "defesa_P", "forca_P", "ataque_N", "defesa_N", "forca_N")])
stopifnot(all(abs(colSums(efeitos[, c("ataque_P", "defesa_P", "ataque_N", "defesa_N")])) < 1e-10))

# 11. Avaliação preditiva das pontuações (Seção 4.5)

predP <- as.vector(exp(T$X%*%coef(modelo_poisson)))
predN <- as.vector(T$X%*%coef(modelo_normal))
m <- nrow(te)
jH <- seq_len(m)
jA <- m+jH
res_pred <- function(p)c(RMSE=rmse(T$y, p), MAE=mae(T$y, p))
tabela("4_6_previsao_pontuacoes", rbind(Poisson=res_pred(predP), Normal=res_pred(predN)))
pwinP <- function(h, a){
  k <- 0:max(qpois(1-1e-12, h), qpois(1-1e-12, a))
  sum(dpois(k, h)*ppois(k-1, a))+.5*sum(dpois(k, h)*dpois(k, a))
}
pP <- mapply(pwinP, predP[jH], predP[jA])
pN <- pnorm((predN[jH]-predN[jA])/(sqrt(2)*sigma_mv))
pBT <- plogis(as.vector(T$BT%*%coef(modelo_bt)))

erros_por_mando <- data.frame(
  Modelo = c(
    "Poisson", "Poisson",
    "Normal", "Normal"
  ),
  Condicao = rep(
    c("Mandante", "Visitante"), 2
  ),
  RMSE = c(
    rmse(te$HOME_PTS, predP[jH]),
    rmse(te$AWAY_PTS, predP[jA]),
    rmse(te$HOME_PTS, predN[jH]),
    rmse(te$AWAY_PTS, predN[jA])
  ),
  MAE = c(
    mae(te$HOME_PTS, predP[jH]),
    mae(te$AWAY_PTS, predP[jA]),
    mae(te$HOME_PTS, predN[jH]),
    mae(te$AWAY_PTS, predN[jA])
  )
)

auxiliar("erros_por_mando", erros_por_mando)

# 12. Forças e diagnóstico do Bradley–Terry (Seção 4.6)

rankingBT <- data.frame(equipe=equipes, theta=recupera(coef(modelo_bt)[-1]))
rankingBT$pi <- exp(rankingBT$theta)
rankingBT <- rankingBT[order(-rankingBT$theta), ]
rankingBT$posicao <- seq_len(nrow(rankingBT))

classificacao_final <- aggregate(win ~ equipe, L, sum)
names(classificacao_final)[2] <- "vitorias"
classificacao_final$partidas <- as.integer(contagem[match(classificacao_final$equipe, names(contagem))])
classificacao_final$derrotas <- classificacao_final$partidas - classificacao_final$vitorias
classificacao_final$aproveitamento <- 100 * classificacao_final$vitorias / classificacao_final$partidas
classificacao_final$posto_final <- rank(-classificacao_final$vitorias, ties.method = "average")
stopifnot(nrow(classificacao_final) == 30, all(classificacao_final$partidas == 82), sum(classificacao_final$vitorias) == nrow(D))
rankingBT <- merge(rankingBT, classificacao_final, by = "equipe")
rankingBT <- rankingBT[order(rankingBT$posicao), ]
correlacao_final <- cor(rankingBT$theta, rankingBT$aproveitamento, method = "spearman")
tabela("4_8_classificacao_equipes", rankingBT[, c("posicao", "equipe", "theta", "pi", "aproveitamento", "posto_final")])
auxiliar("classificacao_final_vitorias", rankingBT)
auxiliar("spearman_classificacao_final", c(Spearman = correlacao_final))
if (abs(correlacao_final - 0.972606393697635) > 1e-6) {
  warning("A correlação com a classificação final difere do valor apresentado no TCC.")
}

comparacao_forcas <- merge(
  efeitos,
  rankingBT[, c("equipe", "theta")],
  by = "equipe"
)

correlacao_forcas <- cor(
  comparacao_forcas[, c(
    "forca_P", "forca_N", "theta"
  )],
  method = "spearman"
)

auxiliar("correlacao_forcas", correlacao_forcas)

comparacao_forcas$Ranking_Poisson <- rank(
  -comparacao_forcas$forca_P
)

comparacao_forcas$Ranking_Normal <- rank(
  -comparacao_forcas$forca_N
)

comparacao_forcas$Ranking_BT <- rank(
  -comparacao_forcas$theta
)

auxiliar("comparacao_forcas", comparacao_forcas)

set.seed(1997)
rqBT <- qnorm(clip(runif(n, ifelse(tr$HOME_WIN==0, 0, 1-pBTtr), ifelse(tr$HOME_WIN==0,
        1-pBTtr, 1))))
tabela("4_9_residuos_bt", cbind(Referencia=c(n=NA, media=0, variancia=1, dp=1, pct_extremos=5),
    Bradley_Terry=c(n=length(rqBT), estat_r(rqBT))))

rq_bt <- rqBT
png(
  file.path(saida_figuras, "qqplot_bradley_terry.png"),
  width = 2100,
  height = 1800,
  res = 300
)
par(
  mfrow = c(1, 1),
  mar = c(5, 5, 4, 2)
)
qqnorm(
  rq_bt,
  main = "QQ-Plot - Bradley-Terry",
  xlab = "Quantis teóricos",
  ylab = "Quantis observados",
  pch = 16,
  cex = 0.7,
  col = "gray30"
)
qqline(
  rq_bt,
  col = "red",
  lwd = 2
)
legend(
  "topleft",
  legend = c(
    "Resíduos quantílicos",
    "Reta de referência"
  ),
  col = c("gray30", "red"),
  pch = c(16, NA),
  lty = c(NA, 1),
  lwd = c(NA, 2),
  bty = "n",
  cex = 0.85
)
dev.off()

# 13. Avaliação das probabilidades de vitória (Seção 4.7)

W <- te$HOME_WIN
P <- cbind(Baseline=rep(mean(tr$HOME_WIN), m), Poisson=pP, Normal=pN, Bradley_Terry=pBT)
auc <- function(w, p){
  n1 <- sum(w==1)
  n0 <- sum(w==0)
  (sum(rank(p, ties.method='average')[w==1])-n1*(n1+1)/2)/(n1*n0)
}
ll <- function(w, p)-mean(w*log(clip(p))+(1-w)*log1p(-clip(p)))
metricas <- function(w, p)c(Acertos=sum((p>=.5)==w), Acuracia=mean((p>=.5)==w),
  Brier=mean((p-w)^2), LogLoss=ll(w, p), AUC=auc(w, p))
M <- t(apply(P, 2, function(p)metricas(W, p)))
tabela("4_10_metricas_preditivas", M)
tabela("4_11_calibracao_global", cbind(Prevista=colMeans(P), Observada=mean(W), Diferenca=colMeans(P)-mean(W)))
calib <- function(w, p){
  g <- cut(p, seq(0, 1, .2), include.lowest=TRUE)
  data.frame(intervalo=levels(g), previsto=as.numeric(tapply(p, g, mean)), observado=as.numeric(tapply(w,
        g, mean)), vitorias=as.numeric(tapply(w, g, sum)), ng=as.integer(table(g)))
}
cal <- lapply(seq_len(ncol(P)), function(i)calib(W, P[, i]))
names(cal) <- colnames(P)
tabela("4_12_calibracao_bt", cal$Bradley_Terry)
roc <- function(w, p){
  lim <- c(Inf, sort(unique(p), decreasing=TRUE), -Inf)
  cbind(FPR=sapply(lim, function(c)mean(p[w==0]>=c)), TPR=sapply(lim, function(c)mean(p[w==1]>=c)))
}
lista_roc <- list("Poisson" = as.data.frame(roc(W, pP)),
  "Normal independente" = as.data.frame(roc(W, pN)),
  "Bradley-Terry" = as.data.frame(roc(W, pBT)))
cores_roc <- c("darkgreen", "gray45", "darkorange")
linhas_roc <- c(3, 4, 2)
valores_auc <- c(auc(W, pP), auc(W, pN), auc(W, pBT))
legendas_roc <- paste0(names(lista_roc), " (AUC = ",
  formatC(valores_auc, format = "f", digits = 4, decimal.mark = ","), ")")
png(
  file.path(saida_figuras, "curvas_roc_modelos.png"),
  width = 2700,
  height = 2700,
  res = 300
)
par(
  mfrow = c(1, 1),
  pty = "s",
  mar = c(5, 5, 4, 2)
)
plot(
  c(0, 1),
  c(0, 1),
  type = "n",
  xlim = c(0, 1),
  ylim = c(0, 1),
  xaxs = "i",
  yaxs = "i",
  main = "Curvas ROC dos modelos",
  xlab = "Taxa de falsos positivos (1 - Especificidade)",
  ylab = "Taxa de verdadeiros positivos (Sensibilidade)"
)
abline(
  h = seq(0, 1, 0.2),
  v = seq(0, 1, 0.2),
  col = "gray90"
)
abline(
  a = 0,
  b = 1,
  col = "black",
  lty = 2,
  lwd = 1.5
)
for (i in seq_along(lista_roc)) {
  dados <- lista_roc[[i]]
  lines(
    dados$FPR,
    dados$TPR,
    type = "l",
    col = cores_roc[i],
    lty = linhas_roc[i],
    lwd = 2.5
  )
}
legend(
  "bottomright",
  legend = c(
    legendas_roc,
    "Referência (AUC = 0,5000)"
  ),
  col = c(
    cores_roc,
    "black"
  ),
  lty = c(
    linhas_roc,
    2
  ),
  lwd = 2.5,
  bty = "n",
  cex = 0.85
)
dev.off()

lista_curvas_calibracao <- list("Poisson" = cal$Poisson,
  "Normal independente" = cal$Normal, "Bradley-Terry" = cal$Bradley_Terry)
lista_curvas_calibracao <- lapply(lista_curvas_calibracao, function(d) {
  data.frame(Previsto = d$previsto[d$ng > 0], Observado = d$observado[d$ng > 0])
})
cores_modelos <- c("darkgreen", "gray45", "darkorange")
simbolos_modelos <- c(17, 15, 18)
linhas_modelos <- c(3, 4, 2)
png(
  file.path(saida_figuras, "curvas_calibracao_modelos.png"),
  width = 2400,
  height = 2400,
  res = 300
)
par(
  mfrow = c(1, 1),
  pty = "s",
  mar = c(5, 5, 4, 2)
)
plot(
  c(0, 1),
  c(0, 1),
  type = "n",
  xlim = c(0, 1),
  ylim = c(0, 1),
  xaxs = "i",
  yaxs = "i",
  main = "Curvas de calibração dos modelos",
  xlab = "Probabilidade média estimada",
  ylab = "Proporção observada de vitórias"
)
abline(
  h = seq(0, 1, 0.2),
  v = seq(0, 1, 0.2),
  col = "gray90",
  lty = 1
)
abline(
  a = 0,
  b = 1,
  col = "black",
  lty = 2,
  lwd = 2
)
for (i in seq_along(lista_curvas_calibracao)) {
  dados <- lista_curvas_calibracao[[i]]
  lines(
    dados$Previsto,
    dados$Observado,
    type = "b",
    col = cores_modelos[i],
    pch = simbolos_modelos[i],
    lty = linhas_modelos[i],
    lwd = 2,
    cex = 1.2
  )
}
legend(
  "bottomright",
  legend = c(
    names(lista_curvas_calibracao),
    "Calibração perfeita"
  ),
  col = c(
    cores_modelos,
    "black"
  ),
  pch = c(
    simbolos_modelos,
    NA
  ),
  lty = c(
    linhas_modelos,
    2
  ),
  lwd = 2,
  bty = "n",
  cex = 0.85
)
dev.off()

auxiliar("calibracao_poisson", cal$Poisson)
auxiliar("calibracao_normal", cal$Normal)

# 14. Comparação preditiva por bootstrap temporal (Seção 4.8)

pares <- list(c('Bradley_Terry','Poisson'), c('Bradley_Terry','Normal'), c('Poisson','Normal'))
nomes_pares <- vapply(pares, paste, collapse=' - ', FUN.VALUE=character(1))
perdaBS <- (P-W)^2
perdaLL <- -W*log(clip(P))-(1-W)*log1p(-clip(P))
difBS <- sapply(pares, function(z)perdaBS[, z[1]]-perdaBS[, z[2]])
difLL <- sapply(pares, function(z)perdaLL[, z[1]]-perdaLL[, z[2]])
auxiliar("diferencas_metricas", data.frame(comparacao=nomes_pares, delta_BS=colMeans(difBS), delta_LL=colMeans(difLL)))
datas <- seq(min(te$GAME_DATE), max(te$GAME_DATE), by='day')
nd <- length(datas)
stopifnot(nd==31)
indices_por_dia <- lapply(seq_along(datas), function(i)which(te$GAME_DATE==datas[i]))
reamostra <- function(L){
  inicios <- sample(seq_len(nd), size=ceiling(nd/L), replace=TRUE)
  ids <- as.vector(t(outer(inicios, 0:(L-1),'+')-1)%%nd+1)[seq_len(nd)]
  unlist(indices_por_dia[ids], use.names=FALSE)
}
B_blocos <- 5000L
set.seed(1997)
ICs <- do.call(rbind, lapply(c(1L, 3L, 7L), function(L){
      sims <- replicate(B_blocos, {
          ii <- reamostra(L)
          c(colMeans(difBS[ii, , drop=FALSE]), colMeans(difLL[ii, , drop=FALSE]))
      })
      q <- t(apply(sims, 1, quantile, c(.025, .975), na.rm=TRUE))
      data.frame(bloco=L, comparacao=rep(nomes_pares, 2), metrica=rep(c('Brier',
            'LogLoss'), each=3), delta=c(colMeans(difBS), colMeans(difLL)), IC_inf=q[,
          1], IC_sup=q[, 2])
}))
ICs$Contem_Zero <- ICs$IC_inf <= 0 & ICs$IC_sup >= 0
auxiliar("bootstrap_blocos_formato_longo", ICs)

IC_BS <- ICs[ICs$metrica == "Brier", c("bloco", "comparacao", "IC_inf", "IC_sup")]
IC_LL <- ICs[ICs$metrica == "LogLoss", c("bloco", "comparacao", "IC_inf", "IC_sup")]
names(IC_BS)[3:4] <- c("BS_inf", "BS_sup")
names(IC_LL)[3:4] <- c("LL_inf", "LL_sup")
IC_tabela <- merge(IC_BS, IC_LL, by = c("bloco", "comparacao"))
IC_tabela <- IC_tabela[order(IC_tabela$bloco, match(IC_tabela$comparacao, nomes_pares)), ]
tabela("4_13_bootstrap_temporal", IC_tabela)

# 15. Conferência dos arquivos e registro da sessão

writeLines(capture.output(sessionInfo()), file.path(saida, "sessionInfo.txt"))
figuras_esperadas <- c(
  "eda_distribuicao_temporal_partidas.png",
  "eda_histogramas_pontuacoes.png",
  "eda_boxplot_pontuacoes.png",
  "eda_dispersao_pontuacoes.png",
  "eda_aproveitamento_casa_fora.png",
  "eda_pontuacoes_treino_teste.png",
  "residuos_poisson_normal.png",
  "scale_location_poisson_normal.png",
  "simulacao_independencia_poisson_normal.png",
  "qqplot_bradley_terry.png",
  "curvas_roc_modelos.png",
  "curvas_calibracao_modelos.png"
)
stopifnot(all(file.exists(file.path(saida_figuras, figuras_esperadas))))
stopifnot(length(list.files(saida_tabelas, pattern = "^tabela_[34]_.*[.]csv$")) == 18)
auxiliar("conferencia_resultados", c(
  partidas = nrow(D), treino = nrow(tr), teste = nrow(te),
  spearman_classificacao = correlacao_final,
  acuracia_BT = M["Bradley_Terry", "Acuracia"],
  intervalos_incluem_zero = sum(ICs$Contem_Zero)
))















