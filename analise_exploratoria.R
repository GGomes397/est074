
library(readxl)


dados <- read_excel("DATA/2026_Ricardocruz.xlsx", sheet = "Data")

dados <- as.data.frame(dados)

dados$Viewssub <- dados$Viewsub

str(dados)
dados$Metalhero
#na's
print(colSums(is.na(dados)))

# ------------------------------------------------------------------------------
# 3. ANÁLISE DESCRITIVA DAS VARIÁVEIS QUALITATIVAS (CONTAGENS E PROPORÇÕES)
# ------------------------------------------------------------------------------
# Selecionamos as variáveis qualitativas relevantes para caracterização dos vídeos:
# - Studio:    gravado em estúdio (No / Yes)
# - Pandemic:  postado durante a pandemia de Covid-19 (No / Yes)
# - Category:  subgênero tokusatsu (Henshin hero, Kamen rider, Metal hero, Super sentai)
# - Metalhero: indicador binário de Metal hero (No / Yes)
# - Broadcast: emissora brasileira da exibição original (Bandeirantes, Manchete, Record)
vars_qualitativas <- c("Studio", "Pandemic", "Category", "Metalhero", "Broadcast")

# Função auxiliar para montar tabela com Contagem Absoluta (n) e Proporção (%)
resumo_qualitativo <- function(vetor, nome_var) {
  contagem  <- table(vetor, useNA = "ifany")
  proporcao <- prop.table(contagem) * 100
  tab <- data.frame(
    Variavel      = nome_var,
    Categoria     = names(contagem),
    Contagem      = as.integer(contagem),
    Proporcao_pct = round(as.numeric(proporcao), 2),
    stringsAsFactors = FALSE
  )
  return(tab)
}

# Aplica a função a todas as variáveis qualitativas e imprime o resultado consolidado
lista_qual <- lapply(vars_qualitativas, function(v) resumo_qualitativo(dados[[v]], v))
tabela_qualitativas <- do.call(rbind, lista_qual)


cat("TABELA DESCRITIVA - VARIÁVEIS QUALITATIVAS (CONTAGENS E PROPORÇÕES)\n")
cat("==============================================================================\n")
print(tabela_qualitativas, row.names = FALSE)

# Também inspecionamos a frequência das séries homenageadas (Label):
# Notam-se 15 séries distintas para 29 vídeos (Jaspion lidera com 7 vídeos = 24,14%),
# enquanto 10 séries aparecem uma única vez (quase identificadores individuais).
cat("\nDistribuição de vídeos por série homenageada (Label):\n")
print(sort(table(dados$Label), decreasing = TRUE))

# ------------------------------------------------------------------------------
# 4. ANÁLISE DESCRITIVA DAS VARIÁVEIS QUANTITATIVAS
# ------------------------------------------------------------------------------
# Conforme o roteiro do trabalho, calculamos para cada variável quantitativa:
# Média, Mediana, 1º Quartil (Q1), 3º Quartil (Q3), Mínimo, Máximo,
# Desvio Padrão (DP) e Coeficiente de Variação em percentual (CV% = 100 * DP / Média).

vars_quantitativas <- c(
  "Viewssub",   # Variável resposta: visualizações / inscritos
  "Lifetime",   # Tempo de exposição do vídeo no canal (em dias)
  "Length",     # Duração do videoclipe (em segundos)
  "Likes",      # Número de curtidas (em milhares)
  "Comments",   # Número total de comentários
  "Singers",    # Número de cantores/intérpretes creditados
  "Year",       # Ano de lançamento original da série no Japão
  "Views",      # Total de visualizações (apenas descritivo; excluída da regressão)
  "Likesviews"  # Razão curtidas/visualizações (apenas descritivo; excluída da regressão)
)

# Função para calcular as oito estatísticas exigidas em um único vetor numérico
resumo_quantitativo <- function(x) {
  q <- quantile(x, probs = c(0.25, 0.75), na.rm = TRUE, names = FALSE)
  media <- mean(x, na.rm = TRUE)
  dp    <- sd(x, na.rm = TRUE)
  c(
    Media   = media,
    Mediana = median(x, na.rm = TRUE),
    Q1      = q[1],
    Q3      = q[2],
    Minimo  = min(x, na.rm = TRUE),
    Maximo  = max(x, na.rm = TRUE),
    DP      = dp,
    CV_pct  = (dp / media) * 100
  )
}

# Constrói a matriz de medidas descritivas e arredonda para 3 casas decimais
mat_quant <- t(sapply(dados[, vars_quantitativas], resumo_quantitativo))
tabela_quantitativas <- data.frame(
  Variavel = rownames(mat_quant),
  round(mat_quant, 3),
  row.names = NULL
)

cat("\n==============================================================================\n")
cat("TABELA DESCRITIVA - VARIÁVEIS QUANTITATIVAS\n")
cat("==============================================================================\n")
print(tabela_quantitativas, row.names = FALSE)

# ------------------------------------------------------------------------------
# 5. IDENTIFICAÇÃO OBJETIVA DE VALORES ATÍPICOS (CRITÉRIO DE TUKEY: 1,5 * IIQ)
# ------------------------------------------------------------------------------
cat("\n==============================================================================\n")
cat("IDENTIFICAÇÃO DE VALORES ATÍPICOS (OUTLIERS UNIVARIADOS - REGRA DE TUKEY)\n")
cat("==============================================================================\n")
for (v in c("Viewssub", "Lifetime", "Length", "Likes", "Comments", "Singers", "Year")) {
  x   <- dados[[v]]
  q1  <- quantile(x, 0.25, names = FALSE)
  q3  <- quantile(x, 0.75, names = FALSE)
  iiq <- q3 - q1
  lim_inf <- q1 - 1.5 * iiq
  lim_sup <- q3 + 1.5 * iiq
  idx_out <- which(x < lim_inf | x > lim_sup)
  if (length(idx_out) > 0) {
    cat(sprintf("- %s: %d valor(es) atípico(s) nas linhas [%s] -> Séries: %s | Valores: %s\n",
                v, length(idx_out),
                paste(idx_out, collapse = ", "),
                paste(dados$Label[idx_out], collapse = ", "),
                paste(round(x[idx_out], 2), collapse = ", ")))
  } else {
    cat(sprintf("- %s: nenhum outlier univariado pelo critério 1,5*IIQ.\n", v))
  }
}

# ------------------------------------------------------------------------------
# 6. ANÁLISE GRÁFICA EM R BASE - PARTE A: VARIÁVEIS QUALITATIVAS
# ------------------------------------------------------------------------------
# Salvamos a configuração gráfica original do dispositivo para restaurar ao final
op_original <- par(no.readonly = TRUE)

# 6.1 Painel 2x2 com Gráficos de Barras (contagens e percentuais das qualitativas)
par(mfrow = c(2, 2), mar = c(4.5, 4.5, 3.2, 1.5), cex.main = 0.95, cex.axis = 0.85)

# (a) Gráfico de barras para Studio
tab_studio <- table(ifelse(dados$Studio == "Yes", "Sim (Estúdio)", "Não (Caseiro/Live)"))
bp1 <- barplot(
  tab_studio,
  col    = c("#B0C4DE", "#2B5C8F"),   # Azul claro e azul escuro institucional
  ylim   = c(0, max(tab_studio) * 1.22),
  main   = "Gravação em Estúdio (Studio)",
  ylab   = "Frequência absoluta (vídeos)",
  las    = 1                           # Rótulos do eixo Y na horizontal
)
bp1
# Adiciona contagem e percentual no topo de cada barra
text(
  x      = bp1,
  y      = tab_studio,
  labels = sprintf("%d (%.1f%%)", tab_studio, prop.table(tab_studio) * 100),
  pos    = 3,
  cex    = 0.85,
  font   = 2
)

# (b) Gráfico de barras para Pandemic
tab_pand <- table(ifelse(dados$Pandemic == "Yes", "Sim (Pandemia)", "Não (Fora)"))
bp2 <- barplot(
  tab_pand,
  col    = c("#6BAED6", "#D95F02"),
  ylim   = c(0, max(tab_pand) * 1.22),
  main   = "Postado na Pandemia de Covid-19",
  ylab   = "Frequência absoluta (vídeos)",
  las    = 1
)
text(
  x      = bp2,
  y      = tab_pand,
  labels = sprintf("%d (%.1f%%)", tab_pand, prop.table(tab_pand) * 100),
  pos    = 3,
  cex    = 0.85,
  font   = 2
)

# (c) Gráfico de barras para Category (ordenado de forma decrescente)
tab_cat <- sort(table(dados$Category), decreasing = TRUE)
bp3 <- barplot(
  tab_cat,
  col       = c("#2B5C8F", "#4EB3D3", "#7BCCC4", "#BAE4BC"),
  ylim      = c(0, max(tab_cat) * 1.25),
  main      = "Subgênero Tokusatsu (Category)",
  ylab      = "Frequência absoluta (vídeos)",
  cex.names = 0.8,
  las       = 1
)
text(
  x      = bp3,
  y      = tab_cat,
  labels = sprintf("%d (%.1f%%)", tab_cat, prop.table(tab_cat) * 100),
  pos    = 3,
  cex    = 0.8,
  font   = 2
)

# (d) Gráfico de barras para Broadcast (emissora original no Brasil)
nomes_tv <- gsub("Rede ", "", dados$Broadcast)
tab_tv   <- sort(table(nomes_tv), decreasing = TRUE)
bp4 <- barplot(
  tab_tv,
  col    = c("#2B5C8F", "#6BAED6", "#CCCCCC"),
  ylim   = c(0, max(tab_tv) * 1.25),
  main   = "Emissora Original no Brasil (Broadcast)",
  ylab   = "Frequência absoluta (vídeos)",
  las    = 1
)
text(
  x      = bp4,
  y      = tab_tv,
  labels = sprintf("%d (%.1f%%)", tab_tv, prop.table(tab_tv) * 100),
  pos    = 3,
  cex    = 0.85,
  font   = 2
)

# 6.2 Gráficos de Setores (opcionais pelo roteiro, úteis para visualizar fatias)
par(mfrow = c(1, 2), mar = c(2, 2, 3, 2))
rotulos_cat <- sprintf("%s\n(%.1f%%)", names(tab_cat), prop.table(tab_cat) * 100)
pie(
  tab_cat,
  labels = rotulos_cat,
  col    = c("#2B5C8F", "#4EB3D3", "#7BCCC4", "#BAE4BC"),
  main   = "Proporção por Subgênero (Category)",
  cex    = 0.82
)

rotulos_tv <- sprintf("%s\n(%.1f%%)", names(tab_tv), prop.table(tab_tv) * 100)
pie(
  tab_tv,
  labels = rotulos_tv,
  col    = c("#2B5C8F", "#6BAED6", "#CCCCCC"),
  main   = "Proporção por Emissora (Broadcast)",
  cex    = 0.82
)

# ------------------------------------------------------------------------------
# 7. ANÁLISE GRÁFICA EM R BASE - PARTE B: VARIÁVEL RESPOSTA (Viewssub)
# ------------------------------------------------------------------------------
# Painel 1x2 dedicado à variável resposta Viewssub: Histograma + Box-plot
# Evidencia a forte assimetria positiva (média = 2,18 > mediana = 1,30; CV = 139,9%)
# e os dois valores extremos: Kamen Rider Black RX (15,86) e Jaspion Symphony (7,39).
par(mfrow = c(1, 2), mar = c(4.5, 4.5, 3.2, 1.2))

# (a) Histograma em escala de densidade + curva kernel + média e mediana
hist(
  dados$Viewssub,
  breaks = "FD",                        # Regra de Freedman-Diaconis para classes
  prob   = TRUE,                        # Eixo Y em densidade de probabilidade
  col    = "gray88",
  border = "gray40",
  main   = "Histograma e Densidade de Viewssub",
  xlab   = "Viewssub (Visualizações / Inscritos)",
  ylab   = "Densidade",
  las    = 1
)
# Sobrepõe estimativa não-paramétrica de densidade (truncada em >= 0)
dens_y <- density(dados$Viewssub, from = 0)
lines(dens_y, col = "#2B5C8F", lwd = 2.2)
# Linhas verticais indicando Média (vermelho contínuo) e Mediana (azul tracejado)
abline(v = mean(dados$Viewssub),   col = "firebrick", lwd = 2, lty = 1)
abline(v = median(dados$Viewssub), col = "darkgreen", lwd = 2, lty = 2)
legend(
  "topright",
  legend = c(
    "Densidade empírica",
    sprintf("Média (%.2f)", mean(dados$Viewssub)),
    sprintf("Mediana (%.2f)", median(dados$Viewssub))
  ),
  col = c("#2B5C8F", "firebrick", "darkgreen"),
  lwd = 2,
  lty = c(1, 1, 2),
  bty = "n",
  cex = 0.8
)

# (b) Box-plot vertical de Viewssub com média e anotação dos outliers
boxplot(
  dados$Viewssub,
  col    = "#DCE6F2",
  border = "#2B5C8F",
  pch    = 19,
  outcol = "firebrick",
  main   = "Box-plot da Variável Resposta (Viewssub)",
  ylab   = "Viewssub (Visualizações / Inscritos)",
  las    = 1
)
# Plota o ponto correspondente à média aritmética sobre o box-plot
points(x = 1, y = mean(dados$Viewssub), col = "firebrick", pch = 18, cex = 1.5)
# Identifica textualmente os dois vídeos com valores mais extremos
idx_top2 <- order(dados$Viewssub, decreasing = TRUE)[1:2]
text(
  x      = rep(1.04, 2),
  y      = dados$Viewssub[idx_top2],
  labels = sprintf("Obs.%d (%s: %.2f)", idx_top2, dados$Label[idx_top2], dados$Viewssub[idx_top2]),
  pos    = 4,
  cex    = 0.78,
  col    = "firebrick"
)
legend(
  "topleft",
  legend = c("Média", "Outliers (> Q3 + 1,5 IIQ)"),
  col    = c("firebrick", "firebrick"),
  pch    = c(18, 19),
  bty    = "n",
  cex    = 0.8
)

# ------------------------------------------------------------------------------
# 8. ANÁLISE GRÁFICA EM R BASE - PARTE C: PREDITORAS QUANTITATIVAS
# ------------------------------------------------------------------------------
# 8.1 Painel 2x3 de Histogramas com curva de densidade para as 6 preditoras candidatas
pred_quant <- c("Likes", "Comments", "Length", "Lifetime", "Singers", "Year")
rotulos_pq <- c(
  Likes    = "Curtidas (milhares)",
  Comments = "Número de Comentários",
  Length   = "Duração do Vídeo (s)",
  Lifetime = "Tempo no Canal (dias)",
  Singers  = "Nº de Cantores Creditados",
  Year     = "Ano da Série no Japão"
)

par(mfrow = c(2, 3), mar = c(4.2, 4.2, 3.0, 1.0))
for (v in pred_quant) {
  x <- dados[[v]]
  hist(
    x,
    prob   = TRUE,
    col    = "gray90",
    border = "gray45",
    main   = paste("Histograma:", v),
    xlab   = rotulos_pq[[v]],
    ylab   = "Densidade",
    las    = 1
  )
  lines(density(x), col = "#2B5C8F", lwd = 2)
  abline(v = mean(x),   col = "firebrick", lwd = 1.6, lty = 1)
  abline(v = median(x), col = "darkgreen", lwd = 1.6, lty = 2)
}

# 8.2 Painel 2x3 de Box-plots com marcação da média (ponto vermelho)
par(mfrow = c(2, 3), mar = c(3.5, 4.2, 3.0, 1.0))
for (v in pred_quant) {
  x <- dados[[v]]
  boxplot(
    x,
    col    = "#E8EEF5",
    border = "#2B5C8F",
    pch    = 19,
    outcol = "firebrick",
    main   = paste("Box-plot:", v),
    ylab   = rotulos_pq[[v]],
    las    = 1
  )
  # Marca a média para comparar visualmente simetria (média vs. linha da mediana)
  points(x = 1, y = mean(x), col = "firebrick", pch = 18, cex = 1.4)
}

# ------------------------------------------------------------------------------
# 9. ANÁLISE GRÁFICA EM R BASE - PARTE D: RELAÇÃO ENTRE Viewssub E QUALITATIVAS
# ------------------------------------------------------------------------------
# Painel 2x2 de Box-plots condicionais + pontos individuais (stripchart com jitter)
# Permite verificar se o nível médio/mediano de Viewssub muda entre categorias.
par(mfrow = c(2, 2), mar = c(4.5, 4.5, 3.0, 1.0))

# (a) Viewssub por Studio
boxplot(
  Viewssub ~ Studio, data = dados,
  col = c("#B0C4DE", "#6BAED6"), main = "Viewssub por Gravação em Estúdio",
  xlab = "Gravado em Estúdio", ylab = "Viewssub", las = 1
)
stripchart(
  Viewssub ~ Studio, data = dados,
  method = "jitter", jitter = 0.12, vertical = TRUE, add = TRUE,
  pch = 19, cex = 0.75, col = adjustcolor("black", alpha.f = 0.65)
)

# (b) Viewssub por Pandemic
boxplot(
  Viewssub ~ Pandemic, data = dados,
  col = c("#A1D99B", "#FDAE6B"), main = "Viewssub por Período da Pandemia",
  xlab = "Postado na Pandemia", ylab = "Viewssub", las = 1
)
stripchart(
  Viewssub ~ Pandemic, data = dados,
  method = "jitter", jitter = 0.12, vertical = TRUE, add = TRUE,
  pch = 19, cex = 0.75, col = adjustcolor("black", alpha.f = 0.65)
)

# (c) Viewssub por Category
boxplot(
  Viewssub ~ Category, data = dados,
  col = "#DCE6F2", main = "Viewssub por Subgênero (Category)",
  xlab = "", ylab = "Viewssub", cex.axis = 0.78, las = 1
)
stripchart(
  Viewssub ~ Category, data = dados,
  method = "jitter", jitter = 0.12, vertical = TRUE, add = TRUE,
  pch = 19, cex = 0.75, col = adjustcolor("black", alpha.f = 0.65)
)

# (d) Viewssub por Broadcast
dados$Broadcast_curto <- gsub("Rede ", "", dados$Broadcast)
boxplot(
  Viewssub ~ Broadcast_curto, data = dados,
  col = "#DCE6F2", main = "Viewssub por Emissora (Broadcast)",
  xlab = "Emissora Original", ylab = "Viewssub", las = 1
)
stripchart(
  Viewssub ~ Broadcast_curto, data = dados,
  method = "jitter", jitter = 0.12, vertical = TRUE, add = TRUE,
  pch = 19, cex = 0.75, col = adjustcolor("black", alpha.f = 0.65)
)

# ------------------------------------------------------------------------------
# 10. ANÁLISE GRÁFICA EM R BASE - PARTE E: DISPERSÃO E CORRELAÇÃO COM Viewssub
# ------------------------------------------------------------------------------
# 10.1 Painel 2x3 de Gráficos de Dispersão (Viewssub vs. cada preditora quantitativa)
# Inclui reta de mínimos quadrados simples, correlação de Pearson (r) e rótulo das
# observações extremas (Obs. 3 = RX e Obs. 5 = Jaspion / Space Wolf Symphony).
par(mfrow = c(2, 3), mar = c(4.5, 4.5, 3.0, 1.2))

for (v in pred_quant) {
  x <- dados[[v]]
  y <- dados$Viewssub
  r_val <- cor(x, y, method = "pearson")

  plot(
    x, y,
    pch  = 19,
    col  = adjustcolor("#2B5C8F", alpha.f = 0.80),
    cex  = 1.1,
    main = sprintf("Viewssub vs. %s (r = %.2f)", v, r_val),
    xlab = rotulos_pq[[v]],
    ylab = "Viewssub",
    las  = 1
  )
  # Reta de regressão linear simples marginal
  abline(lm(y ~ x), col = "firebrick", lwd = 2)

  # Destaca as observações 3 (Kamen Rider Black RX) e 5 (Space Wolf Symphony)
  # Ajusta pos dinamicamente (direita=4 se perto da borda esquerda; esquerda=2 se à direita)
  points(x[c(3, 5)], y[c(3, 5)], col = "firebrick", pch = 1, cex = 1.7, lwd = 2)
  pos_dinamico <- ifelse(x[c(3, 5)] > mean(range(x)), 2, 4)
  text(
    x      = x[c(3, 5)],
    y      = y[c(3, 5)],
    labels = c("RX (3)", "Jaspion (5)"),
    pos    = pos_dinamico,
    cex    = 0.75,
    col    = "firebrick"
  )
}

# 10.2 Matriz de Correlação de Pearson e Mapa de Calor 100% em R Base
vars_cor <- c("Viewssub", "Likes", "Comments", "Length", "Lifetime", "Singers", "Year")
mat_cor  <- cor(dados[, vars_cor], method = "pearson")

cat("\n==============================================================================\n")
cat("MATRIZ DE CORRELAÇÃO LINEAR DE PEARSON (RESPOSTA E PREDITORAS QUANTITATIVAS)\n")
cat("==============================================================================\n")
print(round(mat_cor, 4))

# Mapa de calor (heatmap) da matriz de correlação construído apenas com image() e text()
par(mfrow = c(1, 1), mar = c(5.5, 5.5, 3.5, 2.0))
paleta_cor <- colorRampPalette(c("#B2182B", "#F7F7F7", "#2166AC"))(100)
n_v <- ncol(mat_cor)

# Inverter a ordem das linhas na plotagem deixa a diagonal principal do canto
# superior esquerdo ao canto inferior direito, como em uma tabela tradicional
mat_plot <- t(mat_cor[n_v:1, ])

image(
  x    = 1:n_v,
  y    = 1:n_v,
  z    = mat_plot,
  zlim = c(-1, 1),
  col  = paleta_cor,
  axes = FALSE,
  xlab = "",
  ylab = "",
  main = "Mapa de Calor das Correlações de Pearson (R Base)"
)
axis(1, at = 1:n_v, labels = colnames(mat_cor), las = 2, cex.axis = 0.9)
axis(2, at = 1:n_v, labels = rev(colnames(mat_cor)), las = 1, cex.axis = 0.9)
box()

# Escreve o valor numérico exato de cada correlação dentro de cada célula
for (i in 1:n_v) {
  for (j in 1:n_v) {
    valor_celula <- mat_plot[i, j]
    cor_texto    <- ifelse(abs(valor_celula) > 0.65, "white", "black")
    text(i, j, labels = sprintf("%.2f", valor_celula), col = cor_texto, font = 2, cex = 0.85)
  }
}

# 10.3 Matriz de Dispersão Pareada (pairs) com correlação no painel superior
painel_cor <- function(x, y, digits = 2, ...) {
  usr <- par("usr")
  on.exit(par(usr = usr))
  par(usr = c(0, 1, 0, 1))
  r <- cor(x, y)
  txt <- sprintf("r = %.2f", r)
  text(0.5, 0.5, txt, cex = 0.9 + 0.5 * abs(r),
       col = ifelse(abs(r) > 0.70, "firebrick", "#2B5C8F"), font = 2)
}

pairs(
  dados[, vars_cor],
  lower.panel = function(x, y, ...) {
    points(x, y, pch = 19, col = adjustcolor("#2B5C8F", alpha.f = 0.7), cex = 0.8)
    abline(lm(y ~ x), col = "firebrick", lwd = 1.3)
  },
  upper.panel = painel_cor,
  main        = "Matriz de Dispersão e Correlações entre Variáveis Quantitativas"
)

# Restaura os parâmetros gráficos originais da sessão do R
par(op_original)

# ==============================================================================
# SÍNTESE DOS ACHADOS DA ANÁLISE EXPLORATÓRIA:
# 1. Assimetria acentuada: Viewssub (CV = 139,9%), Likes (CV = 109,7%) e
#    Comments (CV = 133,9%) apresentam forte assimetria positiva, com médias
#    substancialmente superiores às medianas.
# 2. Valores atípicos marcantes:
#    - Obs. 3 (Kamen Rider Black RX): maior engajamento do canal (Viewssub = 15,86;
#      Likes = 57 mil; Comments = 3.015), embora duração típica (204 s).
#    - Obs. 5 (The Space Wolf Symphony - Jaspion): especial sinfônico com 4 cantores
#      e 753 s (12m33s, muito acima da faixa típica de 162-282 s dos demais vídeos),
#      acumulando o recorde absoluto de comentários (7.165) e 55 mil curtidas.
# 3. Relações lineares e alerta de multicolinearidade:
#    - Likes apresenta fortíssima associação linear positiva com Viewssub (r = 0,93).
#    - Comments correlaciona-se fortemente tanto com Likes (r = 0,89) quanto com
#      Length (r = 0,87), prenunciando multicolinearidade severa no modelo completo.
# 4. Variáveis qualitativas: predominância de gravações em estúdio (82,8%), séries
#    exibidas na Rede Manchete (79,3% — apenas 1 vídeo da Rede Record: Spectreman)
#    e subgênero Metal hero (55,2%).
# ==============================================================================


# é geisi na par4ada 
tirar <- c( "Pandemic", "Category", "Broadcast","link","Link","Broadcast_curto",
            "Posted","Collected","Comments","Likes","Likesviews","Seriejp","Timespan",
            "Video", "Label","Seriebr","Viewssub")
x <- dados[,!names(dados)%in%tirar]
str(x)

x$Studio<- ifelse(x$Studio == "Yes", 1, 0)
x$Metalhero <- ifelse(x$Metalhero == "Yes", 1, 0)
x
#aparentemente se eu estiver calculando a matriz de correlação do fazendo w'w
#como eu to fazendo a decomposição espectral eu preciso de uma matriz quadrada 
#então por isso R 
r <- cor(x)
r
lambda <- eigen(r)$values
lambda <- round(lambda,2)
lambda
#como os valores dos autovalores de metalhero,year e studio estão acendendo alerata de multicolienearidade
e <- eigen(r)$vector
e <- round(e,3)
e
#verificando a multicoliearidade
k <- max(lambda)/min(lambda)
k
#por esse teste nós temos ausência de multicolinnearidade 
k_j <- max(lambda)/lambda
k_j
#safe 
#pela svd 
t <-svd(x)$v
t
u <- svd(x)$d
u
n <- max(u)/u
n
which(n>30)
vif <- sum()