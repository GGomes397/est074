library(readxl)
library(dplyr)
dados <- read_excel("C:/Users/Acer/Downloads/1929_Hubble.xlsx")
df<- dados|>
  filter(distance_estimation=="Star-based / Luminosity" )
unique(dados$distance_estimation)


df$r_Mpc <- as.numeric(df$r_Mpc)
df$v_km_s <- as.numeric(df$v_km_s)
summary(df)
#v_km_s
mean(df$v_km_s)
median(df$v_km_s)
sd(df$v_km_s)
var(df$v_km_s)
quartis_vel <- quantile(df$v_km_s, probs = c(0.25, 0.50, 0.75))
quartis_vel
barplot(df$v_km_s)
boxplot(df$v_km_s,  
        main = "Distribuição de velocidade radial da galáxia (em km/s)",
        ylab = "v_km_s",
        col = "gray90")

points(x = 1, y = mean(df$v_km_s), 
       col = "red", 
       pch = 1,   
       cex = 0.9)

hist(df$v_km_s, 
     prob = TRUE,             
     col = "gray90", 
     main = "Histograma e Curva de Densidade",
     xlab = "velocidade radial")

lines(density(df$v_km_s, na.rm = TRUE), 
      col = "red", 
      lwd = 2)

#r_mpc
mean(df$r_Mpc)
median(df$r_Mpc)
sd(df$r_Mpc)
var(df$r_Mpc)
quartis_dist <- quantile(df$r_Mpc, probs = c(0.25, 0.50, 0.75))
quartis_dist
barplot(df$r_Mpc)
boxplot(df$r_Mpc, 
        main = "Distribuição de distância (em megaparsecs, Mpc).",
        ylab = "r_Mpc",
        col = "gray90")

points(x = 1, y = mean(df$r_Mpc), 
       col = "red", 
       pch = 1,   
       cex = 0.9)

hist(df$r_Mpc, 
     prob = TRUE,             
     col = "gray90", 
     xlab = "distância")

lines(density(df$r_Mpc, na.rm = TRUE), 
      col = "blue", 
      lwd = 2)
#tabela dos valores 
# Função para calcular o resumo estatístico de um vetor numérico
tabela <- data.frame(
  Variavel     = c("v_km_s", "r_Mpc"),
  Media        = c(mean(df$v_km_s, na.rm = TRUE), mean(df$r_Mpc, na.rm = TRUE)),
  Variancia    = c(var(df$v_km_s, na.rm = TRUE),  var(df$r_Mpc, na.rm = TRUE)),
  DesvioPadrao = c(sd(df$v_km_s, na.rm = TRUE),   sd(df$r_Mpc, na.rm = TRUE)),
  Q1           = c(quartis_vel[1], quartis_dist[1]),
  Mediana      = c(quartis_vel[2], quartis_dist[2]),
  Q3           = c(quartis_vel[3], quartis_dist[3])
)


tabela[, -1] <- round(tabela[, -1], 2)
tabela
#aed entre as duas var
cov(x=df$v_km_s,y=df$r_Mpc)
cor(x=df$v_km_s,y=df$r_Mpc,method = "spearman")

#regressao
lm(df$v_km_s~df$r_Mpc)

plot(df$v_km_s~df$r_Mpc)
abline(lm(df$v_km_s~df$r_Mpc))

modelo <- lm(v_km_s ~ r_Mpc, data = df)
summary(modelo)
par(mfrow = c(2,2))
plot(modelo)

