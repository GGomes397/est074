library(dplyr)
library(readxl)
library(tidyverse)
library(ggplot2)
library(viridis)
cores <- viridis(52)
dados <- read_excel("C:/Users/Acer/Downloads/2013_Leptinariaunilamellata.xlsx")
#resumo ; Nesse trabalho o nosso objetivo é analisar a relação entre o número de filhotes
#liberados elas condições experimentais 
#palavras chave : - Regressão linear - Anova  -Análise exploratória
# Introdução : O estudo tem como objetivo analizar o que acontece na com a concha das lesmas  
#  Leptinaria unilamellata em condições climáticas diferentes o objetivo deste
#tabalho é avaliar através das técnicas 
dados$Group <- as.factor(dados$Group)
dim(dados)
summary(dados)


hist(dados$Offspring, 
     prob = TRUE,             
     col = "gray90", 
     main = "Histograma e Curva de Densidade",
     xlab = "Offspring")

lines(density(dados$Offspring, na.rm = TRUE), 
      col = "red", 
      lwd = 2)

table(dados$Group)
cat("SUmário por grupos:\n",tapply(dados$Offspring, dados$Group, summary))
#média por grupos
cat("MÉDIA POR GRUPOS:\n",tapply(dados$Offspring, dados$Group, mean))
cat("vARIÂNCIA POR GRUPOS:\n",tapply(dados$Offspring, dados$Group, var))
#bosxplot
#Offspring pelo Group
boxplot(
  Offspring ~ Group,
  data = dados,
  col = "gray",
  main = "Offspring por grupos",
  xlab = "",
  ylab = "Offspring",
  cex.main = 0.9,
  las = 1
)
stripchart(
  Offspring ~ Group,
  data = dados,
  method = "jitter",
  jitter = 0.2,
  pch = 19,
  cex = 0.6,
  col = adjustcolor("black", alpha.f = 0.9),
  vertical = TRUE,
  add = TRUE
)
#Quando olhamos a médias e variância por grupos nós esperavamos que teriamos um 
#boxplot mas homogêneo no Grupo A porém quando plotamos o boxplot isso não parecia comunicar com 
#a ecpectativa então analisamos o intervalo interquartil e a mediana e encontramos 
cat("MEDIANA POR GRUPOS:\n",tapply(dados$Offspring, dados$Group, median))
cat("IQR POR GRUPOS:\n",tapply(dados$Offspring, dados$Group, IQR))
#O 

modelo <- lm(dados$Offspring~dados$Group)
summary(modelo)
plot(modelo$residuals)
abline(h=mean(modelo$residuals))
#breve analise do residuo 
qqnorm(modelo$residuals)
qqline(modelo$residuals)
ks.test(modelo$residuals,"pnorm",
        mean=mean(modelo$residuals),sd=sd(modelo$residuals))

