library(readxl)
df <- read_excel("Beta.xlsx")
sum(as.numeric(is.na(df)))#contagem de na's
str(df)
 
head(df)
df$Months <- format(df$Month, "%B")
df$Ano <- format(df$Month, "%Y")
str(df)
summary(df)
#reproduizir pra todos as colunas 
nomes_acoes <- setdiff(colnames(df), c("Month", "Ano", "Mes", "Months","S&P 500"))
par(mfrow=c(2,4))
for (acao in nomes_acoes) {
  boxplot(df[[acao]] ~ df$Ano,
          col = "skyblue",
          main = paste("Retornos de", acao, "por Ano"),
          xlab = "Ano",
          ylab = "Retorno Mensal")
}
for (acao in nomes_acoes) {
  cat("Média ", mean(df[[acao]]),
      "\nVolatilidade da ação ",sd(df[[acao]]),"\n------\n")
}
pairs(df[2:8], main="Correlação entre as Ações",labels = nomes_acoes)

for (acao in nomes_acoes) {
  cat("Correlção entre S&P 500 ", acao,
      " ",cor(df[[acao]],df$`S&P 500`),"\n------\n")
}
lm(df$`S&P 500`~df$Microsoft + df$`Exxon Mobil` + df$Caterpillar +
     df$`Johnson & Johnson`+ df$Sandisk +df$Qualcomm +df$`Procter & Gamble` +
     df$`McDonald's`)
lm(df$`S&P 500`~df$Microsoft)
lm(df$`S&P 500`~df$`Exxon Mobil`)
lm(df$`S&P 500`~df$Caterpillar)
lm(df$`S&P 500`~df$`Johnson & Johnson`)
lm(df$`S&P 500`~df$`McDonald's`)
lm(df$`S&P 500`~df$Sandisk)
lm(df$`S&P 500`~df$Qualcomm)
a <- lm(df$`S&P 500`~df$`Procter & Gamble`)
sum(lm(df$`S&P 500`~df$Microsoft + df$`Exxon Mobil` + df$Caterpillar +
         df$`Johnson & Johnson`+ df$Sandisk +df$Qualcomm +df$`Procter & Gamble` +
         df$`McDonald's`)$coefficients)

b <- summary(a)
b$r.squared
