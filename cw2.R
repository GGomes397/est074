x <- c(30,20,60,80,40,50,60,30,70,60)
y <- c(73,50,128,170,87,108,135,69,148,132)
#calcu
sxx <- t(x)%*%y
sxx
syx <- t(x)%*%x
hat_b1 <- as.numeric(sxx/syx)
hat_b1
e <- y-(hat_b1*x)
