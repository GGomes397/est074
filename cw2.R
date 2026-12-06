x <- matrix(c(30,20,60,80,40,50,60,30,70,60),
            nrow =10,ncol = 1,byrow = FALSE)
x
Y <-  matrix(c(73,50,128,170,87,108,135,69,148,132),
             nrow =10,ncol = 1,byrow = FALSE)
Y
X <- matrix(c(1,1,1,1,1,1,1,1,1,1,30,20,60,80,40,50,60,30,70,60),
            nrow =10,ncol = 2,byrow = FALSE)
X
#b
sxx <- solve(t(X)%*%X) #calculei a inversa de x´x depois do produto 
sxx
sxx <- round(sxx, digits = 4)

syx <- t(X)%*%Y
syx
hat_b <-sxx%*%syx
hat_b
#c
sx <- t(x)%*%x
sx
sxy <- t(x)%*%Y
sxy
hat_b1 <- sx%*%sxy
hat_b
#d
qtx <- matrix(c(30,20,60,80,40,50,60,30,70,60,0,0,0,0,0,1,1,1,1,1),
                   nrow =10,ncol = 2,byrow = FALSE)
qtx
qxx <- t(qtx)%*%qtx
qxx
qxy