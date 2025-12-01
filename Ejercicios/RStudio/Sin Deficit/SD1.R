# -------------------- FUNCION EOQ --------------------
eoq <- function(D, S, H){
  Q <- sqrt((2 * D * S) / H)
  return(Q)
}

# -------------------- DATOS --------------------------
D <- 10000
S <- 50
H <- 2

# -------------------- CALCULO EOQ --------------------
Q1 <- eoq(D,S,H)
print(Q1)

# -------------------- GRAFICA ------------------------
Q <- seq(1, Q1*3, length.out = 300)
CT <- (D/Q)*S + (Q/2)*H

plot(Q, CT, type="l", lwd=2,
     xlab="Cantidad Q",
     ylab="Costo Total",
     main="EOQ sin déficit - Ejercicio 1")

abline(v=Q1, col="red", lwd=2)
text(Q1, max(CT)*0.9, paste("EOQ =", round(Q1,2)), col="red")
