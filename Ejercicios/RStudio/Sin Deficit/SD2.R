# -------------------- FUNCION EOQ --------------------
eoq <- function(D, S, H){
  Q <- sqrt((2 * D * S) / H)
  return(Q)
}

# -------------------- DATOS --------------------------
D <- 24000
S <- 120
H <- 1.5

# -------------------- CALCULO ------------------------
Q2 <- eoq(D,S,H)
print(Q2)

# -------------------- GRAFICA ------------------------
Q <- seq(1, Q2*3, length.out = 300)
CT <- (D/Q)*S + (Q/2)*H

plot(Q, CT, type="l", lwd=2,
     xlab="Cantidad Q",
     ylab="Costo Total",
     main="EOQ sin déficit - Ejercicio 2")

abline(v=Q2, col="red", lwd=2)
text(Q2, max(CT)*0.9, paste("EOQ =", round(Q2,2)), col="red")
