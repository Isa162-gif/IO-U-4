# -------------------- FUNCION EOQ --------------------
eoq <- function(D, S, H){
  Q <- sqrt((2 * D * S) / H)
  return(Q)
}

# -------------------- DATOS --------------------------
D <- 6000
S <- 80
H <- 3

# -------------------- CALCULO ------------------------
Q3 <- eoq(D,S,H)
print(Q3)

# -------------------- GRAFICA ------------------------
Q <- seq(1, Q3*3, length.out = 300)
CT <- (D/Q)*S + (Q/2)*H

plot(Q, CT, type="l", lwd=2,
     xlab="Cantidad Q",
     ylab="Costo Total",
     main="EOQ sin déficit - Ejercicio 3")

abline(v=Q3, col="red", lwd=2)
text(Q3, max(CT)*0.9, paste("EOQ =", round(Q3,2)), col="red")
