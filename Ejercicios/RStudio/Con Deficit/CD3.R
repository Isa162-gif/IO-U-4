# -------------------- FUNCION --------------------
eoq_shortage <- function(D, S, H, P){
  Q <- sqrt((2*D*S/H) * ((H+P)/P))
  return(Q)
}

# -------------------- DATOS ----------------------
D <- 4000
S <- 70
H <- 4
P <- 20

# -------------------- CALCULO --------------------
Q6 <- eoq_shortage(D,S,H,P)
print(Q6)

# -------------------- GRAFICA --------------------
Q <- seq(1, Q6*3, length.out = 300)
CT <- (D/Q)*S + (Q/2)*H

plot(Q, CT, type="l", lwd=2,
     xlab="Cantidad Q",
     ylab="Costo Total",
     main="EOQ con déficit - Ejercicio 6")

abline(v=Q6, col="red", lwd=2)
text(Q6, max(CT)*0.9, paste("Q* =", round(Q6,2)), col="red")
