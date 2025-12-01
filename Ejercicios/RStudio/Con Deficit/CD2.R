# -------------------- FUNCION --------------------
eoq_shortage <- function(D, S, H, P){
  Q <- sqrt((2*D*S/H) * ((H+P)/P))
  return(Q)
}

# -------------------- DATOS ----------------------
D <- 12000
S <- 90
H <- 2
P <- 10

# -------------------- CALCULO --------------------
Q5 <- eoq_shortage(D,S,H,P)
print(Q5)

# -------------------- GRAFICA --------------------
Q <- seq(1, Q5*3, length.out = 300)
CT <- (D/Q)*S + (Q/2)*H

plot(Q, CT, type="l", lwd=2,
     xlab="Cantidad Q",
     ylab="Costo Total",
     main="EOQ con déficit - Ejercicio 5")

abline(v=Q5, col="red", lwd=2)
text(Q5, max(CT)*0.9, paste("Q* =", round(Q5,2)), col="red")
