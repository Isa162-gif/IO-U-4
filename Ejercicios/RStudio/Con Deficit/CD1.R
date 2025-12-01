# -------------------- FUNCION EOQ CON DÉFICIT --------------------
eoq_shortage <- function(D, S, H, P){
  Q <- sqrt((2*D*S/H) * ((H+P)/P))
  return(Q)
}

# -------------------- DATOS --------------------------
D <- 5000
S <- 40
H <- 1.5
P <- 8

# -------------------- CALCULO ------------------------
Q4 <- eoq_shortage(D,S,H,P)
print(Q4)

# -------------------- GRAFICA ------------------------
Q <- seq(1, Q4*3, length.out = 300)
CT <- (D/Q)*S + (Q/2)*H

plot(Q, CT, type="l", lwd=2,
     xlab="Cantidad Q",
     ylab="Costo Total",
     main="EOQ con déficit - Ejercicio 4")

abline(v=Q4, col="red", lwd=2)
text(Q4, max(CT)*0.9, paste("Q* =", round(Q4,2)), col="red")
