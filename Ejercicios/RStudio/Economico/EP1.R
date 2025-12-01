# -------------------- FUNCION EPQ --------------------
epq <- function(D, S, H, P){
  Q <- sqrt((2*D*S/H) * (P/(P - D)))
  return(Q)
}

# -------------------- DATOS --------------------------
D <- 30000
S <- 200
H <- 1.2
P <- 150000

# -------------------- CALCULO ------------------------
Q7 <- epq(D,S,H,P)
print(Q7)

# -------------------- GRAFICA ------------------------
Q <- seq(1, Q7*3, length.out = 300)
CT <- (D/Q)*S + (Q/2)*H

plot(Q, CT, type="l", lwd=2,
     xlab="Cantidad Q",
     ylab="Costo Total",
     main="EPQ - Producción - Ejercicio 7")

abline(v=Q7, col="red", lwd=2)
text(Q7, max(CT)*0.9, paste("EPQ =", round(Q7,2)), col="red")
