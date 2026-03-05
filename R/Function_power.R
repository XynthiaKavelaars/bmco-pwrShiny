PhiA <- c(0.40, 0.20, 0.20, 0.20)
PhiB <- c(0.20, 0.20, 0.20, 0.40)
W <- c(0.5,0.5)
n <- ComputeSampleSizeComp(PhiA, PhiB, W, 5000)
ind_theta <- IndicesTheta(length(PhiA))
#ind_phi <- IndicesPhi(length(PhiA))
ThetaA <- Phi2Theta(PhiA, ind_theta)
ThetaB <- Phi2Theta(PhiB, ind_theta)

RhoA <- ComputeRhoMultivariate(PhiA)
RhoB <- ComputeRhoMultivariate(PhiB)

i <- 21

range_theta <- seq(0,1,0.05)
range_rho <- seq(-1,1,0.05)

powerA1 <- powerA2 <- powerB1 <- powerB2 <- vector("list", length(range_theta))
powerRhoA <- powerRhoB <- vector("list", length(range_rho))

# Theta 1
for(i in 1:length(range_theta)){
  powerA1[[i]] <- tryCatch({
    phi_new <- Theta2Phi(c(range_theta[i], ThetaA[2]), RhoA)
    if(rule == "all"){
      ComputePowerAll(phiA = phi_new, phiB = PhiB, weights = W, n = n, alpha = alpha, one.sided = one.sided) 
      }else if(rule == "any"){
        ComputePowerAny(phiA = phi_new, phiB = PhiB, weights = W, n = n, alpha = alpha, one.sided = one.sided) 
        }else if(rule %in% c("s1", "s2", "ci")){
    ComputePowerComp(phiA = phi_new, phiB = PhiB, weights = W, n = n, alpha = alpha, one.sided = one.sided) 
    }
  }, error = function(e){
   e$message
  })
  powerA2[[i]] <- tryCatch({
    phi_new <- Theta2Phi(c(ThetaA[1], range_theta[i]), RhoA)
    if(rule == "all"){
      ComputePowerAll(phiA = phi_new, phiB = PhiB, weights = W, n = n, alpha = alpha, one.sided = one.sided) 
    }else if(rule == "any"){
      ComputePowerAny(phiA = phi_new, phiB = PhiB, weights = W, n = n, alpha = alpha, one.sided = one.sided) 
    }else if(rule %in% c("s1", "s2", "ci")){
      ComputePowerComp(phiA = phi_new, phiB = PhiB, weights = W, n = n, alpha = alpha, one.sided = one.sided) 
    }
    }, error = function(e){
    e$message
  })
  powerB1[[i]] <- tryCatch({
    phi_new <- Theta2Phi(c(range_theta[i], ThetaB[2]), RhoB)
    if(rule == "all"){
      ComputePowerAll(phiA = PhiA, phiB = phi_new, weights = W, n = n, alpha = alpha, one.sided = one.sided) 
    }else if(rule == "any"){
      ComputePowerAny(phiA = PhiA, phiB = phi_new, weights = W, n = n, alpha = alpha, one.sided = one.sided) 
    }else if(rule %in% c("s1", "s2", "ci")){
      ComputePowerComp(phiA = PhiA, phiB = phi_new, weights = W, n = n, alpha = alpha, one.sided = one.sided) 
    }  
    }, error = function(e){
    e$message
  })
  powerB2[[i]] <- tryCatch({
    phi_new <- Theta2Phi(c(ThetaB[1], range_theta[i]), RhoB)
    if(rule == "all"){
      ComputePowerAll(phiA = PhiA, phiB = phi_new, weights = W, n = n, alpha = alpha, one.sided = one.sided) 
    }else if(rule == "any"){
      ComputePowerAny(phiA = PhiA, phiB = phi_new, weights = W, n = n, alpha = alpha, one.sided = one.sided) 
    }else if(rule %in% c("s1", "s2", "ci")){
      ComputePowerComp(phiA = PhiA, phiB = phi_new, weights = W, n = n, alpha = alpha, one.sided = one.sided) 
    }  
  }, error = function(e){
    e$message
  })}


for(i in 1:length(range_rho)){
  powerRhoA[[i]] <- tryCatch({
    phi_new <- Theta2Phi(ThetaA, matrix(c(1,range_rho[i], range_rho[i], 1), nrow = 2))
    if(rule == "all"){
      ComputePowerAll(phiA = phi_new, phiB = PhiB, weights = W, n = n, alpha = alpha, one.sided = one.sided) 
    }else if(rule == "any"){
      ComputePowerAny(phiA = phi_new, phiB = PhiB, weights = W, n = n, alpha = alpha, one.sided = one.sided) 
    }else if(rule %in% c("s1", "s2", "ci")){
      ComputePowerComp(phiA = phi_new, phiB = PhiB, weights = W, n = n, alpha = alpha, one.sided = one.sided) 
    }
  }, error = function(e){
    e$message
  })
  powerRhoB[[i]] <- tryCatch({
    phi_new <- Theta2Phi(ThetaB, matrix(c(1,range_rho[i], range_rho[i], 1), nrow = 2))
    if(rule == "all"){
      ComputePowerAll(phiA = PhiA, phiB = phi_new, weights = W, n = n, alpha = alpha, one.sided = one.sided) 
    }else if(rule == "any"){
      ComputePowerAny(phiA = PhiA, phiB = phi_new, weights = W, n = n, alpha = alpha, one.sided = one.sided) 
    }else if(rule %in% c("s1", "s2", "ci")){
      ComputePowerComp(phiA = PhiA, phiB = phi_new, weights = W, n = n, alpha = alpha, one.sided = one.sided) 
    }  
  }, error = function(e){
    e$message
  })
}


xA1 <- IndPwr(powerA1)
xA2 <- IndPwr(powerA2)
xB1 <- IndPwr(powerB1)
xB2 <- IndPwr(powerB2)
xRhoA <- IndPwr(powerRhoA)
xRhoB <- IndPwr(powerRhoB)


layout(matrix(1:6, nrow = 2, byrow = TRUE))
plot(NULL, xlim = c(0,1), ylim = c(0,1), xaxs="i", yaxs="i", 
     las = 1, xlab = expression(theta[A]^1), ylab = "Power")
points(x = range_theta[xA1$first:xA1$last], y = powerA1[xA1$first:xA1$last], pch = 20)
abline(h = 0.80, lty = 2, col = "red")

plot(NULL, xlim = c(0,1), ylim = c(0,1), xaxs="i", yaxs="i", 
     las = 1, xlab = expression(theta[A]^2), ylab = "Power")
points(x = range_theta[xA2$first:xA2$last], y = powerA2[xA2$first:xA2$last], pch = 20)
abline(h = 0.80, lty = 2, col = "red")

plot(NULL, xlim = c(0,1), ylim = c(0,1), xaxs="i", yaxs="i", 
     las = 1, xlab = expression(theta[B]^1), ylab = "Power")
points(x = range_theta[xB1$first:xB1$last], y = powerB1[xB1$first:xB1$last], pch = 20)
abline(h = 0.80, lty = 2, col = "red")

plot(NULL, xlim = c(0,1), ylim = c(0,1), xaxs="i", yaxs="i", 
     las = 1, xlab = expression(theta[B]^2), ylab = "Power")
points(x = range_theta[xB2$first:xB2$last], y = powerB2[xB2$first:xB2$last], pch = 20)
abline(h = 0.80, lty = 2, col = "red")

plot(NULL, xlim = c(-1,1), ylim = c(0,1), xaxs="i", yaxs="i", 
     las = 1, xlab = expression(rho[A]), ylab = "Power")
points(x = range_rho[xRhoA$first:xRhoA$last], y = powerRhoA[xRhoA$first:xRhoA$last], pch = 20)
abline(h = 0.80, lty = 2, col = "red")

plot(NULL, xlim = c(-1,1), ylim = c(0,1), xaxs="i", yaxs="i", 
     las = 1, xlab = expression(rho[B]), ylab = "Power")
points(x = range_rho[xRhoB$first:xRhoB$last], y = powerRhoB[xRhoB$first:xRhoB$last], pch = 20)
abline(h = 0.80, lty = 2, col = "red")
