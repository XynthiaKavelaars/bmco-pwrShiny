#### 1. ComputePowerComp: Compute power for compensatory rule ####
# Input:
# phiA: Vector with four joint response probabilities of treatment A (must sum to 1)
# phiB: Vector with four joint response probabilities of treatment B (must sum to 1)
# priorA: Vector with four prior parameters. Default is Jeffreys' (rep(0.5,4))
# priorB: Vector with four prior parameters. Default is Jeffreys' (rep(0.5,4))
# weights: Weight of outcome variables
# alpha: Targeted Type I error rate. Defaults to .05
# one.sided: TRUE for a right-sided test and FALSE for a two-sided test. Defaults to TRUE.
# post: If TRUE, phiA and phiB are assumed posterior parameters and prior information is ignored. Otherwise treated as likelihood parameters. Defaults to FALSE.

# Output: 
# pwr: Sample size per treatment group
ComputePowerComp <- function(phiA, phiB, priorA=rep(0.5,4), priorB=rep(0.5,4), weights, alpha=0.05, n, one.sided = TRUE, post = FALSE){
  sigma2 <- function(theta, phi, weights){
    indicesPhi <- IndicesPhi(length(phi))
    WeightProducts <- outer(weights, weights, "*")
    Weights <- c(WeightProducts[lower.tri(WeightProducts)])
    ThetaProducts <- t(theta) %*% theta
    Var <- sum(weights^2 * c(theta * (1 - theta))) + 
      sum(2 * Weights * (sapply(indicesPhi, function(x) sum(phi[x])) - c(ThetaProducts[lower.tri(ThetaProducts)])))
    return(Var)
  }

  # For each seq(min_theta, max_theta, 0.05) compute power
  
  indicesTheta <- IndicesTheta(length(phiA))
  
  if(post){
    posteriorPhiA <- phiA
    posteriorPhiB <- phiB
  }else{
  posteriorSA <- phiA*n+priorA
  posteriorSB <- phiB*n+priorB
  posteriorPhiA <- posteriorSA / sum(posteriorSA)
  posteriorPhiB <- posteriorSB / sum(posteriorSB)
  }
  
  thetaA <- Phi2Theta(posteriorPhiA, Indices = indicesTheta, K = length(indicesTheta))
  thetaB <- Phi2Theta(posteriorPhiB, Indices = indicesTheta, K = length(indicesTheta))
  
  muA <- thetaA %*% weights
  muB <- thetaB %*% weights
  
  varA <- sigma2(thetaA, posteriorPhiA, weights)
  varB <- sigma2(thetaB, posteriorPhiB, weights)
  
  z <- (muA-muB)/sqrt(varA+varB)*sqrt(n)

  if(one.sided){
   pwr <- pnorm(z-qnorm(1-alpha))
  }else{
    pwr <- pnorm(abs(z)-qnorm(1-alpha))
    }
  return(pwr)
}

#### 2. ComputePowerAll: Compute power for all rule ####
# Input:
# phiA: Vector with four joint response probabilities of treatment A (must sum to 1)
# phiB: Vector with four joint response probabilities of treatment B (must sum to 1)
# priorA: Vector with four prior parameters. Default is Jeffreys' (rep(0.5,4))
# priorB: Vector with four prior parameters. Default is Jeffreys' (rep(0.5,4))
# alpha: Targeted Type I error rate. Defaults to .05
# one.sided: TRUE for a right-sided test and FALSE for a two-sided test. Defaults to TRUE.
# post: If TRUE, phiA and phiB are assumed posterior parameters and prior information is ignored. Otherwise treated as likelihood parameters. Defaults to FALSE.

# Output: 
# pwr: Sample size per treatment group

ComputePowerAll <- function(phiA, phiB, priorA = rep(0.5,4), priorB = rep(0.5,4), alpha=0.05, n, one.sided = TRUE, post = FALSE){
  indicesTheta <- IndicesTheta(length(phiA))
  
  if(post){
    posteriorPhiA <- phiA
    posteriorPhiB <- phiB
  }else{
    posteriorSA <- phiA*n+priorA
    posteriorSB <- phiB*n+priorB
    posteriorPhiA <- posteriorSA / sum(posteriorSA)
    posteriorPhiB <- posteriorSB / sum(posteriorSB)
  }
  
  thetaA <- Phi2Theta(posteriorPhiA, Indices = indicesTheta, K = length(indicesTheta))
  thetaB <- Phi2Theta(posteriorPhiB, Indices = indicesTheta, K = length(indicesTheta))
  
  varA <- thetaA * (1-thetaA)
  varB <- thetaB * (1-thetaB)
  
  PairwiseRhoA <- ComputeRhoMultivariate(Phi = posteriorPhiA)
  PairwiseRhoB <- ComputeRhoMultivariate(Phi = posteriorPhiB)
  
  Sigma <- diag(length(thetaA))
  for(i in 1:length(thetaA)){
    for(j in 1:length(thetaA)){
      if(i>j){
        Sigma[i,j] <- Sigma[j,i] <- 
          (PairwiseRhoA[i,j] * sqrt(varA[i] * varA[j]) + 
             PairwiseRhoB[i,j] * sqrt(varB[i] * varB[j])) / 
          sqrt((varA[i] + varB[i]) * (varA[j] + varB[j]))
      }
    }
  }
  
  
#  pwr <- rep(NA, nMax)
  theta <- colMeans(rbind(thetaA, thetaB))
  delta <- thetaA - thetaB
  
#  for(n in 1:nMax){
    se0 <- sqrt(2/n * theta * (1-theta))
    se <- sqrt((varA + varB) / n)
    
    
    if(one.sided){ 
      z.r <- c(delta / se - qnorm(1 - alpha))
      
      pwr <- mvtnorm::pmvnorm(lower=-Inf, upper = z.r, 0, corr=Sigma) 
    } else if (!one.sided){
      z.r <- c(delta / se - qnorm(1 - alpha/2))
      z.l <- c(delta / se - qnorm(alpha/2))
      
      pwr <- mvtnorm::pmvnorm(lower=-Inf, upper = z.r, mean = 0, corr=Sigma) + mvtnorm::pmvnorm(lower = z.l, upper = Inf, mean = 0, corr = Sigma)
    }
    
 # }
  return(pwr)
}

#### 3. ComputePowerAny: Compute power for any rule ####
# Input:
# phiA: Vector with four joint response probabilities of treatment A (must sum to 1)
# phiB: Vector with four joint response probabilities of treatment B (must sum to 1)
# priorA: Vector with four prior parameters. Default is Jeffreys' (rep(0.5,4))
# priorB: Vector with four prior parameters. Default is Jeffreys' (rep(0.5,4))
# alpha: Targeted Type I error rate. Defaults to .05
# one.sided: TRUE for a right-sided test and FALSE for a two-sided test. Defaults to TRUE.
# post: If TRUE, phiA and phiB are assumed posterior parameters and prior information is ignored. Otherwise treated as likelihood parameters. Defaults to FALSE.

# Output: 
# pwr: Sample size per treatment group
ComputePowerAny <- function(phiA, phiB, priorA = rep(0.5,4), priorB = rep(0.5,4), alpha=0.05, n, one.sided = TRUE, post = FALSE){
  indicesTheta <- IndicesTheta(length(phiA))
  
  if(post){
    posteriorPhiA <- phiA
    posteriorPhiB <- phiB
  }else{
    posteriorSA <- phiA*n+priorA
    posteriorSB <- phiB*n+priorB
    posteriorPhiA <- posteriorSA / sum(posteriorSA)
    posteriorPhiB <- posteriorSB / sum(posteriorSB)
  }
  
  thetaA <- Phi2Theta(posteriorPhiA, Indices = indicesTheta, K = length(indicesTheta))
  thetaB <- Phi2Theta(posteriorPhiB, Indices = indicesTheta, K = length(indicesTheta))
  
  varA <- thetaA * (1-thetaA)
  varB <- thetaB * (1-thetaB)
  
  PairwiseRhoA <- ComputeRhoMultivariate(Phi = posteriorPhiA)
  PairwiseRhoB <- ComputeRhoMultivariate(Phi = posteriorPhiB)
  
  Sigma <- diag(length(thetaA))
  for(i in 1:length(thetaA)){
    for(j in 1:length(thetaA)){
      if(i>j){
        Sigma[i,j] <- Sigma[j,i] <- 
          (PairwiseRhoA[i,j] * sqrt(varA[i] * varA[j]) + 
             PairwiseRhoB[i,j] * sqrt(varB[i] * varB[j])) / 
          sqrt((varA[i] + varB[i]) * (varA[j] + varB[j]))
      }
    }
  }
 
  
  theta <- colMeans(rbind(thetaA, thetaB))
  delta <- thetaA - thetaB
  
    se0 <- sqrt(2/n * theta * (1-theta))
    se <- sqrt((varA + varB) / n)
    
    if(one.sided){ 
      z.r <- c(qnorm(1 - alpha / length(theta)) - delta / se)
      pwr <- 1-mvtnorm::pmvnorm(lower=-Inf, upper=z.r, corr=Sigma)
      
    } else if (!one.sided ){
      z.l <- c(qnorm(alpha/(length(theta)*2)) - delta / se)
      z.r <- c(qnorm(1 - alpha/(length(theta)*2)) - delta / se)
      
      pwr <- 1-mvtnorm::pmvnorm(lower=-Inf, upper=z.r, corr=Sigma) + 1-mvtnorm::pmvnorm(lower=z.l, upper=Inf, corr=Sigma)
      
    }

  return(pwr)
}

#### ComputePowerUni: Compute power for single binary outcome ####
# Input:
# phiA: Vector with two joint response probabilities of treatment A (must sum to 1)
# phiB: Vector with two joint response probabilities of treatment B (must sum to 1)
# priorA: Vector with two prior parameters. Default is Jeffreys' (rep(0.5,2))
# priorB: Vector with two prior parameters. Default is Jeffreys' (rep(0.5,2))
# alpha: Targeted Type I error rate. Defaults to .05
# one.sided: TRUE for a right-sided test and FALSE for a two-sided test. Defaults to TRUE.
# post: If TRUE, phiA and phiB are assumed posterior parameters and prior information is ignored. Otherwise treated as likelihood parameters. Defaults to FALSE.

# Output: 
# pwr: Sample size per treatment group
ComputePowerUni <- function(phiA, phiB, priorA = rep(0.5,2), priorB = rep(0.5,2), n, alpha = 0.05, one.sided = TRUE, post = FALSE) {
  
  if(post){
    posteriorPhiA <- phiA
    posteriorPhiB <- phiB
  }else{
    posteriorSA <- phiA*n+priorA
    posteriorSB <- phiB*n+priorB
    posteriorPhiA <- posteriorSA / sum(posteriorSA)
    posteriorPhiB <- posteriorSB / sum(posteriorSB)
  }
  
  thetaA <- posteriorPhiA[1]
  thetaB <- posteriorPhiB[1]
  varA   <- thetaA * (1 - thetaA)
  varB   <- thetaB * (1 - thetaB)
  se     <- sqrt((varA + varB) / n)
  if (se < 1e-10) return(as.numeric(thetaA > thetaB))
  delta  <- thetaA - thetaB
  z      <- delta / se
  if (one.sided) {
    pwr <- pnorm(z - qnorm(1 - alpha))
  } else {
    pwr <- pnorm(abs(z) - qnorm(1 - alpha / 2))
  }
  return(max(0, min(1, pwr)))
}

#### IndPwr: Function to find the largest consecutive sequence of non-character values ####
IndPwr <- function(vec) {
  # Identify indices of non-character elements
  non_char_indices <- which(!sapply(vec, is.character))
  
  # Check if there are any non-character elements
  if (length(non_char_indices) == 0) {
    return(list(message = "No non-character values found"))
  }
  
  # Split indices into groups of consecutive numbers
  split_indices <- split(non_char_indices, cumsum(c(1, diff(non_char_indices) != 1)))
  
  # Find the largest consecutive sequence
  largest_sequence <- split_indices[[which.max(sapply(split_indices, length))]]
  
  list(
    first = min(largest_sequence),
    last = max(largest_sequence),
    length = length(largest_sequence)
  )
}

#### PlotPower
# Input:
# phiA: Vector with four joint response probabilities of treatment A
# phiB: Vector with four joint response probabilities of treatment B
# priorA: Vector with four prior parameters. Default is Jeffreys' (rep(0.5,4))
# priorB: Vector with four prior parameters. Default is Jeffreys' (rep(0.5,4))
# rule: decision rule ("comp", "all", "any", "s1", "s2")
# w1.1: weight of outcome 1 (rule = "comp" only)
# w2.i: weight of outcome 2 (rule = "comp" only)
# alpha: targeted Type I error rate. Defaults to .05
# pwr: targeted power
# one.sided: TRUE for a right-sided test and FALSE for a two-sided test. Defaults to TRUE.
# trt: for which treatment to plot ("A", "B")?

# Output: 
# NULL (plots)
PlotPower <- function(phiA, phiB, priorA, priorB, n, rule, w1.i = NULL, w2.i = NULL, alpha, pwr, one.sided, trt){
  if(rule %in% c("s1", "s2", "ci")){
    W <- c(w1.i, w2.i)
  }
  
  posteriorSA <- phiA * n + priorA
  posteriorSB <- phiB * n + priorB
  
  posteriorPhiA <- posteriorSA / sum(posteriorSA)
  posteriorPhiB <- posteriorSB / sum(posteriorSB)
  
  ind_theta <- IndicesTheta(length(phiA))
  ThetaA <- Phi2Theta(posteriorPhiA, ind_theta)
  ThetaB <- Phi2Theta(posteriorPhiB, ind_theta)
  
  RhoA <- ComputeRhoMultivariate(posteriorPhiA)
  RhoB <- ComputeRhoMultivariate(posteriorPhiB)
  
  range_theta <- seq(0,1,0.05)
  range_rho <- seq(-1,1,0.05)
  
  # Fetch global application theme states safely
  current_bg <- par("bg")
  current_fg <- par("fg")
  
  # Initialize the 3-panel horizontal rendering matrix
  layout(matrix(1:3, nrow = 1, byrow = TRUE))
  
  # Apply unified graphics parameters to scale text profiles natively
  par(
    bg = current_bg, 
    fg = current_fg, 
    col.axis = current_fg, 
    col.lab = current_fg, 
    col.main = current_fg,
    mar = c(4.5, 5.2, 3.5, 1), 
    mgp = c(2.2, 0.5, 0),      
    cex = 2.0                  
  )
  
  if(trt == "trtA"){
    powerA1 <- powerA2 <- vector("list", length(range_theta))
    powerRhoA <- vector("list", length(range_rho))
    for(i in 1:length(range_theta)){
      # ThetaA1
      powerA1[[i]] <- tryCatch({
        phi_new <- Theta2Phi(c(range_theta[i], ThetaA[2]), RhoA)
        if(rule == "all"){
          ComputePowerAll(phiA = phi_new, phiB = posteriorPhiB, n = n, alpha = alpha, one.sided = one.sided, post = TRUE) 
        }else if(rule == "any"){
          ComputePowerAny(phiA = phi_new, phiB = posteriorPhiB, n = n, alpha = alpha, one.sided = one.sided, post = TRUE) 
        }else if(rule %in% c("s1", "s2", "ci")){
          ComputePowerComp(phiA = phi_new, phiB = posteriorPhiB, weights = W, n = n, alpha = alpha, one.sided = one.sided, post = TRUE) 
        }
      }, error = function(e){
        e$message
      })
      
      # ThetaA2
      powerA2[[i]] <- tryCatch({
        phi_new <- Theta2Phi(c(ThetaA[1], range_theta[i]), RhoA)
        if(rule == "all"){
          ComputePowerAll(phiA = phi_new, phiB = posteriorPhiB, n = n, alpha = alpha, one.sided = one.sided, post = TRUE) 
        }else if(rule == "any"){
          ComputePowerAny(phiA = phi_new, phiB = posteriorPhiB, n = n, alpha = alpha, one.sided = one.sided, post = TRUE) 
        }else if(rule %in% c("s1", "s2", "ci")){
          ComputePowerComp(phiA = phi_new, phiB = posteriorPhiB, weights = W, n = n, alpha = alpha, one.sided = one.sided, post = TRUE) 
        }
      }, error = function(e){
        e$message
      })
    }  
    
    # RhoA
    for(i in 1:length(range_rho)){
      powerRhoA[[i]] <- tryCatch({
        phi_new <- Theta2Phi(ThetaA, matrix(c(1,range_rho[i], range_rho[i], 1), nrow = 2))
        if(rule == "all"){
          ComputePowerAll(phiA = phi_new, phiB = posteriorPhiB, n = n, alpha = alpha, one.sided = one.sided, post = TRUE) 
        }else if(rule == "any"){
          ComputePowerAny(phiA = phi_new, phiB = posteriorPhiB, n = n, alpha = alpha, one.sided = one.sided, post = TRUE) 
        }else if(rule %in% c("s1", "s2", "ci")){
          ComputePowerComp(phiA = phi_new, phiB = posteriorPhiB, weights = W, n = n, alpha = alpha, one.sided = one.sided, post = TRUE) 
        }
      }, error = function(e){
        e$message
      })
    }
    
    xA1 <- IndPwr(powerA1)
    xA2 <- IndPwr(powerA2)
    xRhoA <- IndPwr(powerRhoA)
    
    # Subplot 1: Theta A1
    plot(x = range_theta[xA1$first:xA1$last], y = powerA1[xA1$first:xA1$last], 
         xlim = c(0,1), ylim = c(0,1), xaxs="i", yaxs="i", type = "o",
         pch = 16, las = 1, axes = FALSE, xlab = "", ylab = "")
    axis(1, at = seq(0, 1, 0.2)) 
    axis(2, at = seq(0, 1, 0.2), las = 1)
    box()
    title(xlab = expression("Success Probability " ~ theta[A]^1))
    title(ylab = "Power")
    title(main = expression("Varying " ~ theta[A]^1))
    abline(h = pwr, lty = 2, col = "red", lwd = 1.5)
    
    # Subplot 2: Theta A2
    plot(x = range_theta[xA2$first:xA2$last], y = powerA2[xA2$first:xA2$last], 
         xlim = c(0,1), ylim = c(0,1), xaxs="i", yaxs="i", type = "o",
         pch = 16, las = 1, axes = FALSE, xlab = "", ylab = "")
    axis(1, at = seq(0, 1, 0.2))
    axis(2, at = seq(0, 1, 0.2), las = 1)
    box()
    title(xlab = expression("Success Probability " ~ theta[A]^2))
    title(ylab = "Power")
    title(main = expression("Varying " ~ theta[A]^2))
    abline(h = pwr, lty = 2, col = "red", lwd = 1.5)
    
    # Subplot 3: Rho A
    plot(x = range_rho[xRhoA$first:xRhoA$last], y = powerRhoA[xRhoA$first:xRhoA$last], 
         xlim = c(-1,1), ylim = c(0,1), xaxs="i", yaxs="i", type = "o",
         pch = 16, las = 1, axes = FALSE, xlab = "", ylab = "")
    axis(1, at = seq(-1, 1, 0.5))
    axis(2, at = seq(0, 1, 0.2), las = 1)
    box()
    title(xlab = expression("Correlation " ~ rho[A]))
    title(ylab = "Power")
    title(main = expression("Varying " ~ rho[A]))
    abline(h = pwr, lty = 2, col = "red", lwd = 1.5)
    
  }else if(trt == "trtB"){
    powerB1 <- powerB2 <- vector("list", length(range_theta))
    powerRhoB <- vector("list", length(range_rho))
    
    for(i in 1:length(range_theta)){
      # ThetaB1
      powerB1[[i]] <- tryCatch({
        phi_new <- Theta2Phi(c(range_theta[i], ThetaB[2]), RhoB)
        if(rule == "all"){
          ComputePowerAll(phiA = posteriorPhiA, phiB = phi_new, n = n, alpha = alpha, one.sided = one.sided, post = TRUE) 
        }else if(rule == "any"){
          ComputePowerAny(phiA = posteriorPhiA, phiB = phi_new, n = n, alpha = alpha, one.sided = one.sided, post = TRUE) 
        }else if(rule %in% c("s1", "s2", "ci")){
          ComputePowerComp(phiA = posteriorPhiA, phiB = phi_new, weights = W, n = n, alpha = alpha, one.sided = one.sided, post = TRUE) 
        }   
      }, error = function(e){
        e$message
      })
      
      # ThetaB2
      powerB2[[i]] <- tryCatch({
        phi_new <- Theta2Phi(c(ThetaB[1], range_theta[i]), RhoB)
        if(rule == "all"){
          ComputePowerAll(phiA = posteriorPhiA, phiB = phi_new, n = n, alpha = alpha, one.sided = one.sided, post = TRUE) 
        }else if(rule == "any"){
          ComputePowerAny(phiA = posteriorPhiA, phiB = phi_new, n = n, alpha = alpha, one.sided = one.sided, post = TRUE) 
        }else if(rule %in% c("s1", "s2", "ci")){
          ComputePowerComp(phiA = posteriorPhiA, phiB = phi_new, weights = W, n = n, alpha = alpha, one.sided = one.sided, post = TRUE) 
        }   
      }, error = function(e){
        e$message
      })
    }
    
    for(i in 1:length(range_rho)){
      # RhoB
      powerRhoB[[i]] <- tryCatch({
        phi_new <- Theta2Phi(ThetaB, matrix(c(1,range_rho[i], range_rho[i], 1), nrow = 2))
        if(rule == "all"){
          ComputePowerAll(phiA = posteriorPhiA, phiB = phi_new, n = n, alpha = alpha, one.sided = one.sided, post = TRUE) 
        }else if(rule == "any"){
          ComputePowerAny(phiA = posteriorPhiA, phiB = phi_new, n = n, alpha = alpha, one.sided = one.sided, post = TRUE) 
        }else if(rule %in% c("s1", "s2", "ci")){
          ComputePowerComp(phiA = posteriorPhiA, phiB = phi_new, weights = W, n = n, alpha = alpha, one.sided = one.sided, post = TRUE) 
        }   
      }, error = function(e){
        e$message
      })
    }
    
    xB1 <- IndPwr(powerB1)
    xB2 <- IndPwr(powerB2)
    xRhoB <- IndPwr(powerRhoB)
    
    # Subplot 1: Theta B1
    plot(x = range_theta[xB1$first:xB1$last], y = powerB1[xB1$first:xB1$last], 
         xlim = c(0,1), ylim = c(0,1), xaxs="i", yaxs="i", type = "o",
         pch = 16, las = 1, axes = FALSE, xlab = "", ylab = "")
    axis(1, at = seq(0, 1, 0.2))
    axis(2, at = seq(0, 1, 0.2), las = 1)
    box()
    title(xlab = expression("Success Probability " ~ theta[B]^1))
    title(ylab = "Power")
    title(main = expression("Varying " ~ theta[B]^1))
    abline(h = pwr, lty = 2, col = "red", lwd = 1.5)
    
    # Subplot 2: Theta B2
    plot(x = range_theta[xB2$first:xB2$last], y = powerB2[xB2$first:xB2$last], 
         xlim = c(0,1), ylim = c(0,1), xaxs="i", yaxs="i", type = "o",
         pch = 16, las = 1, axes = FALSE, xlab = "", ylab = "")
    axis(1, at = seq(0, 1, 0.2))
    axis(2, at = seq(0, 1, 0.2), las = 1)
    box()
    title(xlab = expression("Success Probability " ~ theta[B]^2))
    title(ylab = "Power")
    title(main = expression("Varying " ~ theta[B]^2))
    abline(h = pwr, lty = 2, col = "red", lwd = 1.5)
    
    # Subplot 3: Rho B
    plot(x = range_rho[xRhoB$first:xRhoB$last], y = powerRhoB[xRhoB$first:xRhoB$last], 
         xlim = c(-1,1), ylim = c(0,1), xaxs="i", yaxs="i", type = "o",
         pch = 16, las = 1, axes = FALSE, xlab = "", ylab = "")
    axis(1, at = seq(-1, 1, 0.5))
    axis(2, at = seq(0, 1, 0.2), las = 1)
    box()
    title(xlab = expression("Correlation " ~ rho[B]))
    title(ylab = "Power")
    title(main = expression("Varying " ~ rho[B]))
    abline(h = pwr, lty = 2, col = "red", lwd = 1.5)
  }
}