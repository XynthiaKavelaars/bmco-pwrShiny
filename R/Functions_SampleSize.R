#### 1. Compensatory rule: Compute sample size for compensatory rule ####
# Function to compute sample size for a treatment difference (E-C) as a weighted linear combination of two (correlated) proportions
# Input:
# phiA: Vector with four joint response probabilities of treatment A (must sum to 1)
# phiB: Vector with four joint response probabilities of treatment B (must sum to 1)
# priorA: Vector with four prior parameters. Default is Jeffreys' (rep(0.5,4))
# priorB: Vector with four prior parameters. Default is Jeffreys' (rep(0.5,4))
# w1: Weight of outcome 1
# w2: Weight of outcome 2
# nMax: Maximum sample size when treatment difference (E-C) =< 0 
# alpha: Targeted Type I error rate
# beta: Targeted Type II error rate
# one.sided: TRUE for a right-sided test and FALSE for a two-sided test
# post: If TRUE, phiA and phiB are assumed posterior parameters and prior information is ignored. Otherwise treated as likelihood parameters. Defaults to FALSE.

# Output: 
# n: Sample size per treatment group
ComputeSampleSizeComp <- function(phiA, phiB, priorA, priorB, weights, nMax, alpha=0.05, beta=0.20, one.sided = TRUE, post = FALSE){

   sigma2 <- function(theta, phi, weights){
    indicesPhi <- IndicesPhi(length(phi))
    WeightProducts <- outer(weights, weights, "*")
    Weights <- c(WeightProducts[lower.tri(WeightProducts)])
    ThetaProducts <- t(theta) %*% theta
    Var <- sum(weights^2 * c(theta * (1 - theta))) + 
      sum(2 * Weights * (sapply(indicesPhi, function(x) sum(phi[x])) - c(ThetaProducts[lower.tri(ThetaProducts)])))
    return(Var)
  }
  
   pwr <- rep(NA, nMax)
   
for(n in 1:nMax){
   if(post){
     posteriorPhiA <- phiA
     posteriorPhiB <- phiB
   }else{
     posteriorSA <- phiA*n+priorA
     posteriorSB <- phiB*n+priorB
     posteriorPhiA <- posteriorSA / sum(posteriorSA)
     posteriorPhiB <- posteriorSB / sum(posteriorSB)
   }
   
   indicesTheta <- IndicesTheta(length(posteriorPhiA))
   thetaA <- Phi2Theta(posteriorPhiA, Indices = indicesTheta, K = length(indicesTheta))
   thetaB <- Phi2Theta(posteriorPhiB, Indices = indicesTheta, K = length(indicesTheta))

  muA <- thetaA %*% weights
  muB <- thetaB %*% weights
  
  varA <- sigma2(thetaA, posteriorPhiA, weights)
  varB <- sigma2(thetaB, posteriorPhiB, weights)
  
  if(one.sided & muA - muB > 1e-2){
      pwr[n] <- pnorm( sqrt(n / (varA + varB)) * (muA - muB) - qnorm(1 - alpha) )
  } else if (!one.sided & abs(muA - muB) > 1e-2){
    pwr[n] <- pnorm(sqrt(n / varA+varB) * abs(muA-muB) - 
        qnorm(alpha/2, lower.tail = FALSE))
  }
}
   n <- min(ifelse(any(pwr>=(1-beta)), which(pwr>=(1-beta))[1], nMax), nMax) 
   
  return(round(n))
}

#### 2. ComputeSampleSizeAll: Compute sample size for all rule ####
# Function to compute sample size for a positive treatment difference (E-C) on two (correlated) proportions
# Input:
# phiA: Vector with four joint response probabilities of treatment A (must sum to 1)
# phiB: Vector with four joint response probabilities of treatment B (must sum to 1)
# priorA: Vector with four prior parameters. Default is Jeffreys' (rep(0.5,4))
# priorB: Vector with four prior parameters. Default is Jeffreys' (rep(0.5,4))
# nMax: Maximum sample size when treatment difference (E-C) =< 0 
# alpha: Targeted Type I error rate
# beta: Targeted Type II error rate
# one.sided: TRUE for a right-sided test and FALSE for a two-sided test
# post: If TRUE, phiA and phiB are assumed posterior parameters and prior information is ignored. Otherwise treated as likelihood parameters. Defaults to FALSE.

# Output: 
# n: Sample size per treatment group

ComputeSampleSizeAll <- function(phiA, phiB, priorA, priorB, nMax, alpha=0.05, beta=0.20, one.sided = TRUE, post = FALSE){
  indicesTheta <- IndicesTheta(length(phiA))
  
  
  pwr <- rep(NA, nMax)
  
  for(n in 1:nMax){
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
        z.r <- c(delta / se - qnorm(1 - alpha))
 
    pwr[n] <- mvtnorm::pmvnorm(lower=-Inf, upper = z.r, 0, corr=Sigma) 
  } else if (!one.sided ){
     z.r <- c(delta / se - qnorm(1 - alpha/2))
    z.l <- c(delta / se - qnorm(alpha/2))
    
    pwr[n] <- mvtnorm::pmvnorm(lower=-Inf, upper = z.r, mean = 0, corr=Sigma) + mvtnorm::pmvnorm(lower = z.l, upper = Inf, mean = 0, corr = Sigma)
  }
    
  }
  n <- min(ifelse(any(pwr>=(1-beta)), which(pwr>=(1-beta))[1], nMax), nMax) 
   return(n)
}

#### 3. ComputeSampleSizeAny: Compute sample size for any rule ####
# Function to compute sample size for a positive treatment difference (E-C) on at least one of two (correlated) proportions
# Input:
# phiA: Vector with four joint response probabilities of treatment A (must sum to 1)
# phiB: Vector with four joint response probabilities of treatment B (must sum to 1)
# priorA: Vector with four prior parameters. Default is Jeffreys' (rep(0.5,4))
# priorB: Vector with four prior parameters. Default is Jeffreys' (rep(0.5,4))
# nMax: Maximum sample size when treatment difference (E-C) =< 0 
# alpha: Targeted Type I error rate. 
# beta: Targeted Type II error rate
# one.sided: TRUE for a right-sided test and FALSE for a two-sided test
# post: If TRUE, phiA and phiB are assumed posterior parameters and prior information is ignored. Otherwise treated as likelihood parameters. Defaults to FALSE.

# Output: 
# n: Sample size per treatment group

ComputeSampleSizeAny <- function(phiA, phiB, priorA, priorB, nMax, alpha=0.05, beta=0.20, one.sided = TRUE, post = FALSE){
  indicesTheta <- IndicesTheta(length(phiA))
           
  
  pwr <- rep(NA, nMax)
     
    for(n in 1:nMax){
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
      pwr[n] <- 1-mvtnorm::pmvnorm(lower=-Inf, upper=z.r, corr=Sigma)
      
    } else if (!one.sided ){
      z.l <- c(qnorm(alpha/(length(theta)*2)) - delta / se)
      z.r <- c(qnorm(1 - alpha/(length(theta)*2)) - delta / se)
      
      pwr[n] <- 1-mvtnorm::pmvnorm(lower=-Inf, upper=z.r, corr=Sigma) + 1-mvtnorm::pmvnorm(lower=z.l, upper=Inf, corr=Sigma)
      
    }
  }
    
    n <- min(ifelse(any(pwr>=(1-beta)), which(pwr>=(1-beta))[1], nMax), nMax)
  return(n)
}

#### ComputeSampleSizeUni: Compute sample size for single outcome ####
# Function to compute sample size for a treatment difference (E-C) as a weighted linear combination of two (correlated) proportions
# Input:
# phiA: Vector with two joint response probabilities of treatment A (must sum to 1)
# phiB: Vector with two joint response probabilities of treatment B (must sum to 1)
# priorA: Vector with two prior parameters. Default is Jeffreys' (rep(0.5,4))
# priorB: Vector with two prior parameters. Default is Jeffreys' (rep(0.5,4))
# w1: Weight of outcome 1
# w2: Weight of outcome 2
# nMax: Maximum sample size when treatment difference (E-C) =< 0 
# alpha: Targeted Type I error rate
# beta: Targeted Type II error rate
# one.sided: TRUE for a right-sided test and FALSE for a two-sided test
# post: If TRUE, phiA and phiB are assumed posterior parameters and prior information is ignored. Otherwise treated as likelihood parameters. Defaults to FALSE.

# Output: 
# n: Sample size per treatment group
ComputeSampleSizeUni <- function(phiA, phiB, priorA, priorB, nMax, alpha=0.05, beta=0.20, one.sided = TRUE, post = FALSE){
  
  pwr <- rep(NA, nMax)
  for(n in 1:nMax){
  if(post){
    posteriorPhiA <- phiA
    posteriorPhiB <- phiB
  }else{
    posteriorSA <- phiA*n+priorA
    posteriorSB <- phiB*n+priorB
    posteriorPhiA <- posteriorSA / sum(posteriorSA)
    posteriorPhiB <- posteriorSB / sum(posteriorSB)
  }
  
  muA <- posteriorPhiA[1]
  muB <- posteriorPhiB[1]
  
  varA <- prod(posteriorPhiA)
  varB <- prod(posteriorPhiB)
  
  if(one.sided & muA - muB > 1e-2){
    pwr[n] <- pnorm( sqrt(n / (varA + varB)) * (muA - muB) - qnorm(1 - alpha) )
  } else if (!one.sided & abs(muA - muB) > 1e-2){
    pwr[n] <- pnorm(sqrt(n / varA+varB) * abs(muA-muB) - 
                      qnorm(alpha/2, lower.tail = FALSE))
  }
}
n <- min(ifelse(any(pwr>=(1-beta)), which(pwr>=(1-beta))[1], nMax), nMax) 
return(round(n))
}