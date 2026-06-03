# App colour palette
CLR_A      <- "#2c7bb6"   # treatment A (primary blue)
CLR_B      <- "#c0392b"   # treatment B (dark red)
CLR_D      <- "#2c7bb6"   # delta (same blue)
CLR_D_FILL <- adjustcolor("#2c7bb6", alpha.f=0.15)  # delta fill

#### 1. Sample Dirichlet #### 

SampleDir <- function (n, alpha){
  k = length(alpha)
  z = array(0, dim = c(n, k))
  for (i in 1:k) {z[, i] = rgamma(n,alpha[i])}#Callrgamma(n, as.double(alpha[i]),1/1.0)}
  s <- rowSums(z)
  z <- apply(z,2,"/",s)
  return(z)}

#### 2. Compute Posterior probability for 2 outcomes ####
ComputePost <- function(sA, sB, aA = rep(0.5,4), aB = rep(0.5,4)){
  
  # Compute parameters Posterior distribution
  PostAlphaA <- sA + aA
  PostAlphaB <- sB + aB
  
  # Draw sample from Posterior distribution
  PostA <- SampleDir(1e4,PostAlphaA)
  PostB <- SampleDir(1e4,PostAlphaB)
  
  Delta <- PostA - PostB
  
  return(list(PostA=PostA,PostB=PostB))}

PoP <- function(PostA, PostB,
                w1.i, w2.i, w1.e, w2.e){
  
  Delta <- PostA - PostB
  
  # Compute Posterior probability per decision rule
  single1 <- mean(rowSums(Delta[,c(1,2)])>0)
  single2 <- mean(rowSums(Delta[,c(1,3)])>0)
  all <- mean(rowSums(Delta[,c(1,2)])>0 &
                rowSums(Delta[,c(1,3)])>0)
  any <- mean(rowSums(Delta[,c(1,2)])>0 |
                rowSums(Delta[,c(1,3)])>0)
  comp.i <- mean((w1.i*rowSums(Delta[,c(1,2)])+w2.i*rowSums(Delta[,c(1,3)]))>0)
  comp.e <- mean((w1.e*rowSums(Delta[,c(1,2)])+w2.e*rowSums(Delta[,c(1,3)]))>0)
  
  return(c(single1,single2,all,any,comp.i, comp.e))
}

#### 3. Plot treatment distributions ####
PlotPost <- function(PostA=PostA,
                     PostB=PostB,
                     diff=FALSE, rule="ci",
                     w1.i=NULL, w2.i=NULL,
                     w1.e=NULL, w2.e=NULL){
  
  # Detect univariate (2 cols) vs bivariate (4 cols)
  univariate <- (ncol(PostA) == 2)
  
  # ---- UNIVARIATE ----
  if(univariate){
    thetaA <- PostA[, 1]   # p(success) treatment A
    thetaB <- PostB[, 1]   # p(success) treatment B
    
    if(diff == FALSE){
      par(mar=c(5,5,2,2), mgp=c(3.7,1.5,0))
      dA <- density(thetaA, from=0, to=1)
      dB <- density(thetaB, from=0, to=1)
      ylim_max <- max(c(dA$y, dB$y)) * 1.1
      plot(dA, xlim=c(0,1), ylim=c(0, ylim_max),
           las=1, xaxs="i", yaxs="i", main="",
           xlab=expression(theta~": p(success)"),
           ylab="Density", col=CLR_A, lwd=2)
      lines(dB, col=CLR_B, lwd=2)
      legend("topright", lwd=2, col=c(CLR_A,CLR_B), legend=c("A","B"), bty="n")
    }
    
    if(diff == TRUE){
      delta <- thetaA - thetaB
      d     <- density(delta, from=-1, to=1)
      par(mar=c(5,5,2,2), mgp=c(3.7,1.5,0))
      plot(d, xlim=c(-1,1), ylim=c(0, max(d$y)*1.1),
           las=1, xaxs="i", yaxs="i", main="",
           xlab=expression(delta~": Difference (A - B)"),
           ylab="Density", col=CLR_D, lwd=2)
      # Shade superiority region (delta > 0)
      x_sup <- d$x[d$x >= 0]
      y_sup <- d$y[d$x >= 0]
      polygon(c(x_sup, rev(x_sup)), c(y_sup, rep(0, length(y_sup))),
              col=CLR_D_FILL, border=NA)
      abline(v=0, lty=2)
    }
    return(invisible(NULL))
  }
  
  # ---- BIVARIATE (4-col Dirichlet samples) ----
  # theta_1 = phi_11 + phi_10 = cols 1+2
  # theta_2 = phi_11 + phi_01 = cols 1+3

  if(diff==FALSE){
    par(
      mar    = c(4, 4.5, 2, 0.5),
      mgp    = c(2.8, 0.7, 0),
      family = "sans"
    )
    plot(NULL, xlim=c(0,1), ylim=c(0,1),
         las=1, xaxs="i", yaxs="i",
         main="",
         xlab=expression(theta^1~": p(outcome 1)"), 
         ylab=expression(theta^2~": p(outcome 2)"))
    contour(table(cut(rowSums(PostA[,c(1,2)]),breaks=seq(0,1,0.02)),
                  cut(rowSums(PostA[,c(1,3)]),breaks=seq(0,1,0.02))), 
            col=CLR_A, frame.plot=FALSE,
            las=1, lwd=2.50, nlevels=6,
            cex.main=1.5, cex.lab=1.5, cex.axis=1.5, drawlabels=FALSE, add=TRUE)
    contour(table(cut(rowSums(PostB[,c(1,2)]),breaks=seq(0,1,0.02)),
                  cut(rowSums(PostB[,c(1,3)]),breaks=seq(0,1,0.02))),
            col=CLR_B, lwd=2.50, nlevels=6, drawlabels=FALSE, add=TRUE)
    legend("topright", lwd=2.5, col=c(CLR_A, CLR_B), legend=c("A", "B"), bty="n")
   # legend("topright", fill=c(CLR_A,CLR_B), legend=c("A", "B"))
  }
  
  if(diff==TRUE){
    DiffAB <- PostA-PostB
    
    par(
      mar    = c(4, 4.5, 2, 0.5),
      mgp    = c(2.8, 0.7, 0),
      family = "sans"
    )
    
    plot(NULL, xlim=c(-1,1), ylim=c(-1,1),
         las=1, xaxs="i", yaxs="i",
         main="",
         xlab=expression(delta^1~": Difference outcome 1 (A - B)"),
         ylab=expression(delta^2~": Difference outcome 2 (A - B)"))
    if(rule=="s1"){
      rect(xleft=0,ybottom=par("usr")[3],xright=par("usr")[2],ytop=par("usr")[4],
           density=10, col="gray40", lwd=1, border="black")}
    if(rule=="s2"){
      rect(xleft=par("usr")[1],ybottom=0,xright=par("usr")[2],ytop=par("usr")[4],
           density=10, col="gray40", lwd=1, border="black")}
    if(rule=="all"){
      rect(xleft=0,ybottom=0,xright=par("usr")[2],ytop=par("usr")[4],density=10, 
           col="gray40", lwd=1, border="black")}
    if(rule=="any"){
      rect(xleft=0,ybottom=par("usr")[3],xright=par("usr")[2],ytop=par("usr")[4],
           density=10, angle=45, col="gray40", lwd=1, border="black")
      rect(xleft=par("usr")[1],ybottom=0,xright=par("usr")[2],ytop=par("usr")[4],
           density=10, angle=-45, col="gray40", lwd=1, border="black")}
    if(rule=="ci"){
      ifelse(w2.i==0, 1e-2, w2.i)
      if(w1.i<0.50){
        polygon(x=c(par("usr")[1],par("usr")[2],par("usr")[2],par("usr")[1],par("usr")[1]),
                y=c(w1.i/w2.i,-w1.i/w2.i,par("usr")[4],par("usr")[4],w1.i/w2.i),
                density=10, col="gray40", lwd=1, border="black")
      } else {
        polygon(x=c(-w2.i/w1.i,w2.i/w1.i,par("usr")[2],par("usr")[2],-w2.i/w1.i),
                y=c(par("usr")[4],par("usr")[3],par("usr")[3],par("usr")[4],par("usr")[4]),
                density=10, col="gray40", lwd=1, border="black")
      }
    }
    if(rule=="ce"){
      ifelse(w2.e==0, 1e-2, w2.e)
      if(w1.e<0.50){
        polygon(x=c(par("usr")[1],par("usr")[2],par("usr")[2],par("usr")[1],par("usr")[1]),
                y=c(w1.e/w2.e,-w1.e/w2.e,par("usr")[4],par("usr")[4],w1.e/w2.e),
                density=10, col="gray40", lwd=1, border="black")
      } else {
        polygon(x=c(-w2.e/w1.e,w2.e/w1.e,par("usr")[2],par("usr")[2],-w2.e/w1.e),
                y=c(par("usr")[4],par("usr")[3],par("usr")[3],par("usr")[4],par("usr")[4]),
                density=10, col="gray40", lwd=1, border="black")
      }
    }
    
    contour(x=seq(-0.99,1,0.01), 
            y=seq(-0.99,1,0.01),
            z=table(cut(rowSums(DiffAB[,c(1,2)]),breaks=seq(-1,1,0.01)),
                    cut(rowSums(DiffAB[,c(1,3)]),breaks=seq(-1,1,0.01))), 
            col=CLR_D, frame.plot=FALSE, lwd=1.75, nlevels=6, drawlabels=FALSE,
            xlab="Difference outcome 1 (A - B)", 
            ylab="Difference outcome 2 (A - B)",
            xlim=c(-1,1), ylim=c(-1,1), las=1, add=TRUE)
    abline(h=0, lty=2)
    abline(v=0, lty=2)
  }
}

#### 4. Compute correlations ####
#### 4.1 Correlation data ####
CorrData <- function(x11, x10, x01, x00){
  X <- c(x11, x10, x01, x00)
  n <- sum(X)
  Cov <- (X[1]*X[4]-X[2]*X[3])/
    sum(X)
  Var1 <- (X[1]+X[2])*(X[3]+X[4])/sum(X)
  Var2 <- (X[1]+X[3])*(X[2]+X[4])/sum(X)
  return(Cov/(sqrt(Var1*Var2)))
}
#### 4.2 Correlation prior ####
CorrPrior <- function(p11, p10, p01, p00){
  Alpha <- c(p11, p10, p01, p00)
  Cov <- (Alpha[1]*Alpha[4]-Alpha[2]*Alpha[3])
  Var1 <- ((Alpha[1]+Alpha[2])*(Alpha[3]+Alpha[4]))
  Var2 <- ((Alpha[1]+Alpha[3])*(Alpha[2]+Alpha[4]))
  return(Cov/(sqrt(Var1*Var2)))  
}


#### 4.3 Correlation posterior ####
CorrPost <- function(x11, x10, x01, x00,
                     p11=0.5, p10=0.5, p01=0.5, p00=0.5){
  PostAlpha <- c(x11, x10, x01, x00)+c(p11, p10, p01, p00)
  Cov <- (PostAlpha[1]*PostAlpha[4]-PostAlpha[2]*PostAlpha[3])
  Var1 <- ((PostAlpha[1]+PostAlpha[2])*(PostAlpha[3]+PostAlpha[4]))
  Var2 <- ((PostAlpha[1]+PostAlpha[3])*(PostAlpha[2]+PostAlpha[4]))
  return(Cov/(sqrt(Var1*Var2)))  
}



#### 5. Compute efficient weights
ComputeWeights <- function(sT, sC){
  sT11 <- sT[1,1]
  sT10 <- sT[2,1]
  sT01 <- sT[1,2]
  sT00 <- sT[2,2]
  sC11 <- sC[1,1]
  sC10 <- sC[2,1]
  sC01 <- sC[1,2]
  sC00 <- sC[2,2]
  
  # Obtain sample posterior distribution joint responses phi
  postT <- SampleDir(1e5, c(sT11,sT10,sT01,sT00))
  postC <- SampleDir(1e5, c(sC11,sC10,sC01,sC00))
  
  # Transform to sample treatment differences joint (marginal) probabilities delta
  delta <- cbind(rowSums(postT[,c(1,2)]) - rowSums(postC[,c(1,2)]), 
                 rowSums(postT[,c(1,3)]) - rowSums(postC[,c(1,3)]))
  
  # Find means and variances treatment difference delta
  delta_mean <- colMeans(delta)
  delta_var <- cov(delta)
  
  # Express standardized linear combination as a function of weights --> for optimization
  max.weights <- function(param, mu, sigma){
    w1 <- param[1]/sum(param)
    w2 <- param[2]/sum(param)
    fit <- (0-(w1 * mu[1] + w2 * mu[2]))/
      sqrt(w1^2 * sigma[1,1] + w2^2 * sigma[2,2] + 2 * w1 * w2 * sigma[2,1])
    return(fit)
  }
  
  # Optimize
  res <- optim(par=c(0.5,0.5), fn=max.weights, method="L-BFGS", lower=c(0,0), upper=c(1,1), mu=delta_mean, sigma=delta_var)
  weights <- res$par/sum(res$par)      
  
  return(weights)
}
#### 5. Plot superiority and inferiority spaces ####
PlotDecisionSpace <- function(rule, test = c("superiority", "inferiority", "two.sided"), w1.i, w2.i){
  
if(test %in% c("superiority", "inferiority")){
  layout(matrix(1,ncol=1,nrow=1))
}else if(test == "two.sided"){
  layout(matrix(1:2, ncol = 2))
}


if(test %in% c("superiority", "two.sided")){
par(mar=c(5,5,2,2), mgp=c(3.7,1.5,0))
plot(NULL, xlim=c(-1,1), ylim=c(-1,1),
     las=1, xaxs="i", yaxs="i",
     main="Superiority space",
     xlab="Difference outcome 1 (A - B)",
     ylab="Difference outcome 2 (A - B)")

if(rule=="s1"){
  rect(xleft=0,ybottom=par("usr")[3],xright=par("usr")[2],ytop=par("usr")[4],
       density=10, col = "gray40", lwd=1, border="black")
  }else if(rule=="s2"){
  rect(xleft=par("usr")[1],ybottom=0,xright=par("usr")[2],ytop=par("usr")[4],
       density=10, col = "gray40", lwd=1, border="black")
    }else if(rule=="all"){
  rect(xleft=0,ybottom=0,xright=par("usr")[2],ytop=par("usr")[4],density=10, 
       col = "gray40", lwd=1, border="black")
      }else if(rule=="any"){
  rect(xleft=0,ybottom=par("usr")[3],xright=par("usr")[2],ytop=par("usr")[4],
       density=10, angle = 45,col = "gray40", lwd=1, border="black")
  rect(xleft=par("usr")[1], ybottom=0,xright=par("usr")[2],ytop=par("usr")[4],
       density=10, angle = -45, col = "gray40", lwd=1, border="black")
  }else if(rule=="ci"){
  ifelse(w2.i==0, 1e-2, w2.i)
  if(w1.i<0.50){
    polygon(x=c(par("usr")[1],par("usr")[2],par("usr")[2],par("usr")[1],par("usr")[1]),
            y=c(w1.i/w2.i,-w1.i/w2.i,par("usr")[4],par("usr")[4],w1.i/w2.i),
            density=10, col = "gray40", lwd=1, border="black")
  } else {
    polygon(x=c(-w2.i/w1.i,w2.i/w1.i,par("usr")[2],par("usr")[2],-w2.i/w1.i),
            y=c(par("usr")[4],par("usr")[3],par("usr")[3],par("usr")[4],par("usr")[4]),
            density=10, col = "gray40", lwd=1, border="black")
  }
}
}
if(test %in% c("inferiority", "two.sided")){
  par(mar=c(5,5,2,2), mgp=c(3.7,1.5,0))
  plot(NULL, xlim=c(-1,1), ylim=c(-1,1),
       las=1, xaxs="i", yaxs="i",
       main="Inferiority space",
       xlab="Difference outcome 1 (A - B)",
       ylab="Difference outcome 2 (A - B)")
  if(rule=="s1"){
    rect(xleft=par("usr")[1],ybottom=par("usr")[3],xright=0,ytop=par("usr")[4],
         density=10, col = "gray40", lwd=1, border="black")
    }else if(rule=="s2"){
    rect(xleft=par("usr")[1],ybottom=par("usr")[3],xright=par("usr")[2],ytop=0,
         density=10, col = "gray40", lwd=1, border="black")
      }else if(rule=="all"){
    rect(xleft=par("usr")[1],ybottom=par("usr")[3],xright=0,ytop=0,density=10, 
         col = "gray40", lwd=1, border="black")
        }else if(rule=="any"){
    rect(xleft=par("usr")[1],ybottom=par("usr")[3],xright=0,ytop=par("usr")[4],
         density=10, angle = 45, col = "gray40", lwd=1, border="black")
    rect(xleft=par("usr")[1],ybottom=par("usr")[3],xright=par("usr")[2],ytop=0,
         density=10, angle = -45, col = "gray40", lwd=1, border="black")
  }else if(rule=="ci"){
    ifelse(w2.i==0, 1e-2, w2.i)
    if(w1.i<0.50){
      polygon(x=c(par("usr")[1],par("usr")[2],par("usr")[2],par("usr")[1],par("usr")[1]),
              y=c(w1.i/w2.i,-w1.i/w2.i,par("usr")[3],par("usr")[3],w1.i/w2.i),
              density=10, col = "gray40", lwd=1, border="black")
    } else {
      polygon(x=c(-w2.i/w1.i,w2.i/w1.i,par("usr")[1],par("usr")[1],-w2.i/w1.i),
              y=c(par("usr")[4],par("usr")[3],par("usr")[3],par("usr")[4],par("usr")[4]),
              density=10, col = "gray40", lwd=1, border="black")
    }
 }
}
}