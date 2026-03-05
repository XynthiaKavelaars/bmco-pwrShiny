# Starting values ####

#### Effect sizes ####
phi_tab_start <- list(
  phiA = data.frame(
    `p1`   = c(0.3, 0.3, 0.6), 
    `1-p1` = c(0.3, 0.1, 0.4),
    c(0.6, 0.4, 1)),
  phiB = data.frame(
    `p1`   = c(0.1, 0.3, 0.4),
    `1-p1` = c(0.3, 0.3, 0.6),
    c(0.4, 0.6, 1)),
  phiA_univ = data.frame(`p1` = c(0.6, 0.4, 1)),
  phiB_univ = data.frame(`p1` = c(0.4, 0.6, 1))
)

phi_data_start <- list(
  phiA      = unlist(phi_tab_start$phiA[1:2, 1:2]),
  phiB      = unlist(phi_tab_start$phiB[1:2, 1:2]),
  phiA_univ = unlist(phi_tab_start$phiA_univ[1:2, ]),
  phiB_univ = unlist(phi_tab_start$phiB_univ[1:2, ])
)

s_tab_start  <- lapply(phi_tab_start, "*", 100)
names(s_tab_start) <- c("sA", "sB", "sA_univ", "sB_univ")

s_data_start <- lapply(phi_data_start, "*", 100)
names(s_data_start) <- c("sA", "sB", "sA_univ", "sB_univ")

theta_tab_start <- lapply(
  do.call(c, lapply(phi_tab_start[1:2], function(x){
    list(unlist(x[3, ]), unlist(x[, 3]))
  })),
  as.data.frame
)
names(theta_tab_start) <- c("thetaA1", "thetaA2", "thetaB1", "thetaB2")

theta_data_start <- lapply(phi_data_start[1:2], function(x) {
  i <- IndicesTheta(length(x))
  c(Phi2Theta(x, Indices = i))
})
names(theta_data_start) <- c("thetaA", "thetaB")

rho_start <- lapply(phi_data_start[1:2], ComputeRhoMultivariate)

# Add rhoA / rhoB to theta_data_start so server.R can read them before any table change
theta_data_start$rhoA <- rho_start[[1]]
theta_data_start$rhoB <- rho_start[[2]]

#### Prior ####
alpha_prior_start <- list(
  aA      = rep(0.5, 4),
  aB      = rep(0.5, 4),
  aA_univ = rep(0.5, 2),
  aB_univ = rep(0.5, 2)
)

### Decision
weights_start  <- c(0.50, 0.50)
rule_start     <- "ci"
nOutcome_start <- "two"
nMax_start     <- 1e3

n_start <- ComputeSampleSizeComp(
  phiA    = phi_data_start$phiA,
  phiB    = phi_data_start$phiB,
  priorA = alpha_prior_start$aA,
  priorB = alpha_prior_start$aB,
  weights = weights_start,
  nMax    = nMax_start
)

#### Data ####
data_start <- list(
  DataA      = phi_tab_start$phiA * n_start,
  DataB      = phi_tab_start$phiB * n_start,
  PriorA     = data.frame(success = c(0.5, 0.5, 1), failure = c(0.5, 0.5, 1), total = c(1, 1, 2)),
  PriorB     = data.frame(success = c(0.5, 0.5, 1), failure = c(0.5, 0.5, 1), total = c(1, 1, 2)),
  DataA_univ = phi_tab_start$phiA_univ * n_start,
  DataB_univ = phi_tab_start$phiB_univ * n_start,
  PriorA_univ = data.frame(success = c(0.5, 0.5, 1)),
  PriorB_univ = data.frame(success = c(0.5, 0.5, 1))
)

#### Prior tables (Dirichlet concentration parameters, default = Jeffreys 0.5) ####
prior_tab_start <- list(
  priorA = data.frame(
    p1.1 = c(0.5, 0.5, 1.0),
    p1.0 = c(0.5, 0.5, 1.0),
    Total = c(1.0, 1.0, 2.0)
  ),
  priorB = data.frame(
    p1.1 = c(0.5, 0.5, 1.0),
    p1.0 = c(0.5, 0.5, 1.0),
    Total = c(1.0, 1.0, 2.0)
  ),
  priorA_univ = data.frame(n = c(0.5, 0.5, 1.0)),
  priorB_univ = data.frame(n = c(0.5, 0.5, 1.0))
)
