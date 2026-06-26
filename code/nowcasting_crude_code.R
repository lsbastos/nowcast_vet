library(tidyverse)
library(mgcv)
library(INLA)
# library(mvtnorm)

dados <- read_xlsx("data/Ucrania e polonia.xlsx")

# Olhando para os dados de animais selvagens na Polonia
dados.Pol_Wil <- dados |> 
  filter(Country == "Poland", Animal.type == "Wild") |> 
  mutate(
    Obs_date = ymd(Observation.date..dd.mm.yyyy.),
    Report_date = ymd(Report.date..dd.mm.yyyy.)
  )




# This function creates a data frame from the run-off triangle matrix to be used
make.df.trian <- function(M){
  Time <- nrow(M)
  Delay <- ncol(M)
  aux.df <- data.frame(Y = as.vector(as.matrix(M)), 
                       Time = rep(x = 1:Time, times = Delay),
                       Delay = rep(x = 0:(Delay-1), each=Time)
  )
  aux.df
}



# Calculating delay time
dados.Pol_Wil$DelayDays <- difftime(as.Date(as.character(dados.Pol_Wil$Report_date),format="%Y-%m-%d"), 
                        as.Date(as.character(dados.Pol_Wil$Obs_date),format="%Y-%m-%d"),
                        units = "days")


# d <- na.exclude(d[d$DelayDays < 183, ])
# 
# # Excluding 2010, 2013, 2014
# d <- d[d$NU_ANO != 2010 & d$NU_ANO != 2013 & d$NU_ANO != 2014, ]
# d$SEM_NOT <- factor(d$SEM_NOT)

# Delay in weeks
dados.Pol_Wil$DelayWeeks <- floor( dados.Pol_Wil$DelayDays / 7 )

Dmax <- max(10, as.numeric(quantile(dados.Pol_Wil$DelayWeeks, probs = 0.90)) )

aux <- tapply(dados.Pol_Wil$DelayWeeks >= 0 , INDEX = dados.Pol_Wil$SEM_NOT, FUN = sum, na.rm = T)
delay.tbl <- data.frame(Notifications = aux[order(rownames(aux))])

for(k in 0:26){  
  aux <- tapply(d$DelayWeeks == k, INDEX = d$SEM_NOT, FUN = sum, na.rm = T)
  delay.tbl[paste("d",k, sep="")] <- aux[order(rownames(aux))]
}


delay.week <- paste("d",0:26, sep="")

# Data frame to calculate the actual observed data
delay.data <- delay.tbl[delay.week]

# 15th epidemic week of 2012 
Tactual <- 68

# Observed data
delay.data.obs <- delay.data[1:Tactual,(0:Dmax)+1]

# Time index of the unknown counts (Dmax+1,...,Tactual) 
index.time <- (Tactual-Dmax+1):Tactual

delay.data.obs.trian <- delay.data.obs

# Creating the run-off triangle data frame
delay.data.obs.trian[outer(1:Tactual, 0:Dmax, FUN = "+") > Tactual] <- NA

# Creating a data frame for INLA
delay.inla.trian <- make.df.trian(delay.data.obs.trian)

# Find the missing values
index.missing <- which(is.na(delay.inla.trian$Y))

delay.inla.trian |> head()



gg.0 <- delay.inla.trian |> 
  group_by(Time) |> 
  summarise(N = sum(Y, na.rm = T)) |> 
  bind_cols(Ntrue = delay.data[1:Tactual,] |> apply(MARGIN = 1,FUN = sum) ) |> 
  ggplot(aes(x = Time, y = N)) +
  geom_line() + 
  theme_bw()

gg.0

# INLA

model <- Y ~ 1 +
  f(Delay , model = "rw1") +
  f(Time, model = "rw2") 

output.inla <- inla(model, family = "nbinomial", data = delay.inla.trian,
                    control.predictor = list(link = 1, compute = T),
                    control.compute = list( config = T, waic=TRUE, dic=TRUE)
)

## Monte Carlo step

n.sim <- 10000 # Number of posterior samples

delay.samples.list <- inla.posterior.sample(n = n.sim, output.inla) # Posterior samples list

# Sampling the missing triangule from inla output in vector format
vector.samples <- lapply(X = delay.samples.list, FUN = function(x, idx = index.missing) rnbinom(n = idx, mu = exp(x$latent[idx]), size = x$hyperpar[1]))   

# Creating a vectorized version of the triangle matrix
delay.vec.trian <- inla.matrix2vector(as.matrix(delay.data.obs.trian[index.time,]))

# Transforming back from the vector form to the matrix form
matrix.samples <- lapply(vector.samples, FUN = function(xxx, data = delay.vec.trian){
  data[which(is.na(data))] <- xxx
  inla.vector2matrix(data, ncol = Dmax+1) } )

# Samples of {N_t : t=Tactual-Dmax+1,...Tactual}
predictions.samples <- sapply(matrix.samples, FUN = function(x) rowSums(x) )

nowcasting.inla <- tibble(
  Time = index.time,
  Est = apply(predictions.samples, 1, median),
  LI = apply(predictions.samples, 1, quantile, probs = 0.05),
  LS = apply(predictions.samples, 1, quantile, probs = 0.95),
)


gg.0 + 
  geom_line(aes(x = Time, y = Est, color = "Nowcasting INLA"), data = nowcasting.inla) + 
  geom_line(aes(x = Time, y = LI, color = "Nowcasting INLA"), data = nowcasting.inla, linetype = "dashed") + 
  geom_line(aes(x = Time, y = LS, color = "Nowcasting INLA"), data = nowcasting.inla, linetype = "dashed") +
  geom_line(aes(y = Ntrue, color = "True"))



# GAM approach



# 1. Fit the model
output.gam <- gam( Y ~ 1 +  s(Delay) +  s(Time), # + ti(Delay,Time),  (ti term deals with interaction)
                   family = "nb", data =  delay.inla.trian)


# 2. samples the coeficients from its posterior distribution

betas.p <- rmvn(n = n.sim, coef(output.gam), output.gam$Vp)
dim(betas.p)

# 3. Get the design matrix (for the predictive values)
Xp <- predict(output.gam, type = "lpmatrix", newdata = delay.inla.trian[index.missing,])

# 4. Get the samples from the linear terms
eta.samples <- Xp %*% t(betas.p)

# 
# y_pred <- predict(output.gam, newdata = delay.inla.trian[index.missing,])
# 
# 
# # 3. Obter a matriz de covariância dos coeficientes
# Vp <- output.gam$Vp #vcov(output.gam) # ou vcov(mod, freq = TRUE) para a frequentista
# 
# # 4. Calcular a matriz de covariância das predições
# # (Tenha cautela com datasets grandes, pois esta matriz pode ser imensa)
# V_pred <- Xp %*% Vp %*% t(Xp)
# 
# # # As variâncias das predições (quadrado do erro padrão) estão na diagonal
# # var_pred <- diag(V_pred)
# 
# # 5. Gerar amostras do preditor linear eta ( lambda = exp(eta) )
# eta.samples2 <- rmvnorm(n = n.sim, mean = y_pred, sigma = V_pred)

n.missing = nrow(eta.samples)

# 5. Sampling the missing triangle (fixing the negative binomial hyperparameter)
theta.nb <- output.gam$family$getTheta(T) # NegBin hyper parameter

# 6. Do the same as we did in INLA
vector.samples <- lapply(X = 1:n.sim, 
                         FUN = function(x) 
                           rnbinom(n = n.missing, mu = exp(eta.samples[,x]), size = theta.nb))   

# Creating a vectorized version of the triangle matrix
# delay.vec.trian <- inla.matrix2vector(as.matrix(delay.data.obs.trian[index.time,]))
delay.vec.trian <- as.vector(as.matrix(delay.data.obs.trian[index.time,]))

# Transforming back from the vector form to the matrix form
matrix.samples <- lapply(vector.samples, FUN = function(xxx, data = delay.vec.trian){
  data[which(is.na(data))] <- xxx
  inla.vector2matrix(data, ncol = Dmax+1) } )

# Samples of {N_t : t=Tactual-Dmax+1,...Tactual}
predictions.samples.gam <- sapply(matrix.samples, FUN = function(x) rowSums(x) )


nowcasting.gam <- tibble(
  Time = index.time,
  Est = apply(predictions.samples.gam, 1, median),
  LI = apply(predictions.samples.gam, 1, quantile, probs = 0.05),
  LS = apply(predictions.samples.gam, 1, quantile, probs = 0.95),
)


gg.0 + 
  geom_line(aes(x = Time, y = Est, color = "Nowcasting INLA"), data = nowcasting.inla) + 
  geom_line(aes(x = Time, y = LI, color = "Nowcasting INLA"), data = nowcasting.inla, linetype = "dashed") + 
  geom_line(aes(x = Time, y = LS, color = "Nowcasting INLA"), data = nowcasting.inla, linetype = "dashed") +
  geom_line(aes(x = Time, y = Est, color = "Nowcasting GAM"), data = nowcasting.gam) + 
  geom_line(aes(x = Time, y = LI, color = "Nowcasting GAM"), data = nowcasting.gam, linetype = "dashed") + 
  geom_line(aes(x = Time, y = LS, color = "Nowcasting GAM"), data = nowcasting.gam, linetype = "dashed") +
  geom_line(aes(y = Ntrue, color = "True"))




