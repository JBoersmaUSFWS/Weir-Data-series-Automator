library(reshape2)
library(survey)
library(tidyverse)
library(rjags)


# Load ASL data
ASL_data <- read.csv("./Data/Salmon_River_ASL_data.csv")
ASL_data$Date<-(as.Date(ASL_data$Date, origin = "1899-12-30"))# format Date
ASL_data$counts <- rep(1,length(ASL_data$MEFL))
passage_data_all[which(!is.na(passage_data_all$Chinook)),"Date"]
# Load and reshape Passage data
passage_data_all<- read.csv("./Data/Salmon_River_count_data.csv")
passage_data_all$Date<- (as.Date(passage_data_all$Date, origin = "1899-12-30"))# format Date
passage_data<-na.omit(passage_data_all[,1:((dim(passage_data_all)[2]+1)/2)])
passage_data<-reshape2::melt(passage_data,id = 'Date') 
colnames(passage_data)<-c("Date","Species","Passage")
missing_data<-passage_data_all[,c(1,(length(unique(passage_data$Species))+2):((length(unique(passage_data$Species))*2)+1))]
colnames(missing_data)<-c('Date',as.character(unique(passage_data$Species)))
missing_data<-reshape2::melt(missing_data,id = 'Date') 
colnames(missing_data)<-c("Date","Species","Passage")

#convert European age to total age
ASL_data$Total_age<-as.numeric(substr(ASL_data$Age, 1, 1))+as.numeric(substr(ASL_data$Age, 3, 3))+1

# Only use the complete ASL data set
ASL<-full_join(ASL_data,passage_data_all)
ASL$day<-yday(ASL$Date)-(min(yday(ASL$Date))-1)

#recast data into arrays: k=ASL groups, d=passage date, i= individual
y_ki<-acast(ASL,Species~day~Total_age~Sex,value.var = "MEFL",drop=T,sum)
N_ds<-passage_data_all[,2:(length(unique(passage_data$Species))+1)]
N_m_ds<-passage_data_all[,(length(unique(passage_data$Species))+2):((length(unique(passage_data$Species))*2)+1)]
y_ki<-y_ki[c(1:dim(N_ds)[2]),,,]
y_ki<-replace(y_ki[1:6,,,], is.na(y_ki[1:6,,,]),0)

#index arrays
obs_P1<-array(NA,dim=dim(N_ds))
missing_P1<-array(NA,dim=dim(N_ds))
for (d in 1:dim(N_ds)[1]){
  for (s in 1:dim(N_ds)[2]){
    if (!is.na(N_ds[d,s])) {
      obs_P<-d
      obs_P1[d,s]<-obs_P
    }
    if (is.na(N_ds[d,s])) {
      missing_P<-d
      missing_P1[d,s]<-missing_P
    }
  }
}
dim(N_ds)
# Bundle data and indexes
DATA <- list(D=dim(na.omit(obs_P1))[1],
             Species=dim(N_ds)[2],
             ASL=y_ki,
             Age=dim(y_ki)[3],
             Sex=dim(y_ki)[4],
             Count=t(na.omit(N_ds)),
             stratacut=c(0, 0.25, 0.5, 0.75, 1),
             strataId=c(1, 2, 3, 4),
             stata=5,
             Odate=t(na.omit(obs_P1)),
             MDate=t(na.omit(missing_P1)),
             M=dim(na.omit(missing_P1))[1],
             days=dim(N_ds)[1],
             day=t(na.omit(merge(obs_P1,missing_P1,all = TRUE))))


# Specify model in JAGS language
model_string <- "model {
# Sethi and Bradley 2016
# Priors
for(s in 1:Species){
    mu_run[s] ~ dunif(0,1000)
    sigma_run[s] ~ dunif(1,500)
    sigma_fit[s] ~ dunif(0.1,1000)
    tau_fit[s] <- 1/(sigma_fit[s]*sigma_fit[s])
    logesc[s] ~ dnorm(0.001, 0.001) 
    log(esc[s]) <- logesc[s] # effectively flat prior for run size scalar 
    
# Likelihood contributions
    # Step 1: calculate the estimated proportion of the run that passes in time step i
    for(i in 1:D){
    prop[s,i] <- (phi(((Odate[s,i]+0)-mu_run[s])/sigma_run[s]) - phi(((Odate[s,i]-1)-mu_run[s])/sigma_run[s]))
    } # end i loop
    # Step 2: calculate predicted passage counts for sampled dates and their likelihood
    for(i in 1:D){
    pred[s,i] <- prop[s,i]*esc[s]  
    Count[s,i] ~ dnorm(pred[s,i],tau_fit[s])# Normally distributed deviates
    } # end likelihood
   
# Derived quantities
    # Predicted missing dates
    for(i in 1:M){
    Mprop[s,i] <- (phi(((MDate[s,i]+0)-mu_run[s])/sigma_run[s]) - phi(((MDate[s,i]-1)-mu_run[s])/sigma_run[s]))
    Mpred[s,i] <- Mprop[s,i]*esc[s]
    } # end i loop
for(i in 1:days){
    Tprop[s,i] <- (phi(((day[s,i]+0)-mu_run[s])/sigma_run[s]) - phi(((day[s,i]-1)-mu_run[s])/sigma_run[s]))
    Tpred[s,i] <- Tprop[s,i]*esc[s]

    } # end i loop
    # Reconstruct total run treating observed passage counts as known quantities
    RunSize[s] <- sum(Count[s,])+sum(Mpred[s,])
    cumulativeP[s,1] <- Tpred[s,1]
    cumulativeSum[s,1] <- Tprop[s,1]
    
for(i in 2:days){
  cumulativeSum[s,i] <- sum(Tpred[s,1:(i-1)])
  cumulativeP[s,i] <- sum(Tprop[s,1:(i-1)])
}
for(i in 1:days){
  for(t in 2:stata){ 
    eststrata_N[s,i,t] <- ifelse(cumulativeP[s,i]>stratacut[t-1]&&cumulativeP[s,i]<=stratacut[t],Tpred[s,i],0)
    eststrata_D[s,i,t] <- ifelse(cumulativeP[s,i]>stratacut[t-1]&&cumulativeP[s,i]<=stratacut[t],i,0)

}
}

strata_D[s,1]<-1
}#end s loop

    } # End model
    "
passage_data
model <- jags.model(textConnection(model_string), data=DATA, n.chains = 3, n.adapt= 1000)
update(model, 10000); # Burnin for 10000 samples
Pred_mcmc_samples <- coda.samples(model, variable.names=c("Tpred"), n.iter=100000)
length(summary(Pred_mcmc_samples)$quantiles[,"50%"])
Pred<-array(
  as.numeric(summary(Pred_mcmc_samples)$quantiles[,"50%"]),
  dim = c(length(unique(missing_data$Species)), length(unique(missing_data$Date))),
  dimnames = list(
    unique(missing_data$Species),
    as.character(unique(missing_data$Date))  
  )
)
dim(Pred)
Pred_LCI<-array(
  as.numeric(summary(Pred_mcmc_samples)$quantiles[,"2.5%"]),
  dim = c(length(unique(missing_data$Species)), length(unique(missing_data$Date))),
  dimnames = list(
    unique(missing_data$Species),
    as.character(unique(missing_data$Date))  
  )
)
Pred_UCI<-array(
  as.numeric(summary(Pred_mcmc_samples)$quantiles[,"97.5%"]),
  dim = c(length(unique(missing_data$Species)), length(unique(missing_data$Date))),
  dimnames = list(
    unique(missing_data$Species),
    as.character(unique(missing_data$Date))  
  )
)
Pred<-as.data.frame.table(Pred)
colnames(Pred)<-c("Species","Date","Pred")
Pred$Date<- (as.Date(Pred$Date))

Pred_UCI<-as.data.frame.table(Pred_UCI)
colnames(Pred_UCI)<-c("Species","Date","Pred_UCI")
Pred_UCI$Date<- (as.Date(Pred_UCI$Date))

Pred_LCI<-as.data.frame.table(Pred_LCI)
colnames(Pred_LCI)<-c("Species","Date","Pred_LCI")
Pred_LCI$Date<- (as.Date(Pred_LCI$Date))

Pred$Pred_LCI<-Pred_LCI$Pred_LCI
Pred$Pred_UCI<-Pred_UCI$Pred_UCI
length(Pred$Pred)
Esc_data<-full_join(Pred,passage_data)
colnames(Esc_data)<-c("Species","Date","Pred","Pred_LCI","Pred_UCI","Obs")

# Step 1: Select Date and M_ columns
df_melt <- passage_data_all %>%
  select(Date, starts_with("M_")) 

# Step 2: Pivot longer
df_long <- df_melt %>%
  pivot_longer(
    cols = starts_with("M_"),
    names_to = "Species",
    values_to = "Value"
  )

# Step 3: Remove "M_" prefix
df_long <- df_long %>%
  mutate(Species = str_remove(Species, "^M_"))
df_long$Species<-as.factor(df_long$Species)

Esc_data<-full_join(Esc_data,df_long)
Esc_data$True_esc<-if_else(is.na(Esc_data$Value),Esc_data$Obs,Esc_data$Pred)
Esc_data$True_LCI<-if_else(is.na(Esc_data$Value),Esc_data$Obs,Esc_data$Pred_LCI)
Esc_data$True_UCI<-if_else(is.na(Esc_data$Value),Esc_data$Obs,Esc_data$Pred_UCI)
Esc_data$est<-if_else(is.na(Esc_data$Value),0,Esc_data$Pred)
Esc_data%>%group_by(Species)%>%summarise(N=sum(True_esc))

write.csv(Esc_data, "./Output/total_Daily_Esc_est.csv")

Total_Pred_mcmc_samples <- coda.samples(model, variable.names=c("RunSize"), n.iter=100000)
Total_Pred<-array(
  as.numeric(summary(Total_Pred_mcmc_samples)$quantiles[,c("2.5%","50%","97.5%")]),
  dim = c(dim(N_ds)[2], 3),
  dimnames = list(
    unique(passage_data$Species),
    as.character(c("Total_Pred_LCI","Total_Pred","Total_Pred_UCI"))  # <- convert here
  )
)



Total_Pred_df <- as.data.frame(Total_Pred) %>%
  tibble::rownames_to_column("Species")
Total_Pred_df


# Save your dataframe (e.g., df) to Excel
write.csv(Total_Pred_df, "./Output/total_Esc_est.csv")
