library(dplyr)
library(purrr)
library(reshape2)
library(english)
# Stratified data -----------------------------------------------------

Esc_data<-read.csv("./Output/total_Daily_Esc_est.csv")
long_passage_data<-Esc_data[,c("Species","Date","True_esc")]%>%
  filter(!is.na(True_esc))
long_passage_data$Count<-long_passage_data$True_esc
long_passage_data<- long_passage_data %>% group_by(Species) %>% mutate(cs = cumsum(Count))
long_passage_data<- long_passage_data %>% group_by(Species) %>% mutate(cPr = cs/max(cs))
long_passage_data$strata<-cut(as.numeric(long_passage_data$cPr), breaks = c(0, 0.25, 0.5, 0.75, 1), 
                         labels = F, include.lowest = T)

ASL_data <- read.csv("./Data/Salmon_River_ASL_data.csv")
ASL_data <- ASL_data[,c("Date","Age","Sex","MEFL","Species")]

#ASL_data <- na.omit(ASL_data)
ASL_data$Date<-as.numeric(ASL_data$Date)
ASL_data$Date<-(as.Date(ASL_data$Date, origin = "1899-12-30"))
ASL_data$counts <- if_else(is.na(ASL_data$Age),NA,1)
long_passage_data$Date<-as.Date(long_passage_data$Date)
long_passage_data
#find passage dates by quarterly
RunTime<-data.frame(data.frame(long_passage_data  %>% group_by(Species) %>% summarize(max(as.Date(Date+1, origin = "1899-12-30")[cPr<=0.25]))),
                    data.frame(long_passage_data  %>% group_by(Species) %>% summarize(max(as.Date(Date+1, origin = "1899-12-30")[cPr<=0.5])))[,2],
                    data.frame(long_passage_data  %>% group_by(Species) %>% summarize(max(as.Date(Date+1, origin = "1899-12-30")[cPr<=0.75])))[,2])
colnames(RunTime) <- c("Species","q1","q2","q3")
write.csv(RunTime, "./Output/RunTime.csv")

ASL_data <- ASL_data %>%
  mutate(Date = as.Date(Date)) %>%
  left_join(RunTime, by = "Species") %>%
  mutate(
    strata = case_when(
      Date <= as.Date(q1) ~ 1,
      Date > as.Date(q1) & Date <= as.Date(q2) ~ 2,
      Date > as.Date(q2) & Date <= as.Date(q3) ~ 3,
      Date > as.Date(q3) ~ 4,
      TRUE ~ NA_real_
    )
  )
#convert European age to total age
ASL_data$Total_age<-ASL_data$Age
  #as.numeric(substr(ASL_data$Age, 1, 1))+as.numeric(substr(ASL_data$Age, 3, 3))+1

# data structure ---------------------------------------------------
# Suppose you have the following data frame summarizing weir samples by stratum:
# n_ijkm = number of fish in each stratum m of species i, sex j, age k
# n_++km = total fish sampled in stratum m of species i
# N_im = total number of fish of species i passing in stratum m (N_{+m})
# x_ijklm = vector of individual lengths for each fish in that stratum/category

n_ijkm <- ASL_data%>%group_by(Species,Total_age,Sex,strata)%>%
  summarize(n_ijkm = sum(counts, na.rm=TRUE))

n_im <- ASL_data%>%group_by(Species,strata)%>%
  summarize(n_im = sum(counts, na.rm=TRUE)) 

N_im <- long_passage_data%>%group_by(Species,strata)%>%
  summarize(N_im = sum(Count, na.rm=TRUE)) 

N_m<- long_passage_data%>%group_by(Species)%>%
  summarize(N_m = sum(Count, na.rm=TRUE)) 
df <- as.data.frame((full_join(N_im,full_join(n_ijkm,n_im))))
df <-(full_join(df,N_m))

group_keys <- df %>%
  select(Species, Sex, Total_age, strata)

# list of fish lengths by row (stratum x group)
ASL_data<-full_join(df,ASL_data)
ASL_grouped <- ASL_data %>%
  group_by(Species, Sex, Total_age, strata) %>%
  summarise(MEFL_list = list(MEFL), .groups = "keep")

# Join ASL_grouped to group_keys to get exact same row order as df
ASL_ordered <- group_keys %>%
  left_join(ASL_grouped, by = c("Species", "Sex", "Total_age", "strata"))
lengths_list <- ASL_ordered$MEFL_list


# Add p_hat, var_p, N_hat, var_N -------------------------------------------
df <- df %>%
  mutate(
    p_hat = if_else(is.na(n_ijkm/n_im),1,n_ijkm/n_im), #Eq.1
    var_p = (1 - n_im / N_im) * p_hat * (1 - p_hat) / (n_im - 1), #Eq.2
    N_hat = N_im * p_hat, #Eq.3
    var_N = N_im^2 * var_p, #Eq.4
    mean_length = sapply(lengths_list,function(x) mean(x, na.rm=TRUE)),
    var_mean_length = sapply(lengths_list, function(.x) var(.x) / (length(.x) * (length(.x) - 1))),
    U_Range = sapply(lengths_list, max),
    L_Range = sapply(lengths_list, min),
    n = if_else(is.na(n_ijkm),0,n_ijkm)
  )

df_strat<-df %>%
  mutate(
      p_hat = p_hat,
      se_p = sqrt(var_p),
      N_hat = N_hat,
      se_N = sqrt(var_N),
      mu_bar = mean_length,
      se_mu_bar = sqrt(var_mean_length),
      Range =ifelse(is.na(L_Range),'',paste(L_Range,"-",U_Range)),
      n = n
    )
df_strat

# Helper function to compute weighted means & variances --------------------
compute_group_stats <- function(data) {
  numerator <- sum(if_else(is.na(data$n_ijkm),0,data$N_hat) * data$mean_length, na.rm=TRUE)
  denominator <- sum(if_else(is.na(data$n_ijkm),0,data$N_hat), na.rm=TRUE)
  mu_bar <- numerator / denominator
 # Delta method variance for overall mean length ---------------------------  
  term1 <- sum(data$var_N * ((data$mean_length - mu_bar) / denominator)^2, na.rm=TRUE)
  term2 <- sum((data$N_hat / denominator)^2 * data$var_mean_length, na.rm=TRUE)
  var_mu_bar <- term1 + term2
  
  list(
    p_hat = sum((data$N_im / data$N_m)* data$p_hat , na.rm=TRUE),
    var_p = sum((data$N_im / data$N_m)^2 * data$var_p, na.rm=TRUE),
    N_hat = sum(data$N_hat, na.rm=TRUE),
    var_N = sum(data$var_N, na.rm=TRUE),
    mu_bar = mu_bar,
    se_mu_bar = sqrt(var_mu_bar),
    Range = ifelse(is.infinite(min(data$L_Range, na.rm=TRUE)),'',paste(min(data$L_Range, na.rm=TRUE),
                  "-",max(data$U_Range, na.rm=TRUE))),
    n = sum(data$n, na.rm=TRUE)
  )
}
df
# Group 1: Species x Sex x Age ---------------------------------------------
df %>%
  group_by(Species)%>%
summarise(numerator = sum(if_else(is.na(n_ijkm),0,N_hat) * mean_length, na.rm=TRUE),
denominator = sum(if_else(is.na(n_ijkm),0,N_hat), na.rm=TRUE),
mu_bar = numerator / denominator)

group1 <- df %>%
  group_by(Species, Sex, Total_age) %>%
  group_modify(~ {
    res <- compute_group_stats(.x)
    tibble(
      p_hat = res$p_hat,
      se_p = sqrt(res$var_p),
      N_hat = res$N_hat,
      se_N = sqrt(res$var_N),
      mu_bar = res$mu_bar,
      se_mu_bar = res$se_mu_bar,
      Range = res$Range,
      n = res$n
    )
  })
group1
# Group 2: Species x Sex (sum over age) ------------------------------------
group2 <- df %>%
  group_by(Species, Sex) %>%
  group_modify(~ {
    res <- compute_group_stats(.x)
    tibble(
      p_hat = res$p_hat,
      se_p = sqrt(res$var_p),
      N_hat = res$N_hat,
      se_N = sqrt(res$var_N),
      mu_bar = res$mu_bar,
      se_mu_bar = res$se_mu_bar,
      Range = res$Range,
      n = res$n
    )
  })


# Group 3: Species x Age (sum over sex) ------------------------------------
group3 <- df %>%
  group_by(Species, Total_age) %>%
  group_modify(~ {
    res <- compute_group_stats(.x)
    tibble(
      p_hat = res$p_hat,
      se_p = sqrt(res$var_p),
      N_hat = res$N_hat,
      se_N = sqrt(res$var_N),
      mu_bar = res$mu_bar,
      se_mu_bar = res$se_mu_bar,
      Range = res$Range,
      n = res$n
    )
  })

# Group 4: Species only ----------------------------------------------------
group4 <- df %>%
  group_by(Species) %>%
  group_modify(~ {
    res <- compute_group_stats(.x)
    tibble(
      p_hat = res$p_hat,
      se_p = sqrt(res$var_p),
      N_hat = res$N_hat,
      se_N = sqrt(res$var_N),
      mu_bar = res$mu_bar,
      se_mu_bar = res$se_mu_bar,
      Range = res$Range,
      n = res$n
    )
  })
group4$N_hat<-Total_Pred_df$Total_Pred
group4$se_N<-((Total_Pred_df$Total_Pred_UCI-Total_Pred_df$Total_Pred)/1.96)
group4$se_p<-0
group4
# Output summary tables ----------------------------------------------------
group1$Sex[is.na(group1$Sex)]<-"Unknown"
group2$Sex[is.na(group2$Sex)]<-"Unknown"
#a<-ASL_data%>%group_by(Species,Total_age,Sex,strata)%>%
 # summarize(a = sum(!is.na(n_ijkm)&is.na(Total_age)))

a1<-ASL_data%>%group_by(Species,Total_age,Sex)%>%
  summarize(a = sum(!is.na(n_ijkm)&is.na(Total_age)))
a2<-ASL_data%>%group_by(Species,Sex)%>%
  summarize(a = sum(!is.na(n_ijkm)&is.na(Total_age)))
a3<-ASL_data%>%group_by(Species,Total_age)%>%
  summarize(a = sum(!is.na(n_ijkm)&is.na(Total_age)))
a4<-ASL_data%>%group_by(Species)%>%
  summarize(a = sum(!is.na(n_ijkm)&is.na(Total_age)))
group1 <-left_join(group1,a1)
group2 <-left_join(group2,a2)
group3 <-left_join(group3,a3)
group4 <-left_join(group4,a4)
write.csv(group1, "./Output/SP_age_sex_Length.csv")
write.csv(group2, "./Output/SP_sex.csv")
write.csv(group3, "./Output/SP_age.csv")
write.csv(group4, "./Output/SP.csv")

Strata_sex <- df %>%
  group_by(Species,strata, Sex) %>%
  group_modify(~ {
    res <- compute_group_stats(.x)
    tibble(
      p_hat = res$p_hat,
      se_p = sqrt(res$var_p),
      N_hat = res$N_hat,
      se_N = sqrt(res$var_N),
      mu_bar = res$mu_bar,
      se_mu_bar = res$se_mu_bar,
      Range = res$Range,
      n = res$n
    )
  })

Strata <- df %>%
  group_by(Species,strata) %>%
  group_modify(~ {
    res <- compute_group_stats(.x)
    tibble(
      p_hat = res$p_hat,
      se_p = sqrt(res$var_p),
      N_hat = res$N_hat,
      se_N = sqrt(res$var_N),
      mu_bar = res$mu_bar,
      se_mu_bar = res$se_mu_bar,
      Range = res$Range,
      n = res$n
    )
  })


Strata_Age <- df %>%
  group_by(Species,strata, Total_age) %>%
  group_modify(~ {
    res <- compute_group_stats(.x)
    tibble(
      p_hat = res$p_hat,
      se_p = sqrt(res$var_p),
      N_hat = res$N_hat,
      se_N = sqrt(res$var_N),
      mu_bar = res$mu_bar,
      se_mu_bar = res$se_mu_bar,
      Range = res$Range,
      n = res$n
    )
  })

Strata_sex_Age <- df %>%
  group_by(Species,strata, Sex,Total_age) %>%
  group_modify(~ {
    res <- compute_group_stats(.x)
    tibble(
      p_hat = res$p_hat,
      se_p = sqrt(res$var_p),
      N_hat = res$N_hat,
      se_N = sqrt(res$var_N),
      mu_bar = res$mu_bar,
      se_mu_bar = res$se_mu_bar,
      Range = res$Range,
      n = res$n
    )
  })

s_a1<-ASL_data%>%group_by(Species,strata,Total_age,Sex)%>%
  summarize(a = sum(!is.na(n_ijkm)&is.na(Total_age)))
s_a2<-ASL_data%>%group_by(Species,strata,Sex)%>%
  summarize(a = sum(!is.na(n_ijkm)&is.na(Total_age)))
s_a3<-ASL_data%>%group_by(Species,strata,Total_age)%>%
  summarize(a = sum(!is.na(n_ijkm)&is.na(Total_age)))
s_a4<-ASL_data%>%group_by(Species,strata)%>%
  summarize(a = sum(!is.na(n_ijkm)&is.na(Total_age)))
Strata_sex_Age <-left_join(Strata_sex_Age,s_a1)
Strata_sex <-left_join(Strata_sex,s_a2)
Strata_Age <-left_join(Strata_Age,s_a3)
Strata <-left_join(Strata,s_a4)


D_R<-ASL_data%>%group_by(Species,strata)%>%
  summarize(start_date = min(Date),
            end_date = max(Date))

Strata_sex_Age <-left_join(Strata_sex_Age,D_R)
Strata_sex <-left_join(Strata_sex,D_R)
Strata_Age <-left_join(Strata_Age,D_R)
Strata <-left_join(Strata,D_R)
Strata_sex_Age
write.csv(Strata_Age, "./Output/Strata_Sex_Age.csv")
write.csv(Strata_Age, "./Output/Strata_Age.csv")
write.csv(Strata, "./Output/Strata.csv")
write.csv(Strata_sex, "./Output/Strata_sex.csv")