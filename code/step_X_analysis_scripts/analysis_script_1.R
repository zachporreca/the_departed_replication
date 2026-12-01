############################################################################################################
###################### ANALYSIS SCRIPT 1: THIS SCRIPT REPLICATES INTRODUCTORY RESULTS ######################
######################                    FIGURES AND TABLES FOR OUTCOMES/FEATURES    ######################
######################                    RELYING SOLELY ON CENSUS LINKAGE DATA       ######################
######################                    FOR YEARS 1900-1940                         ######################
############################################################################################################


load("analysis_data/combined_df.rda")

library(fixest)
mori=unique(combined_df$city_hex[which(combined_df$fixed_mori_set==1)]) #fixed mori set (1900-1920) locations- 667
mafia_book_geo=unique(combined_df[which(combined_df$mafia_book_geo==1), "city_hex"]) #hexagons containing geocoded locations of 1959 mafia actiivty- 265
mafia_book_hex=unique(combined_df[which(combined_df$mafia_book_hex==1), "city_hex"]) #hexagons containing 1900-1920 census of locations of future 1959 mafia members- 149
combined_df$fixed_damiani_cutrera_set=ifelse(combined_df$city_hex %in% unique(combined_df$city_hex[which(combined_df$any_cutrera_or_damiani_maps_sicilians==1)]), 1, 0)
    #superset of damiani and cutrera is wider by construction

####something to note: feols(fixed_mori_set~mafia_pre_geo|city, data=combined_df[which(combined_df$year==1920),])

#######################
##### TABLE 3 #########
#######################
feols(mafia_book_hex~fixed_mori_set|city, data=combined_df[which(combined_df$year==1920),])
feols(mafia_book_hex~fixed_mori_set+any_sicilians|city, data=combined_df[which(combined_df$year==1920),])
feols(mafia_book_hex~fixed_mori_set+any_sicilians+any_cutrera_or_damiani_maps_sicilians+mafia_pre_geo|city, data=combined_df[which(combined_df$year==1920),])
feols(mafia_book_hex~fixed_mori_set|city, data=combined_df[which(combined_df$year==1920 & combined_df$fixed_damiani_cutrera_set==1),])

feols(mafia_book_geo~fixed_mori_set|city, data=combined_df[which(combined_df$year==1920),])
feols(mafia_book_geo~fixed_mori_set+any_sicilians|city, data=combined_df[which(combined_df$year==1920),])
feols(mafia_book_geo~fixed_mori_set+any_sicilians+any_cutrera_or_damiani_maps_sicilians+mafia_pre_geo|city, data=combined_df[which(combined_df$year==1920),])
feols(mafia_book_geo~fixed_mori_set|city, data=combined_df[which(combined_df$year==1920 & combined_df$fixed_damiani_cutrera_set==1),])

############################################################
############## FIGURE REPLICATIONS #########################
############################################################

########################
##### FIGURE 1 #########
########################
#PANEL A- PROPORTION OF FUTURE 1959 MAFIA MEMBERS' 1900-1920 CENSUS LOCATIONS OCCURING IN 1920-FIXED MORI AREAS
length(mafia_book_hex[which((mafia_book_hex %in% mori)==TRUE)])/length(mafia_book_hex)
bs_vec=vector(mode="numeric", length=1000)
for (i in 1:length(bs_vec)){
  bs_sample=sample(unique(combined_df[which(combined_df$year==1920),"city_hex"]), size=length(mori), replace = FALSE)
  bs_vec[i]=length(bs_sample[which((mafia_book_hex %in% bs_sample)==TRUE)])/length(bs_sample)
}
value=length(mafia_book_hex[which((mafia_book_hex %in% mori)==TRUE)])/length(mafia_book_hex)
2*(1-pnorm(abs((value-mean(bs_vec))/sd(bs_vec))))
hist(bs_vec, breaks = 10, xlim=c(0.00, 0.85), freq=FALSE, main="Samples Drawn from All Cities", xlab = "Proportion of Known Mafia in Census in Sample")
abline(v=value, col="red", lwd=2, lty=2)

#PANEL B- PROPORTION OF FUTURE 1959 MAFIA ACTIVITY OCCURING IN 1920-FIXED MORI AREAS
length(mafia_book_geo[which((mafia_book_geo %in% mori)==TRUE)])/length(mafia_book_geo)
bs_vec=vector(mode="numeric", length=1000)
for (i in 1:length(bs_vec)){
  bs_sample=sample(unique(combined_df[which(combined_df$year==1920),"city_hex"]), size=length(mori), replace = FALSE)
  bs_vec[i]=length(bs_sample[which((mafia_book_geo %in% bs_sample)==TRUE)])/length(bs_sample)
}
value=length(mafia_book_geo[which((mafia_book_geo %in% mori)==TRUE)])/length(mafia_book_geo)
2*(1-pnorm(abs((value-mean(bs_vec))/sd(bs_vec))))
hist(bs_vec, breaks = 20, xlim=c(0.00, 0.70),freq=FALSE, main="Samples Drawn from All Cities", xlab = "Proportion of Known Mafia Locations in Sample")
abline(v=value, col="red", lwd=2, lty=2)

########################
##### FIGURE 7 #########
########################
coefplot(feols(incarc_cs_per_10k~i(year,fixed_mori_set, ref=1920)+any_sicilians+ital_prop|city_hex+year, data=combined_df, cluster=~city_hex+year),keep="year::")
coefplot(feols(incarc_cs_per_10k~i(year,fixed_mori_set, ref=1920)+any_sicilians+ital_prop+any_cutrera_or_damiani_maps_sicilians|city_hex+year, data=combined_df, cluster=~city_hex),keep="year::")
coefplot(feols(incarc_cs_per_10k~i(year,fixed_mori_set, ref=1920)+any_sicilians+ital_prop+any_cutrera_or_damiani_maps_sicilians+mafia_pre_geo|city_hex+year, data=combined_df, cluster=~city_hex),keep="year::")
coefplot(feols(incarc_cs_per_10k~i(year,fixed_mori_set, ref=1920)+any_sicilians+ital_prop+mafia_pre_geo|city_hex+year, data=combined_df, cluster=~city_hex),keep="year::")
coefplot(feols(incarc_cs_per_10k~i(year,fixed_mori_set, ref=1920)+any_sicilians+ital_prop+mafia_pre_geo|city_hex+year, data=combined_df, cluster=~city_hex),keep="year::")
coefplot(feols(incarc_cs_per_10k~i(year,fixed_mori_set, ref=1920)+ital_prop|city_hex+year, data=combined_df[which(combined_df$fixed_damiani_cutrera_set==1),], cluster=~city_hex+year),keep="year::")
summary(feols(incarc_cs_per_10k~i(year,fixed_mori_set, ref=1920)+ital_prop|city_hex+year, data=combined_df[which(combined_df$fixed_damiani_cutrera_set==1),], cluster=~city_hex+year),keep="year::")
summary(feols(incarc_cs_per_10k~i(year,fixed_mori_set, ref=1920)+any_sicilians+ital_prop|city_hex+year, data=combined_df, cluster=~city_hex+year),keep="year::")


########################
##### FIGURE 8 #########
########################
#NEEDS APPROVAL
coefplot(feols(owned~i(year,fixed_mori_set, ref=1920)|city_hex+year, data=combined_df, cluster=~city_hex),keep="year::")
coefplot(feols(owned~i(year,fixed_mori_set, ref=1920)|city_hex+year, data=combined_df, vcov="twoway"),keep="year::")

coefplot(feols(owned~i(year,fixed_mori_set, ref=1920)|city_hex+year, data=combined_df[which(combined_df$fixed_damiani_cutrera_set==1),], cluster=~city_hex),keep="year::")
coefplot(feols(owned~i(year,fixed_mori_set, ref=1920)|city_hex+year, data=combined_df[which(combined_df$fixed_damiani_cutrera_set==1),], vcov="twoway"),keep="year::")
cities=unique(combined_df$city)
for (i in 1:length(cities)){
  print(cities[i])
  print(summary(combined_df[which(combined_df$city==cities[i]),"owned"]))
}
coefplot(feols(owned~i(year,fixed_mori_set, ref=1920)|city_hex+year, data=combined_df[which(combined_df$fixed_damiani_cutrera_set==1 & combined_df$city != "Manhattan"),], vcov="twoway"),keep="year::")
coefplot(feols(owned~i(year,fixed_mori_set, ref=1920)|city_hex+year, data=combined_df[which(combined_df$fixed_damiani_cutrera_set==1 & combined_df$city != "Manhattan"),], cluster=~city_hex),keep="year::")

coefplot(feols(rent~i(year,fixed_mori_set, ref=1920)|city_hex+year, data=combined_df, cluster=~city_hex),keep="year::")
coefplot(feols(rent~i(year,fixed_mori_set, ref=1920)|city_hex+year, data=combined_df, vcov="twoway"),keep="year::")
coefplot(feols(rent~i(year,fixed_mori_set, ref=1920)|city_hex+year, data=combined_df[which(combined_df$fixed_damiani_cutrera_set==1),], cluster=~city_hex),keep="year::")
coefplot(feols(rent~i(year,fixed_mori_set, ref=1920)|city_hex+year, data=combined_df[which(combined_df$fixed_damiani_cutrera_set==1),], vcov="twoway"),keep="year::")
for (i in 1:length(cities)){
  print(cities[i])
  print(summary(combined_df[which(combined_df$city==cities[i]),"rent"]))
}
coefplot(feols(rent~i(year,fixed_mori_set, ref=1920)|city_hex+year, data=combined_df[which(combined_df$fixed_damiani_cutrera_set==1 & combined_df$city != "Detroit"),], vcov="twoway"),keep="year::")
coefplot(feols(rent~i(year,fixed_mori_set, ref=1920)|city_hex+year, data=combined_df[which(combined_df$fixed_damiani_cutrera_set==1 & combined_df$city != "Detroit"),], cluster=~city_hex),keep="year::")

#zach preference is non-renting
combined_df$non_renting=1-combined_df$rent
coefplot(feols(non_renting~i(year,fixed_mori_set, ref=1920)|city_hex+year, data=combined_df, cluster=~city_hex),keep="year::")
coefplot(feols(non_renting~i(year,fixed_mori_set, ref=1920)|city_hex+year, data=combined_df, vcov="twoway"),keep="year::")
coefplot(feols(non_renting~i(year,fixed_mori_set, ref=1920)|city_hex+year, data=combined_df[which(combined_df$fixed_damiani_cutrera_set==1),], cluster=~city_hex),keep="year::")
coefplot(feols(non_renting~i(year,fixed_mori_set, ref=1920)|city_hex+year, data=combined_df[which(combined_df$fixed_damiani_cutrera_set==1),], vcov="twoway"),keep="year::")

#######################################################################################
############## ADDITIONAL SUPPLEMENTAL RESULTS FOR ROBUSTNESS #########################
#######################################################################################

####################################
##### FIGURE 5- ROBUSTNESS #########
####################################
#RELEVANT REPLICATIONS OF FIGURE 5 WITH ALTERNATIVE EXPLANATION RESITRCITIONS PANEL B- PROPORTION OF FUTURE 1959 MAFIA ACTIVITY OCCURING IN 1920-FIXED MORI AREAS
 
  
  #RESTRICTIONS BASED ON LOCATIONS OF CUTRERA/DAMIANI IMMIGRANTS- GEOCODED LOCATIONS OF FUTURE MAFIA ACTIIVTY- RESTRICT PLACEBO DONOR POOL TO ONLY OTHER MAP AREAS
mori=unique(combined_df$city_hex[which(combined_df$fixed_mori_set==1)])
length(mafia_book_geo[which((mafia_book_geo %in% mori)==TRUE)])/length(mafia_book_geo)
bs_vec=vector(mode="numeric", length=1000)
for (i in 1:length(bs_vec)){
  bs_sample=sample(unique(combined_df[which(combined_df$year==1920 & combined_df$fixed_damiani_cutrera_set==1),"city_hex"]), size=length(mori), replace = FALSE)
  bs_vec[i]=length(bs_sample[which((mafia_book_geo %in% bs_sample)==TRUE)])/length(bs_sample)
}
value=length(mafia_book_geo[which((mafia_book_geo %in% mori)==TRUE)])/length(mafia_book_geo)
2*(1-pnorm(abs((value-mean(bs_vec))/sd(bs_vec))))
hist(bs_vec, breaks = 20, xlim=c(0.00, 0.60),freq=FALSE, main="Samples Drawn from All Cities, Limited to Enclaves of Other Mafia Commune Which Mori Excludes", xlab = "Proportion of 1959 Known Mafia Locations in Sample")
abline(v=value, col="red", lwd=2, lty=2)
mori=unique(combined_df$city_hex[which(combined_df$fixed_mori_set==1)]) #fixed mori set (1900-1920) locations- 667


  #RESTRICTIONS BASED ON LOCATIONS OF CUTRERA/DAMIANI IMMIGRANTS- CENSUS LOCAITONS OF FUTURE MAFIOSI- RESTRICT PLACEBO DONOR POOL TO ONLY OTHER MAP AREAS
mori=unique(combined_df$city_hex[which(combined_df$fixed_mori_set==1)])
length(mafia_book_hex[which((mafia_book_hex %in% mori)==TRUE)])/length(mafia_book_hex)
bs_vec=vector(mode="numeric", length=1000)
for (i in 1:length(bs_vec)){
  bs_sample=sample(unique(combined_df[which(combined_df$year==1920 & combined_df$fixed_damiani_cutrera_set==1),"city_hex"]), size=length(mori), replace = FALSE)
  bs_vec[i]=length(bs_sample[which((mafia_book_hex %in% bs_sample)==TRUE)])/length(bs_sample)
}
value=length(mafia_book_hex[which((mafia_book_hex %in% mori)==TRUE)])/length(mafia_book_hex)
2*(1-pnorm(abs((value-mean(bs_vec))/sd(bs_vec))))
hist(bs_vec, breaks = 20, xlim=c(0.00, 0.70),freq=FALSE, main="Samples Drawn from All Cities, Limited to Enclaves of Other Mafia Commune Which Mori Excludes", xlab = "Proportion of Known Mafia Locations in Sample")
abline(v=value, col="red", lwd=2, lty=2)
mori=unique(combined_df$city_hex[which(combined_df$fixed_mori_set==1)]) #fixed mori set (1900-1920) locations- 667


############################################################################################
############## LONGER TABLE REPLICATIONS FOR MORE INVOLVED TABLES ##########################
############################################################################################

#######################
##### TABLE 1 #########
#######################

#######################
##### TABLE 1 #########
#######################
#####MAYBE MORE WORK HERE
combined_df=combined_df[which(combined_df$year==1920),]
combined_df$working_age_pop_prop=combined_df$working_age_pop/combined_df$pop

sicilians=combined_df[which(combined_df$any_sicilians==1),"city_hex"]
mori=combined_df[which(combined_df$fixed_mori_set==1),"city_hex"]
sicilians=setdiff(sicilians, mori)
damiani_cutrera=combined_df[which(combined_df$fixed_damiani_cutrera_set==1),"city_hex"]
damiani_cutrera=setdiff(damiani_cutrera, mori)

sicilian_df=combined_df[which(combined_df$city_hex %in% sicilians),]
sicilian_df$n_hex=nrow(sicilian_df)
sample_superset=setdiff(unique(combined_df[which(combined_df$ital_prop>median(combined_df$ital_prop)),"city_hex"]), append(mori, sicilians))
mori_df=combined_df[which(combined_df$city_hex %in% mori),]
mori_df$n_hex=nrow(mori_df)
damiani_cutrera_df=combined_df[which(combined_df$city_hex %in% damiani_cutrera),]
damiani_cutrera_df$n_hex=nrow(damiani_cutrera_df)

sicilian_df$treat="Non-Mori Sicilian Areas"
mori_df$treat="Mori Areas"
df=rbind.data.frame(sicilian_df, mori_df)

vars <- c("n_hex", "foreign_prop", "ital_prop", "ethnic_frag","working_age_pop_prop", "owned", "rent", "non_renting", "incarc_cs_per_10k", "occ_score", "sei",
          "transportation", "construction", "public_admin", "business_services", "professional_services")

# Initialize output data frame
results <- data.frame(
  Variable = vars,
  Mean1 = NA,
  SD1 = NA,
  Mean2 = NA,
  SD2 = NA,
  Mean_Diff = NA,
  t_stat = NA,
  p_value = NA,
  std_diff=NA
)

df1=mori_df
df2=sicilian_df
# Loop through variables and compute stats
for (i in 2:length(vars)) {
  v <- vars[i]
  x1 <- df1[[v]]
  x2 <- df2[[v]]
  
  # t-test
  t_res <- t.test(x1, x2)
  
  results[i, "Mean1"] <- mean(x1, na.rm = TRUE)
  results[i, "SD1"] <- sd(x1, na.rm = TRUE)
  results[i, "Mean2"] <- mean(x2, na.rm = TRUE)
  results[i, "SD2"] <- sd(x2, na.rm = TRUE)
  results[i, "Mean_Diff"] <- results[i, "Mean2"] - results[i, "Mean1"]
  results[i, "t_stat"] <- t_res$statistic
  results[i, "p_value"] <- t_res$p.value
  results[i, "std_diff"]<- (results[i,"Mean1"]-results[i,"Mean2"])/
    (sqrt(((results[i,"SD1"])^2+(results[i,"SD2"]^2))/2))
  N1=nrow(df1)
  N2=nrow(df2)
}

results[1,2]=nrow(df1)
results[1,4]=nrow(df2)

# Print results
#comparison is other sicilian immigrants (group 2) fixed 1920
print(results[,c(1,2,4,6:ncol(results))])

# R Code for Imbens & Rubin (2015) Section 14.3
# Direct Assessment of Balance in Multivariate Distributions
# Equation 14.9: Multivariate Mahalanobis Distance

multivariate_balance <- function(treated_data, control_data, covariates) {
  # Extract covariate matrices
  X_t <- as.matrix(treated_data[, covariates])
  X_c <- as.matrix(control_data[, covariates])
  
  # Calculate sample means
  X_t_bar <- colMeans(X_t)
  X_c_bar <- colMeans(X_c)
  
  # Calculate sample covariance matrices
  N_t <- nrow(X_t)
  N_c <- nrow(X_c)
  
  # Equation components from the text
  S_c <- (1/(N_c - 1)) * t(X_c - matrix(rep(X_c_bar, N_c), nrow = N_c, byrow = TRUE)) %*% 
    (X_c - matrix(rep(X_c_bar, N_c), nrow = N_c, byrow = TRUE))
  
  S_t <- (1/(N_t - 1)) * t(X_t - matrix(rep(X_t_bar, N_t), nrow = N_t, byrow = TRUE)) %*% 
    (X_t - matrix(rep(X_t_bar, N_t), nrow = N_t, byrow = TRUE))
  
  # Pooled covariance matrix (Σ_c + Σ_t)/2
  S_pooled <- (S_c + S_t) / 2
  
  # Mean difference vector
  mean_diff <- X_t_bar - X_c_bar
  
  # Calculate multivariate balance measure (Equation 14.9)
  # Δ_ct^mv = sqrt((X̄_t - X̄_c)' * ((Σ̂_c + Σ̂_t)/2)^(-1) * (X̄_t - X̄_c))
  Delta_ct_mv <- sqrt(t(mean_diff) %*% solve(S_pooled) %*% mean_diff)
  
  return(as.numeric(Delta_ct_mv))
}

multivariate_balance(df1, df2, c("foreign_prop", "ital_prop", "ethnic_frag", "working_age_pop_prop", "owned",
                                 "incarc_cs_per_10k", "occ_score", "sei", "transportation", "construction", "public_admin",
                                 "business_services", "professional_services"))
multivariate_balance(df1, df2, c("ethnic_frag", 
                                 "incarc_cs_per_10k", "occ_score", "sei", "transportation", "construction", "public_admin",
                                 "business_services", "professional_services"))

#random sampling for empirical p
baseline_mori_to_sicilian=multivariate_balance(df1, df2, c("foreign_prop", "ital_prop", "ethnic_frag", "working_age_pop_prop", "owned",
                                                           "incarc_cs_per_10k", "occ_score", "sei", "transportation", "construction", "public_admin",
                                                           "business_services", "professional_services"))

bs_vec=vector(mode="numeric", length=1000)
for (i in 1:length(bs_vec)){
  bs_sample=sample(sample_superset, size=length(mori), replace = FALSE)
  df_bs=combined_df[which(combined_df$city_hex %in% bs_sample),]
  df_bs$n_hex=nrow(df_bs)
  df_bs$treat="placebo"
  bs_vec[i]=multivariate_balance(df1, df_bs, c("foreign_prop", "ital_prop", "ethnic_frag", "working_age_pop_prop", "owned",
                                               "incarc_cs_per_10k", "occ_score", "sei", "transportation", "construction", "public_admin",
                                               "business_services", "professional_services"))
}
value=baseline_mori_to_sicilian
2*(1-pnorm(abs((value-mean(bs_vec)/sd(bs_vec)))))
hist(bs_vec, breaks = 20, freq=FALSE, main="Distribution of Multivariate Balance Statistics From Random Samples of Above Median Italian Dists", xlab = "Multivariate Balance Stats")
abline(v=value, col="red", lwd=2, lty=2)

####  SECOND COMPARISON IS BETWEEN MORI AND NON-MORI DAMIANO AND CUTRERA MAPS
damiani_cutrera_df$treat="Non-Mori Damiani and Cutrera Map Areas"
mori_df$treat="Mori Areas"
df=rbind.data.frame(damiani_cutrera_df, mori_df)
sample_superset=setdiff(unique(combined_df[which(combined_df$ital_prop>median(combined_df$ital_prop)),"city_hex"]), append(mori, damiani_cutrera))


vars <- c("n_hex", "foreign_prop", "ital_prop", "ethnic_frag","working_age_pop_prop", "owned", "rent", "non_renting", "incarc_cs_per_10k", "occ_score", "sei",
          "transportation", "construction", "public_admin", "business_services", "professional_services")

# Initialize output data frame
results <- data.frame(
  Variable = vars,
  Mean1 = NA,
  SD1 = NA,
  Mean2 = NA,
  SD2 = NA,
  Mean_Diff = NA,
  t_stat = NA,
  p_value = NA,
  std_diff=NA
)

df1=mori_df
df2=damiani_cutrera_df
# Loop through variables and compute stats
for (i in 2:length(vars)) {
  v <- vars[i]
  x1 <- df1[[v]]
  x2 <- df2[[v]]
  
  # t-test
  t_res <- t.test(x1, x2)
  
  results[i, "Mean1"] <- mean(x1, na.rm = TRUE)
  results[i, "SD1"] <- sd(x1, na.rm = TRUE)
  results[i, "Mean2"] <- mean(x2, na.rm = TRUE)
  results[i, "SD2"] <- sd(x2, na.rm = TRUE)
  results[i, "Mean_Diff"] <- results[i, "Mean2"] - results[i, "Mean1"]
  results[i, "t_stat"] <- t_res$statistic
  results[i, "p_value"] <- t_res$p.value
  results[i, "std_diff"]<- (results[i,"Mean1"]-results[i,"Mean2"])/
    (sqrt(((results[i,"SD1"])^2+(results[i,"SD2"]^2))/2))
  N1=nrow(df1)
  N2=nrow(df2)
}

results[1,2]=nrow(df1)
results[1,4]=nrow(df2)

# Print results
#comparison is other sicilian immigrants (group 2) fixed 1920
print(results[,c(1,2,4,6:ncol(results))])

# R Code for Imbens & Rubin (2015) Section 14.3
# Direct Assessment of Balance in Multivariate Distributions
# Equation 14.9: Multivariate Mahalanobis Distance


multivariate_balance(df1, df2, c("foreign_prop", "ital_prop", "ethnic_frag", "working_age_pop_prop", "owned",
                                 "incarc_cs_per_10k", "occ_score", "sei", "transportation", "construction", "public_admin",
                                 "business_services", "professional_services"))
multivariate_balance(df1, df2, c("ethnic_frag", 
                                 "incarc_cs_per_10k", "occ_score", "sei", "transportation", "construction", "public_admin",
                                 "business_services", "professional_services"))

#random sampling for empirical p
baseline_mori_to_sicilian=multivariate_balance(df1, df2, c("foreign_prop", "ital_prop", "ethnic_frag", "working_age_pop_prop", "owned",
                                                           "incarc_cs_per_10k", "occ_score", "sei", "transportation", "construction", "public_admin",
                                                           "business_services", "professional_services"))

bs_vec=vector(mode="numeric", length=1000)
for (i in 1:length(bs_vec)){
  bs_sample=sample(sample_superset, size=length(mori), replace = FALSE)
  df_bs=combined_df[which(combined_df$city_hex %in% bs_sample),]
  df_bs$n_hex=nrow(df_bs)
  df_bs$treat="placebo"
  bs_vec[i]=multivariate_balance(df1, df_bs, c("foreign_prop", "ital_prop", "ethnic_frag", "working_age_pop_prop", "owned",
                                               "incarc_cs_per_10k", "occ_score", "sei", "transportation", "construction", "public_admin",
                                               "business_services", "professional_services"))
}
value=baseline_mori_to_sicilian
2*(1-pnorm(abs((value-mean(bs_vec)/sd(bs_vec)))))
hist(bs_vec, breaks = 20, freq=FALSE, main="Distribution of Multivariate Balance Statistics From Random Samples of Above Medial Italian Dists", xlab = "Multivariate Balance Stats")
abline(v=value, col="red", lwd=2, lty=2)
