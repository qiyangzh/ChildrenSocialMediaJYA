########################################################################################################
# Social Media Children Mental Health Interventions
########################################################################################################
# Authors: Qiyang Zhang
# Contact: qiyang39@nus.edu.sg
# Created: 2025/11/03

# This file analyzes the included studies in the School-based Mental Health Interventions systematic 
# review, including preparing the data for analysis and meta-regressions.

########################################################################################################
# Initial Set-up
########################################################################################################
# Clear workspace
rm(list=ls(all=TRUE))

# Load packages
test<-require(googledrive)   #all gs_XXX() functions for reading data from Google
if (test == FALSE) {
  install.packages("googledrive")
  require(googledrive)
}
test<-require(googlesheets4)   #all gs_XXX() functions for reading data from Google
if (test == FALSE) {
  install.packages("googlesheets4")
  require(googlesheets4)
}
test<-require(plyr)   #rename()
if (test == FALSE) {
  install.packages("plyr")
  require(plyr)
}
test<-require(metafor)   #escalc(); rma();
if (test == FALSE) {
  install.packages("metafor")
  require(metafor)
}
test<-require(robumeta)
if (test == FALSE) {
  install.packages("robumeta")
  require(robumeta)
}
test<-require(weightr) #selection modeling
if (test == FALSE) {
  install.packages("weightr")
  require(weightr)
}
test<-require(clubSandwich) #coeftest
if (test == FALSE) {
  install.packages("clubSandwich")
  require(clubSandwich)
}
test<-require(tableone)   #CreateTableOne()
if (test == FALSE) {
  install.packages("tableone")
  require(tableone)
}
test<-require(flextable)   
if (test == FALSE) {
  install.packages("flextable")
  require(flextable)
}
test<-require(officer)   
if (test == FALSE) {
  install.packages("officer")
  require(officer)
}
test<-require(tidyverse)   
if (test == FALSE) {
  install.packages("tidyverse")
  require(tidyverse)
}
test<-require(ggrepel)   
if (test == FALSE) {
  install.packages("ggrepel")
  require(ggrepel)
}
test<-require(dplyr)   
if (test == FALSE) {
  install.packages("dplyr")
  require(dplyr)
}
rm(test)

########################################################################################################
# Load data
########################################################################################################
# set up to load from Google
drive_auth(email = "zhangqiyang0329@gmail.com")
id <- drive_find(pattern = "Children_Social_Media", type = "spreadsheet")$id[1]

# load findings and studies
gs4_auth(email = "zhangqiyang0329@gmail.com")
findings <- read_sheet(id, sheet = "Findings", col_types = "c")
studies <- read_sheet(id, sheet = "Studies", col_types = "c")   # includes separate effect sizes for each finding from a study

rm(id)

########################################################################################################
# Clean data
########################################################################################################
# remove any empty rows & columns
studies <- subset(studies, is.na(studies$Study)==FALSE)
findings <- subset(findings, is.na(findings$Study)==FALSE)
studies <- subset(studies, is.na(studies$Drop)==TRUE)
findings <- subset(findings, is.na(findings$Drop) == TRUE)

# merge dataframes
full <- merge(studies, findings, by = c("Study"), all = TRUE, suffixes = c(".s", ".f"))
full <- subset(full, is.na(full$Drop.s)==TRUE)
full <- subset(full, is.na(full$Drop.f)==TRUE)
full <- subset(full, is.na(full$Authors.s)!=TRUE)

# format to correct variable types
names(full)[names(full) == "Control.Waitlist...23"] <- "Control.Waitlist"
nums <- c("Treatment.N.original", "Control.N.original", "Sample size", 
          "Treatment.Cluster", "Control.Cluster", 
          "T_Mean_Pre", "T_SD_Pre", "C_Mean_Pre", 
          "C_SD_Pre", "T_Mean_Post", "T_SD_Post", 
          "C_Mean_Post", "C_SD_Post", "Randomized", 
          "CBT","Clustered", "Number.of.sessionsORmodules",
          "Universal", "Duration.weeks",
          "Female", "Age.mean", "Self.guided",
          "Follow-up", "Control.Waitlist", "Clinical",
          "Published Year.s")

full[nums] <- lapply(full[nums], as.numeric)
rm(nums)

###############################################################
#Create unique identifiers (ES, study, program)
###############################################################
full$ESId <- as.numeric(rownames(full))
full$StudyID <- as.numeric(as.factor(full$Study))
summary(full$StudyID)
########################################################################################################
# Prep data
########################################################################################################
##### Calculate ESs #####
# calculate pretest ES, SMD is standardized mean difference
full <- escalc(measure = "SMD", m1i = T_Mean_Pre, sd1i = T_SD_Pre, n1i = Treatment.N.original,
               m2i = C_Mean_Pre, sd2i = C_SD_Pre, n2i = Control.N.original, data = full)
full$vi <- NULL
full <- plyr::rename(full, c("yi" = "ES_Pre"))

# calculate posttest ES
full <- escalc(measure = "SMD", m1i = T_Mean_Post, sd1i = T_SD_Post, n1i = Treatment.N.original,
               m2i = C_Mean_Post, sd2i = C_SD_Post, n2i = Control.N.original, data = full)
full$vi <- NULL
full <- plyr::rename(full, c("yi" = "ES_Post"))

# calculate DID (post ES - pre ES)
full$ES_DID <- full$ES_Post - full$ES_Pre

full$ES_DID[which(is.na(full$ES_DID)==TRUE & is.na(full$ES)==FALSE)] <- full$ES[which(is.na(full$ES_DID)==TRUE & is.na(full$ES)==FALSE)]
full$Effect.Size <- as.numeric(full$ES_DID)
full$Effect.Size <- as.numeric(full$Effect.Size)

###############################################################
#Calculate meta-analytic variables: Sample sizes
###############################################################
#create full sample/total clusters variables
full$Sample <- full$Treatment.N.original + full$Control.N.original
full$Cluster_Total <- full$Treatment.Cluster+full$Control.Cluster

###################################
#Create dummies
###################################
full$Smallsample <- 0
full$Smallsample[which(full$Sample<=250)] <- 1

full$Longduration <- 0
full$Longduration[which(full$Duration.weeks>=5)] <- 1

#####################
#Centering, when there is missing value, this won't work
#####################
full$Intensity <- full$Number.of.sessionsORmodules/full$Duration.weeks
full$Intensity.c <- full$Intensity - mean(full$Intensity)

full$LowAttrition <- 0
full$LowAttrition[which(full$Attrition < 0.2)] <- 1

full$HighIntensity <- 0
full$HighIntensity[which(full$`Intensity.c` > 0)] <- 1
  
full$FemalePercent <- full$Female/full$`Sample.size`
full$FiftyPercentFemale <- 0
full$FiftyPercentFemale[which(full$`FemalePercent` > 0.50)] <- 1

full$SeventyFemale <- 0
full$SeventyFemale[which(full$`FemalePercent` > 0.70)] <- 1
full$SeventyFemale.c <- full$SeventyFemale - mean(full$SeventyFemale)

full$FortySevenFemale <- 0
full$FortySevenFemale[which(full$`FemalePercent` > 0.47)] <- 1
full$FortySevenFemale.c <- full$FortySevenFemale - mean(full$FortySevenFemale)

full$EightyeightFemale <- 0
full$EightyeightFemale[which(full$`FemalePercent` > 0.88)] <- 1
full$EightyeightFemale.c <- full$EightyeightFemale - mean(full$EightyeightFemale)

full$Control.Waitlist.c <- full$Control.Waitlist - mean(full$Control.Waitlist)
full$FiftyPercentFemale.c <- full$FiftyPercentFemale - mean(full$FiftyPercentFemale)

full$CBT.c <- full$CBT - mean(full$CBT)
full$Clinical.c <- full$Clinical - mean(full$Clinical)
full$Self.guided.c <- full$Self.guided - mean(full$Self.guided)

###############################################################
#Calculate meta-analytic variables: Correct ES for clustering (Hedges, 2007, Eq.19)
###############################################################
#first, create an assumed ICC
full$icc <- NA
full$icc[which(full$Clustered == 1)] <- 0.2

#find average students/cluster
full$Treatment.Cluster.n <- NA
full$Treatment.Cluster.n[which(full$Clustered == 1)] <- round(full$Treatment.N.original[which(full$Clustered == 1)]/full$Treatment.Cluster[which(full$Clustered == 1)], 0)
full$Control.Cluster.n <- NA
full$Control.Cluster.n[which(full$Clustered == 1)] <- round(full$Control.N.original[which(full$Clustered == 1)]/full$Control.Cluster[which(full$Clustered == 1)], 0)
# find other parts of equation
full$n.TU <- NA
full$n.TU <- ((full$Treatment.N.original * full$Treatment.N.original) - (full$Treatment.Cluster * full$Treatment.Cluster.n * full$Treatment.Cluster.n))/(full$Treatment.N.original * (full$Treatment.Cluster - 1))
full$n.CU <- NA
full$n.CU <- ((full$Control.N.original * full$Control.N.original) - (full$Control.Cluster * full$Control.Cluster.n * full$Control.Cluster.n))/(full$Control.N.original * (full$Control.Cluster - 1))

# next, calculate adjusted ES, save the originals, then replace only the clustered ones
full$Effect.Size.adj <- full$Effect.Size * (sqrt(1-full$icc*(((full$Sample.size-full$n.TU*full$Treatment.Cluster - full$n.CU*full$Control.Cluster)+full$n.TU + full$n.CU - 2)/(full$Sample.size-2))))

# save originals, replace for clustered
full$Effect.Size.orig <- full$Effect.Size
full$Effect.Size[which(full$Clustered==1)] <- full$Effect.Size.adj[which(full$Clustered==1)]

#reverse all effect sizes
full$Effect.Size[which(full$Clustered==1)] <- full$Effect.Size.adj[which(full$Clustered==1)]

# swaps signs for reverse-coded outcomes (so higher the better effect size for both positive and negative)
full$Effect.Size[which(full$Negative.Outcomes==1)] <- full$Effect.Size[which(full$Negative.Outcomes==1)]*-1

num <- c("Effect.Size")
full[num] <- lapply(full[num], as.numeric)
rm(num)
################################################################
# Calculate meta-analytic variables: Variances (Lipsey & Wilson, 2000, Eq. 3.23)
################################################################
#calculate standard errors
full$se<-sqrt(((full$Treatment.N.original+full$Control.N.original)/(full$Treatment.N.original*full$Control.N.original))+((full$Effect.Size*full$Effect.Size)/(2*(full$Treatment.N.original+full$Control.N.original))))

#calculate variance
full$var<-full$se*full$se

########################################
#meta-regression
########################################
#Null Model
V_list <- impute_covariance_matrix(vi=full$var, cluster=full$StudyID, r=0.8)

MVnull <- rma.mv(yi=Effect.Size,
                 V=V_list,
                 random=~1 | StudyID/ESId,
                 test="t",
                 data=full,
                 method="REML")
MVnull
# Get I2
# See: https://www.metafor-project.org/doku.php/tips:i2_multilevel_multivariate
W <- diag(1/MVnull$vi)
X <- model.matrix(MVnull)
P <- W - W %*% X %*% solve(t(X) %*% W %*% X) %*% t(X) %*% W
# Total
I2 <- round(100 * sum(MVnull$sigma2) / (sum(MVnull$sigma2) + (MVnull$k-MVnull$p)/sum(diag(P))), 4)
I2 
# Broken up (between and within)
I2_part <- round(100 * MVnull$sigma2 / (sum(MVnull$sigma2) + (MVnull$k-MVnull$p)/sum(diag(P))), 4)
I2_part

# #t-test of each covariate#
MVnull.coef <- coef_test(MVnull, cluster=full$StudyID, vcov="CR2")
MVnull.coef

#positive
positive <- subset(full, full$Negative.Outcomes == 0)
V_list_positive <- impute_covariance_matrix(vi=positive$var, cluster=positive$StudyID, r=0.8)

MVnull_positive <- rma.mv(yi=Effect.Size,
                 V=V_list_positive,
                 random=~1 | StudyID/ESId,
                 test="t",
                 data=positive,
                 method="REML")
MVnull_positive
MVnull.coef_positive <- coef_test(MVnull_positive, cluster=positive$StudyID, vcov="CR2")
MVnull.coef_positive

#negative
negative <- subset(full, full$Negative.Outcomes == 1)
V_list_negative <- impute_covariance_matrix(vi=negative$var, cluster=negative$StudyID, r=0.8)

MVnull_negative <- rma.mv(yi=Effect.Size,
                          V=V_list_negative,
                          random=~1 | StudyID/ESId,
                          test="t",
                          data=negative,
                          method="REML")
MVnull_negative
MVnull.coef_negative <- coef_test(MVnull_negative, cluster=negative$StudyID, vcov="CR2")
MVnull.coef_negative
# ### Output prediction interval ###
# dat_clean <- data.frame(yi = full$Effect.Size, se_g = full$se)
# dat_clean <- na.omit(dat_clean)
# 
# yi_clean <- dat_clean$yi
# se_g_clean <- dat_clean$se_g
# install.packages("pimeta")
# library(pimeta)
# 
# pima_result <- pima(yi_clean, se_g_clean, method = "HK")  # Using the Hartung-Knapp method
# 
# print(pima_result)
#Anxiety only
full_anxiety <- subset(full, full$Outcomes == "Anxiety")
V_list_anxiety <- impute_covariance_matrix(vi=full_anxiety$var, cluster=full_anxiety$StudyID, r=0.8)

MVnull_anxiety <- rma.mv(yi=Effect.Size,
                 V=V_list_anxiety,
                 random=~1 | StudyID/ESId,
                 test="t",
                 data=full_anxiety,
                 method="REML")
MVnull_anxiety

# #t-test of each covariate#
MVnull.coef_anxiety <- coef_test(MVnull_anxiety, cluster=full_anxiety$StudyID, vcov="CR2")
MVnull.coef_anxiety
W <- diag(1/MVnull_anxiety$vi)
X <- model.matrix(MVnull_anxiety)
P <- W - W %*% X %*% solve(t(X) %*% W %*% X) %*% t(X) %*% W
# Total
I2 <- round(100 * sum(MVnull_anxiety$sigma2) / (sum(MVnull_anxiety$sigma2) + (MVnull_anxiety$k-MVnull_anxiety$p)/sum(diag(P))), 4)
I2 

#Depression only
full_depression <- subset(full, full$Outcomes == "Depression")
V_list_depression <- impute_covariance_matrix(vi=full_depression$var, cluster=full_depression$StudyID, r=0.8)

MVnull_depression <- rma.mv(yi=Effect.Size,
                         V=V_list_depression,
                         random=~1 | StudyID/ESId,
                         test="t",
                         data=full_depression,
                         method="REML")
MVnull_depression

# #t-test of each covariate#
MVnull.coef_depression <- coef_test(MVnull_depression, cluster=full_depression$StudyID, vcov="CR2")
MVnull.coef_depression
W <- diag(1/MVnull_depression$vi)
X <- model.matrix(MVnull_depression)
P <- W - W %*% X %*% solve(t(X) %*% W %*% X) %*% t(X) %*% W
# Total
I2 <- round(100 * sum(MVnull_depression$sigma2) / (sum(MVnull_depression$sigma2) + (MVnull_depression$k-MVnull_depression$p)/sum(diag(P))), 4)
I2 

#Stress only
full_stress <- subset(full, full$Outcomes == "Stress")
V_list_stress <- impute_covariance_matrix(vi=full_stress$var, cluster=full_stress$StudyID, r=0.8)

MVnull_stress <- rma.mv(yi=Effect.Size,
                            V=V_list_stress,
                            random=~1 | StudyID/ESId,
                            test="t",
                            data=full_stress,
                            method="REML")
MVnull_stress

# #t-test of each covariate#
MVnull.coef_stress <- coef_test(MVnull_stress, cluster=full_stress$StudyID, vcov="CR2")
MVnull.coef_stress
W <- diag(1/MVnull_stress$vi)
X <- model.matrix(MVnull_stress)
P <- W - W %*% X %*% solve(t(X) %*% W %*% X) %*% t(X) %*% W
# Total
I2 <- round(100 * sum(MVnull_stress$sigma2) / (sum(MVnull_stress$sigma2) + (MVnull_stress$k-MVnull_stress$p)/sum(diag(P))), 4)
I2 
# Method:"Control.Waitlist", "Duration.weeks", "Longduration", "CBT","SocialORtask", "Modality","Self.guided", "Theoretical.frameworks"
# Unit:"Smallsample", "Age", "FiftyPercentFemale"
# Outcome: "Follow.up", "Outcomes", "Negative.Outcomes"
# Setting: "Published.Year.s", "Universal", "Clinical","Universal", "WEIRD"
#meta-regression moderators using a fully centered model, "Intensity.c", 
#"Follow.up", "Number.of.sessionsORmodules", "WEIRD",  "HighIntensity", 
#"Smallsample","Universal", "Control.Waitlist",LowAttrition"

#"Outcomes","CBT","Control.Waitlist","FiftyPercentFemale.c", "", EightyeightFemale.c, FortySevenFemale.c
View(full[c("Study", "Effect.Size", "Outcomes", "Above16",
            "SocialORtask",
            "Duration.weeks",
            "Control.Waitlist",
            "CBT",
            "Self.guided",
            "Modality",
            "FiftyPercentFemale",
            "Clinical",
            "Published.Year.s",
            "Platform")])

#take MUOS p <= 0.2
# terms <- c("SocialORtask", "Duration.weeks", "Universal")
# terms <- c("SocialORtask", "Age", "Duration.weeks")
# terms <- c("SocialORtask", "Negative.Outcomes", "Control.Waitlist", "Age")

#interact <- c("SocialORtask*FiftyPercentFemale")
#formula <- reformulate(termlabels = c(terms, interact))

#terms <- c ("Control.Waitlist", "Duration.weeks", "Longduration", "CBT","SocialORtask", "Modality","Self.guided", "Theoretical.frameworks")
#terms <- c("Smallsample", "Age", "FiftyPercentFemale")
#terms <- c("Follow.up", "Outcomes", "Negative.Outcomes")
#terms <- c("Published.Year.s", "Universal", "Clinical","Universal", "WEIRD")

## 1) Your moderator names (unique)
mods_to_try_raw <- unique(c(
  "Age", "Age.mean",  "Above16",
  "SocialORtask",
  "Duration.weeks","Longduration",
  "Number.of.sessionsORmodules", "LowAttrition",
  "Negative.Outcomes",
  "Control.Waitlist",
  "CBT",
  "Self.guided",
  "Modality",
  "Theoretical.frameworks",
  "WEIRD","Follow.up",
  "Smallsample", "Sample.size",
  "FiftyPercentFemale","SeventyFemale","FemalePercent",
  "Clinical",
  "Universal",
  "Published.Year.s",
  "Platform"
))

mods_to_try <- unique(c(
  "Above16",
  "SocialORtask",
  "Duration.weeks",
  "Control.Waitlist",
  "CBT",
  "Self.guided",
  "Modality",
  "FiftyPercentFemale",
  "Clinical",
  "Published.Year.s",
  "Platform"
))
## 2) Run each moderator as a separate meta-regression
results <- setNames(vector("list", length(mods_to_try)), mods_to_try)

for (mod in mods_to_try) {
  
  formula_mod <- reformulate(termlabels = mod)  # e.g., ~ Age
  
  fit <- tryCatch(
    rma.mv(
      yi = Effect.Size,
      V  = V_list,
      mods = formula_mod,
      random = ~ 1 | StudyID/ESId,
      test = "t",
      data = full,
      method = "REML"
    ),
    error = function(e) e
  )
  
  if (inherits(fit, "error")) {
    results[[mod]] <- list(
      moderator = mod,
      formula = deparse(formula_mod),
      error = fit$message
    )
    next
  }
  
  fs <- tryCatch(fitstats(fit), error = function(e) e)
  ct <- tryCatch(coef_test(fit, cluster = full$StudyID, vcov = "CR2"), error = function(e) e)
  
  results[[mod]] <- list(
    moderator = mod,
    formula = deparse(formula_mod),
    MVfull = fit,
    fitstats = fs,
    coef_test_CR2 = ct
  )
}

## 3) Print all results (model summary + fitstats + CR2 tests)
for (mod in names(results)) {
  cat("\n==================================================\n")
  cat("Moderator:", mod, "\n")
  cat("Formula:", results[[mod]]$formula, "\n")
  cat("==================================================\n")
  
  if (!is.null(results[[mod]]$error)) {
    cat("ERROR:\n", results[[mod]]$error, "\n")
    next
  }
  
  cat("\n--- rma.mv summary ---\n")
  print(summary(results[[mod]]$MVfull))
  
  cat("\n--- fitstats() ---\n")
  print(results[[mod]]$fitstats)
  
  cat("\n--- coef_test (CR2; clustered by StudyID) ---\n")
  print(results[[mod]]$coef_test_CR2)
}

## Optional: quick “comparison table” (works if fitstats() returns AIC/BIC/etc.)
# comp <- do.call(rbind, lapply(results, function(x) {
#   if (!is.null(x$error)) return(data.frame(moderator=x$moderator, error=x$error))
#   data.frame(moderator=x$moderator, as.list(x$fitstats))
# }))
# comp
terms <- c("SocialORtask")
formula <- reformulate(termlabels = c(terms))
formula

MVfull <- rma.mv(yi=Effect.Size,
                 V=V_list,
                 mods=formula,
                 random=~1 | StudyID/ESId,
                 test="t",
                 data=full,
                 method="REML")
MVfull
fitstats <- fitstats(MVfull)
fitstats
#t-test of each covariate#
MVfull.coef <- coef_test(MVfull, cluster=full$StudyID, vcov="CR2")
MVfull.coef
var.null <- sum(MVnull$sigma2)
var.full <- sum(MVfull$sigma2)
R2 <- (var.null - var.full) / var.null
R2
R2_level <- (MVnull$sigma2 - MVfull$sigma2) / MVnull$sigma2
R2_level
#################################################################################
# Marginal Means
#################################################################################
# re-run model for each moderator to get marginal means for each #
# set up table to store results
# means <- data.frame(moderator = character(0), group = character(0), beta = numeric(0), SE = numeric(0), 
#                     tstat = numeric(0), df = numeric(0), p_Satt = numeric(0))
# mods <- c("as.factor(Clinical)", "as.factor(Above16)", "as.factor(Self.guided)", 
#           "as.factor(Control.Waitlist)",
#           "as.factor(SocialORtask)", "as.factor(SeventyFemale)")
# 
# for(i in 1:length(mods)){
#   # i <- 1
#   formula <- reformulate(termlabels = c(mods[i], terms, "-1"))   # Worth knowing - if you duplicate terms, it keeps the first one
#   mod_means <- rma.mv(yi=Effect.Size, #effect size
#                       V = V_list, #variance (tHIS IS WHAt CHANGES FROM HEmodel)
#                       mods = formula, #ADD COVS HERE
#                       random = ~1 | StudyID/ESId, #nesting structure
#                       test= "t", #use t-tests
#                       data=full, #define data
#                       method="REML") #estimate variances using REML
#   coef_mod_means <- as.data.frame(coef_test(mod_means,#estimation model above
#                                             cluster=full$StudyID, #define cluster IDs
#                                             vcov = "CR2")) #estimation method (CR2 is best)
#   # limit to relevant rows (the means you are interested in)
#   coef_mod_means$moderator <- gsub(x = mods[i], pattern = "as.factor", replacement = "")
#   coef_mod_means$group <- rownames(coef_mod_means)
#   rownames(coef_mod_means) <- c()
#   coef_mod_means <- subset(coef_mod_means, substr(start = 1, stop = nchar(mods[i]), x = coef_mod_means$group)== mods[i])
#   coef_mod_means$group <- substr(x = coef_mod_means$group, start = nchar(mods[i])+1, stop = nchar(coef_mod_means$group))
#   means <- dplyr::bind_rows(means, coef_mod_means)
# }
# means
#################################################################################
# Heterogeneity
#################################################################################
# 95% prediction intervals
print(PI_upper <- MVnull$b[1] + (1.96*sqrt(MVnull$sigma2[1] + MVnull$sigma2[2])))
print(PI_lower <- MVnull$b[1] - (1.96*sqrt(MVnull$sigma2[1] + MVnull$sigma2[2])))

#################################################################################
#Create Descriptives Table
#################################################################################
# identify variables for descriptive tables (study-level and outcome-level)
vars_study <- c("Above16",
                "SocialORtask",
                "Duration.weeks",
                "CBT",
                "Self.guided",
                "Modality",
                "FiftyPercentFemale",
                "Clinical",
                "Published.Year.s",
                "Platform")
vars_outcome <- c("Outcomes", "Control.Waitlist")

# To make this work, you will need a df that is at the study-level for study-level 
# variables (such as research design) you may have already created this (see above, with study-level ESs), but if you didn't, here is an easy way:
# 1) make df with *only* the study-level variables of interest and studyIDs in it, "Intensity"
study_level_full <- full[c("StudyID_des", "Above16",
                           "SocialORtask",
                           "Duration.weeks",
                           "CBT",
                           "Self.guided",
                           "Modality",
                           "FiftyPercentFemale",
                           "Clinical",
                           "Published.Year.s",
                           "Platform")]
# 2) remove duplicated rows
study_level_full <- unique(study_level_full)
# 3) make sure it is the correct number of rows (should be same number of studies you have)
length(study_level_full$StudyID_des)==length(unique(study_level_full$StudyID_des))
# don't skip step 3 - depending on your data structure, some moderators can be
# study-level in one review, buoutcome-level in another

# create the table "chunks"
table_study_df <- as.data.frame(print(CreateTableOne(vars = vars_study, data = study_level_full, 
                                                     includeNA = TRUE, 
                                                     factorVars = c("Above16",
                                                                    "SocialORtask",
                                                                    "Duration.weeks",
                                                                    "CBT",
                                                                    "Self.guided",
                                                                    "Modality",
                                                                    "FiftyPercentFemale",
                                                                    "Clinical",
                                                                    "Published.Year.s",
                                                                    "Platform")), 
                                      showAllLevels = TRUE))
table_outcome_df <- as.data.frame(print(CreateTableOne(vars = vars_outcome, data = full, includeNA = TRUE,
                                                       factorVars = c("Outcomes", "Control.Waitlist")), 
                                        showAllLevels = TRUE))
rm(vars_study, vars_outcome)

################################
# Descriptive Table Formatting
################################
table_study_df$Category <- row.names(table_study_df)
rownames(table_study_df) <- c()
table_study_df <- table_study_df[c("Category", "level", "Overall")]
table_study_df$Category[which(substr(table_study_df$Category, 1, 1)=="X")] <- NA
table_study_df$Category <- gsub(pattern = "\\..mean..SD..", replacement = "", x = table_study_df$Category)
table_study_df$Overall <- gsub(pattern = "\\( ", replacement = "\\(", x = table_study_df$Overall)
table_study_df$Overall <- gsub(pattern = "\\) ", replacement = "\\)", x = table_study_df$Overall)
table_study_df$Category <- gsub(pattern = "\\.", replacement = "", x = table_study_df$Category)
table_study_df$Category[which(table_study_df$Category=="n")] <- "Total Studies"
table_study_df$level[which(table_study_df$level=="1")] <- "Yes"
table_study_df$level[which(table_study_df$level=="0")] <- "No                                                                              "
# fill in blank columns (to improve merged cells later)
for(i in 1:length(table_study_df$Category)) {
  if(is.na(table_study_df$Category[i])) {
    table_study_df$Category[i] <- table_study_df$Category[i-1]
  }
}

table_outcome_df$Category <- row.names(table_outcome_df)
rownames(table_outcome_df) <- c()
table_outcome_df <- table_outcome_df[c("Category", "level", "Overall")]
table_outcome_df$Category[which(substr(table_outcome_df$Category, 1, 1)=="X")] <- NA
table_outcome_df$Overall <- gsub(pattern = "\\( ", replacement = "\\(", x = table_outcome_df$Overall)
table_outcome_df$Overall <- gsub(pattern = "\\) ", replacement = "\\)", x = table_outcome_df$Overall)
table_outcome_df$Category <- gsub(pattern = "\\.", replacement = "", x = table_outcome_df$Category)
table_outcome_df$Category[which(table_outcome_df$Category=="n")] <- "Total Effect Sizes"
# fill in blank columns (to improve merged cells later)
for(i in 1:length(table_outcome_df$Category)) {
  if(is.na(table_outcome_df$Category[i])) {
    table_outcome_df$Category[i] <- table_outcome_df$Category[i-1]
  }
}

########################
#Output officer
########################
myreport<-read_docx()
# Descriptive Table
myreport <- body_add_par(x = myreport, value = "Table 4: Descriptive Statistics", style = "Normal")
descriptives_study <- flextable(head(table_study_df, n=nrow(table_study_df)))
descriptives_study <- add_header_lines(descriptives_study, values = c("Study Level"), top = FALSE)
descriptives_study <- theme_vanilla(descriptives_study)
descriptives_study <- merge_v(descriptives_study, j = c("Category"))
myreport <- body_add_flextable(x = myreport, descriptives_study)

descriptives_outcome <- flextable(head(table_outcome_df, n=nrow(table_outcome_df)))
descriptives_outcome <- delete_part(descriptives_outcome, part = "header")
descriptives_outcome <- add_header_lines(descriptives_outcome, values = c("Outcome Level"))
descriptives_outcome <- theme_vanilla(descriptives_outcome)
descriptives_outcome <- merge_v(descriptives_outcome, j = c("Category"))
myreport <- body_add_flextable(x = myreport, descriptives_outcome)
myreport <- body_add_par(x = myreport, value = "", style = "Normal")

########################
# MetaRegression Table
########################
MVnull.coef
str(MVnull.coef)
MVnull.coef$coef <- row.names(as.data.frame(MVnull.coef))
row.names(MVnull.coef) <- c()
MVnull.coef <- MVnull.coef[c("Coef", "beta", "SE", "tstat", "df_Satt", "p_Satt")]
MVnull.coef
str(MVnull.coef)

MVfull.coef$coef <- row.names(as.data.frame(MVfull.coef))
row.names(MVfull.coef) <- c()
MVfull.coef <- MVfull.coef[c("Coef", "beta", "SE", "tstat", "df_Satt", "p_Satt")]
# Marginal Means Table
# marginalmeans <- flextable(head(means, n=nrow(means)))
# colkeys <- c("moderator", "group", "SE", "tstat", "df")
# marginalmeans <- colformat_double(marginalmeans,  j = colkeys, digits = 2)
# marginalmeans <- colformat_double(marginalmeans,  j = c("p_Satt"), digits = 3)
# rm(colkeys)
# marginalmeans <- theme_vanilla(marginalmeans)
# marginalmeans <- merge_v(marginalmeans, j = c("moderator"))
# myreport <- body_add_par(x = myreport, value = "Table: Marginal Means", style = "Normal")
# myreport <- body_add_flextable(x = myreport, marginalmeans)

# Write to word doc
file = paste("TableResults.docx", sep = "")
print(myreport, file)


# MetaRegression Table
library(officer)
library(flextable)
library(clubSandwich)
library(metafor)

# Start Word document
myreport <- read_docx()

########################################
# 1) Add Null Model
########################################

model_null <- flextable(as.data.frame(MVnull.coef))

# format numbers only if these columns exist
num_cols_2 <- intersect(c("beta", "SE", "tstat", "df_Satt"), names(MVnull.coef))
num_cols_3 <- intersect(c("p_Satt"), names(MVnull.coef))

if (length(num_cols_2) > 0) {
  model_null <- colformat_double(model_null, j = num_cols_2, digits = 2)
}
if (length(num_cols_3) > 0) {
  model_null <- colformat_double(model_null, j = num_cols_3, digits = 3)
}

model_null <- add_header_lines(model_null, values = "Null Model")
model_null <- theme_vanilla(model_null)
model_null <- autofit(model_null)

myreport <- body_add_par(myreport, value = "Table 5. Meta-Regression Results", style = "heading 1")
myreport <- body_add_flextable(myreport, model_null)
myreport <- body_add_par(myreport, value = "", style = "Normal")

########################################
# 2) Add Each Moderator Model
########################################

for (mod in names(results)) {
  
  # Skip failed models
  if (!is.null(results[[mod]]$error)) {
    myreport <- body_add_par(
      myreport,
      value = paste0("Moderator: ", mod, " (model failed: ", results[[mod]]$error, ")"),
      style = "Normal"
    )
    myreport <- body_add_par(myreport, value = "", style = "Normal")
    next
  }
  
  # coefficient table
  coef_tab <- as.data.frame(results[[mod]]$coef_test_CR2)
  
  # add row names as a column if needed
  coef_tab$Term <- rownames(coef_tab)
  coef_tab <- coef_tab[, c("Term", setdiff(names(coef_tab), "Term"))]
  
  model_full <- flextable(coef_tab)
  
  num_cols_2 <- intersect(c("beta", "SE", "tstat", "df_Satt"), names(coef_tab))
  num_cols_3 <- intersect(c("p_Satt"), names(coef_tab))
  
  if (length(num_cols_2) > 0) {
    model_full <- colformat_double(model_full, j = num_cols_2, digits = 2)
  }
  if (length(num_cols_3) > 0) {
    model_full <- colformat_double(model_full, j = num_cols_3, digits = 3)
  }
  
  model_full <- add_header_lines(
    model_full,
    values = paste0("Meta-Regression: ", mod)
  )
  model_full <- theme_vanilla(model_full)
  model_full <- autofit(model_full)
  
  myreport <- body_add_flextable(myreport, model_full)
  myreport <- body_add_par(myreport, value = "", style = "Normal")
}

########################################
# 3) Save Word document
########################################

print(myreport, target = "MetaRegression_Results.docx")


#publication bias , selection modeling
full_y <- full$Effect.Size
full_v <- full$var
weightfunct(full_y, full_v)
weightfunct(full_y, full_v, steps = c(.025, .50, 1))

#Total sample size
sum(unique(full[, c("StudyID_des", "Sample.size")])$Sample.size, na.rm = TRUE)

##########
#heatmap for SocialORtask
#########
# Task only
full_task <- subset(full, full$SocialORtask == "Task")
V_list_task <- impute_covariance_matrix(
  vi = full_task$var,
  cluster = full_task$StudyID,
  r = 0.8
)

MVnull_task <- rma.mv(
  yi = Effect.Size,
  V = V_list_task,
  random = ~1 | StudyID/ESId,
  test = "t",
  data = full_task,
  method = "REML"
)

MVnull_task

# Social only
full_social <- subset(full, full$SocialORtask == "Social")

V_list_social <- impute_covariance_matrix(
  vi = full_social$var,
  cluster = full_social$StudyID,
  r = 0.8
)

MVnull_social <- rma.mv(
  yi = Effect.Size,
  V = V_list_social,
  random = ~1 | StudyID/ESId,
  test = "t",
  data = full_social,
  method = "REML"
)

MVnull_social

# robust test
MVnull.coef_social <- coef_test(
  MVnull_social,
  cluster = full_social$StudyID,
  vcov = "CR2"
)

MVnull.coef_social

# robust test
MVnull.coef_task <- coef_test(
  MVnull_task,
  cluster = full_task$StudyID,
  vcov = "CR2"
)

MVnull.coef_task

task_estimate <- as.numeric(coef(MVnull_task)[1])
social_estimate <- as.numeric(coef(MVnull_social)[1])
library(dplyr)
library(ggplot2)
library(forcats)

# Ensure variables are factors
full <- full %>%
  mutate(
    SocialORtask = as.factor(SocialORtask),
    Study = as.factor(Study)
  )

# Summarise to one cell per Study × SocialORtask
by_study_sf <- full %>%
  group_by(Study, SocialORtask) %>%
  summarise(
    Published.Year = first(as.integer(Published.Year.s)),
    Effect.Size = mean(Effect.Size, na.rm = TRUE),
    var = mean(var, na.rm = TRUE),
    n_rows = n(),
    .groups = "drop"
  )

# Build study order: OLDER -> NEWER
study_levels <- by_study_sf %>%
  distinct(Study, Published.Year) %>%
  arrange(Published.Year, Study) %>%
  pull(Study) %>%
  as.character()

# Reverse order (NEWER -> OLDER)
study_levels <- rev(study_levels)

# Apply study order and x-axis order
by_study_sf <- by_study_sf %>%
  mutate(
    Study = factor(as.character(Study), levels = study_levels),
    SocialORtask = fct_relevel(SocialORtask, "Social", "Task")
  )

# Extract subgroup estimates
task_estimate <- as.numeric(coef(MVnull_task)[1])
social_estimate <- as.numeric(coef(MVnull_social)[1])

# Keep columns needed for plotting
plot_data <- by_study_sf %>%
  select(Study, SocialORtask, Effect.Size, Published.Year) %>%
  mutate(
    Study = as.character(Study),
    SocialORtask = as.character(SocialORtask)
  )

# Get exact labels already used in heatmap
task_label <- unique(plot_data$SocialORtask[grepl("task", plot_data$SocialORtask, ignore.case = TRUE)])[1]
social_label <- unique(plot_data$SocialORtask[grepl("social", plot_data$SocialORtask, ignore.case = TRUE)])[1]

# Create subgroup summary rows
heatmap_extra <- data.frame(
  Study = c("Subgroup Summary", "Subgroup Summary"),
  SocialORtask = c(task_label, social_label),
  Effect.Size = c(task_estimate, social_estimate),
  Published.Year = NA
)

# Combine data
by_study_sf_heatmap <- bind_rows(plot_data, heatmap_extra)

# Keep original x-axis labels
by_study_sf_heatmap$SocialORtask <- factor(
  by_study_sf_heatmap$SocialORtask,
  levels = unique(plot_data$SocialORtask)
)

# Put subgroup summary at the bottom
by_study_sf_heatmap$Study <- factor(
  by_study_sf_heatmap$Study,
  levels = c("Subgroup Summary", study_levels)
)

# Plot heatmap
ggplot(by_study_sf_heatmap, aes(x = SocialORtask, y = Study, fill = Effect.Size)) +
  geom_tile(color = "white", linewidth = 0.3) +
  geom_hline(yintercept = 1.5, linewidth = 0.5) +
  scale_fill_gradient2(
    low = "#C53030",
    mid = "#F2F2F2",
    high = "#2B6CB0",
    midpoint = 0,
    name = "Effect Size"
  ) +
  labs(
    x = "Social or Task Oriented",
    y = "Study",
    title = "Heatmap of Effect Sizes by Intervention Design"
  ) +
  geom_text(aes(label = sprintf("%.2f", Effect.Size)), size = 5.5) +
  theme_minimal(base_size = 16) +
  theme(
    panel.grid = element_blank(),
    axis.text.x = element_text(size = 16, angle = 45, hjust = 1),
    axis.title.x = element_text(size = 16, face = "bold"),
    axis.text.y = element_text(size = 16),
    axis.title.y = element_text(size = 16, face = "bold")
  )
########################
#heatmap by outcomes
#######################
library(dplyr)
library(ggplot2)
library(forcats)

# Prepare variables
full <- full %>%
  mutate(
    Study = as.factor(Study),
    Negative.Outcomes = as.integer(Negative.Outcomes)
  )

# Create a 2-level outcome valence variable
full <- full %>%
  mutate(
    Outcome.Valence = ifelse(Negative.Outcomes == 1, "Negative Outcomes", "Positive Outcomes")
  )

# Aggregate by Study × Outcome.Valence
by_study_outcome <- full %>%
  group_by(Study, Outcome.Valence) %>%
  summarise(
    Published.Year = first(as.integer(Published.Year.f)),
    Effect.Size = mean(Effect.Size, na.rm = TRUE),
    var = mean(var, na.rm = TRUE),
    n_rows = n(),
    .groups = "drop"
  )

# Build study order: older -> newer, then reverse it
study_levels <- by_study_outcome %>%
  distinct(Study, Published.Year) %>%
  arrange(Published.Year, Study) %>%
  pull(Study) %>%
  as.character()

study_levels <- rev(study_levels)

# Apply study order and x-axis order
by_study_outcome <- by_study_outcome %>%
  mutate(
    Study = factor(as.character(Study), levels = study_levels),
    Outcome.Valence = factor(
      Outcome.Valence,
      levels = c("Positive Outcomes", "Negative Outcomes")
    )
  )

# Compute average effect sizes for the bottom row
avg_positive <- full %>%
  filter(Negative.Outcomes == 0) %>%
  summarise(avg = mean(Effect.Size, na.rm = TRUE)) %>%
  pull(avg)

avg_negative <- full %>%
  filter(Negative.Outcomes == 1) %>%
  summarise(avg = mean(Effect.Size, na.rm = TRUE)) %>%
  pull(avg)

heatmap_extra <- data.frame(
  Study = c("Average Effect Size", "Average Effect Size"),
  Outcome.Valence = c("Positive Outcomes", "Negative Outcomes"),
  Effect.Size = c(avg_positive, avg_negative),
  Published.Year = NA,
  var = NA,
  n_rows = NA
)

# Combine original data + average row
by_study_outcome_heatmap <- bind_rows(by_study_outcome, heatmap_extra)

# Keep x-axis order fixed
by_study_outcome_heatmap$Outcome.Valence <- factor(
  by_study_outcome_heatmap$Outcome.Valence,
  levels = c("Positive Outcomes", "Negative Outcomes")
)

# Put average row at bottom
by_study_outcome_heatmap$Study <- factor(
  by_study_outcome_heatmap$Study,
  levels = c("Average Effect Size", study_levels)
)

# Plot heatmap
ggplot(by_study_outcome_heatmap, aes(x = Outcome.Valence, y = Study, fill = Effect.Size)) +
  geom_tile(color = "white", linewidth = 0.3) +
  geom_hline(yintercept = 1.5, linewidth = 0.5) +
  scale_fill_gradient2(
    low = "#C53030",
    mid = "#F2F2F2",
    high = "#2B6CB0",
    midpoint = 0,
    name = "Effect Size"
  ) +
  geom_text(aes(label = sprintf("%.2f", Effect.Size)), size = 5.5) +
  labs(
    x = "Outcome Types: Positive or Negative Mental Health Dimensions",
    y = "Study",
    title = "Heatmap of Effect Sizes by Outcome Type and Study"
  ) +
  theme_minimal(base_size = 14) +
  theme(
    panel.grid = element_blank(),
    axis.text.x = element_text(size = 14, angle = 45, hjust = 1),
    axis.title.x = element_text(size = 16, face = "bold"),
    axis.text.y = element_text(size = 14),
    axis.title.y = element_text(size = 16, face = "bold")
  )
###########################
#forest plot
###########################
#robumeta
study_averages <- full %>%
  group_by(StudyID) %>%
  summarise(avg_effect_size = mean(Effect.Size, na.rm = TRUE),
            across(everything(), ~ first(.)))

MVnull <- robu(formula = Effect.Size ~ 1, studynum = StudyID, data = study_averages, var.eff.size = var)
install.packages("meta")
library(meta)
m.gen <- metagen(TE = Effect.Size,
                 seTE = se,
                 studlab = Study,
                 data = study_averages,
                 sm = "SMD",
                 fixed = FALSE,
                 random = TRUE,
                 method.tau = "REML",
                 method.random.ci = "HK")
summary(m.gen)
png(file = "forestplot.png", width = 2800, height = 3000, res = 300)

meta::forest(m.gen,
             sortvar = TE,
             prediction = TRUE,
             print.tau2 = FALSE,
             leftlabs = c("Author", "g", "SE"))
dev.off()

###########################
#forest plot positive
###########################
#robumeta
study_averages <- positive %>%
  group_by(StudyID) %>%
  summarise(avg_effect_size = mean(Effect.Size, na.rm = TRUE),
            across(everything(), ~ first(.)))

MVnull <- robu(formula = Effect.Size ~ 1, studynum = StudyID, data = study_averages, var.eff.size = var)
install.packages("meta")
library(meta)
m.gen <- metagen(TE = Effect.Size,
                 seTE = se,
                 studlab = Study,
                 data = study_averages,
                 sm = "SMD",
                 fixed = FALSE,
                 random = TRUE,
                 method.tau = "REML",
                 method.random.ci = "HK")
summary(m.gen)
png(file = "forestplot.positive.png", width = 2800, height = 3000, res = 300)

meta::forest(m.gen,
             sortvar = TE,
             prediction = TRUE,
             print.tau2 = FALSE,
             leftlabs = c("Author", "g", "SE"))
dev.off()

###########################
#forest plot negative
###########################
#robumeta
study_averages <- negative %>%
  group_by(StudyID) %>%
  summarise(avg_effect_size = mean(Effect.Size, na.rm = TRUE),
            across(everything(), ~ first(.)))

MVnull <- robu(formula = Effect.Size ~ 1, studynum = StudyID, data = study_averages, var.eff.size = var)
install.packages("meta")
library(meta)
m.gen <- metagen(TE = Effect.Size,
                 seTE = se,
                 studlab = Study,
                 data = study_averages,
                 sm = "SMD",
                 fixed = FALSE,
                 random = TRUE,
                 method.tau = "REML",
                 method.random.ci = "HK")
summary(m.gen)
png(file = "forestplot.negative.png", width = 2800, height = 3000, res = 300)

meta::forest(m.gen,
             sortvar = TE,
             prediction = TRUE,
             print.tau2 = FALSE,
             leftlabs = c("Author", "g", "SE"))
dev.off()

########################################
# Sensitivity analysis: remove one study
########################################

sens <- full %>%
  dplyr::filter(Study != "Gocen & Ozturk, 2025")

########################################
# Positive outcomes only
########################################

positive_sens <- subset(sens, Negative.Outcomes == 0)

V_list_positive_sens <- impute_covariance_matrix(
  vi = positive_sens$var,
  cluster = positive_sens$StudyID,
  r = 0.8
)

MVnull_positive_sens <- rma.mv(
  yi = Effect.Size,
  V = V_list_positive_sens,
  random = ~1 | StudyID/ESId,
  test = "t",
  data = positive_sens,
  method = "REML"
)

MVnull_positive_sens

MVnull.coef_positive_sens <- coef_test(
  MVnull_positive_sens,
  cluster = positive_sens$StudyID,
  vcov = "CR2"
)

MVnull.coef_positive_sens

########################################
# Negative outcomes only
########################################

negative_sens <- subset(sens, Negative.Outcomes == 1)

V_list_negative_sens <- impute_covariance_matrix(
  vi = negative_sens$var,
  cluster = negative_sens$StudyID,
  r = 0.8
)

MVnull_negative_sens <- rma.mv(
  yi = Effect.Size,
  V = V_list_negative_sens,
  random = ~1 | StudyID/ESId,
  test = "t",
  data = negative_sens,
  method = "REML"
)

MVnull_negative_sens

MVnull.coef_negative_sens <- coef_test(
  MVnull_negative_sens,
  cluster = negative_sens$StudyID,
  vcov = "CR2"
)

MVnull.coef_negative_sens

