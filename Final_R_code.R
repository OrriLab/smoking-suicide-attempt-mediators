######################################################

#         PACKAGES and DATASET

######################################################
version[['version.string']]
# install.packages("tidyverse")
# install.packages("dlookr")
# install.packages("janitor")
# install.packages("flextable")
# install.packages("gtsummary")
# install.packages("tableone")
# install.packages("skimr")
# install.packages("mediation")
# install.packages("missForest")
# update.packages("lavaan")


library(haven)
library(tidyverse)
library(janitor)
library(flextable)
library(gtsummary)
library(tableone)
library(skimr)
library(lavaan)
library(missForest)
library(dlookr)
library(dplyr)
library(magrittr)


mean.n   <- function(df, n) { 
  means <- apply(as.matrix(df), 1, mean, na.rm = TRUE)
  nvalid <- apply(as.matrix(df), 1, function(df) sum(!is.na(df)))
  ifelse(nvalid >= n, means, NA)
}




#set a working directory 
setwd("...")

#read dataset
MCS <-read_sav("mcs_merged_final.sav")



######################################################

#         DATA MANAGEMENT

######################################################



###############SMOKING############################

#Number of cigs smoked per day before preg
#yes or no to smoking
MCS$CBP <- MCS$APCIPR00_main
head(MCS$CBP)
summary(MCS$CBP)
MCS$CBP <- ifelse(MCS$APCIPR00_main <1, "no", "yes")
MCS[21:40, c("CBP", "APCIPR00_main")]
table(MCS$CBP, useNA="ifany") 
table(MCS$APCIPR00_main)

#Changed number smoked during pregnancy
#yes or no
MCS$change <- MCS$APSMCH00_main
head(MCS$change)
MCS$change <- factor (MCS$change)
levels(MCS$change) <- c("yes", "no", NA)
MCS[21:40, c("change", "APSMCH00_main")]
table(MCS$change, useNA="ifany")

#Number of cigs smoked per day during pregnancy after change
#yes or no to smoking 
MCS$CDP <- MCS$APCICH00_main
head(MCS$CDP)
summary(MCS$CDP)
MCS$CDP <- ifelse(MCS$APCICH00_main <1, "no", "yes")
MCS[40:59, c("CDP", "APCICH00_main")]
table(MCS$CDP, useNA="ifany")  
table(MCS$APCICH00_main)


#Creation of variable so that no one is in NA
MCS$smokingA <- MCS$CDP
MCS$smokingA <- ifelse(
  is.na(MCS$CBP) & is.na(MCS$CDP), "no", 
  ifelse(is.na(MCS$CDP) & MCS$CBP =="no" & MCS$change == "no", "no", MCS$smokingA))
table(MCS$smokingA, useNA="ifany")  

table(MCS$APCIPR00_main, MCS$smokingA)
MCS[1:20, c("CDP", "smokingA")]
table(MCS$CDP, MCS$smokingA)
table(MCS$smokingA) 


################## COVARIATES #####################

####SES covariates

#Planned pregnancy 
#if planned: yes. if surprise/not planned: no
MCS$PP <- MCS$APPRPL00_main
head(MCS$PP)
#1: Planned, 2: Surprise, -1: NA, -8: Don't know, -9: Refusal
MCS$PP <- factor(MCS$PP)
levels(MCS$PP)
levels(MCS$PP) <- c("yes", "no")
MCS[1:20, c("PP", "APPRPL00_main")]

#Cohort member ethnic group
#white or not white
MCS$EG <- MCS$ADC11E00
head(MCS$EG)
MCS$EG <- factor(MCS$EG)
levels(MCS$EG)
levels(MCS$EG) <- c("white", "not white", "not white", "not white", "not white", "not white", "not white", "not white", "not white", "not white", "not white")
MCS[1:20, c("EG", "ADC11E00")]

#Cohort member sex
#male or female
MCS$sex <- MCS$AHCSEX00
head(MCS$sex)
#1: male, 2:female
table(MCS$sex, useNA= "ifany")
MCS$sex <- factor(MCS$sex)
levels(MCS$sex) <- c("male", "female")
MCS[1:20, c("sex", "AHCSEX00")]

#Family income 
#low (0 to 10400£) or med (10400 to 31200£) or high (31200£ and more)
head(MCS$ADHINC00)
MCS$FI <- MCS$ADHINC00
head(MCS$FI)
MCS$FI <- factor(MCS$FI)
levels(MCS$FI)
levels(MCS$FI) <- c("low", "low", "med", "med", "high", "high", NA, NA)
MCS[1:20, c("FI", "ADHINC00")]

#Parents / carers in household

MCS$PCH <- MCS$ADHTYP00
table(MCS$PCH, useNA="ifany")
MCS$PCH <-ifelse(MCS$PCH <2, 0, 1)
table(MCS$PCH, useNA="ifany")
head(MCS$ADHTYP00)

####Child physical health covariates

#Low birth weight (LBW) - in kilos
#if less than 2.5kg, baby is considered LBW :yes. if more than 2.5kg, baby is not LBW: no. 
MCS$LBW <- ifelse(MCS$ADBWGT00 <2.5, "yes", "no")
table(MCS$LBW, useNA = "ifany")
class(MCS$LBW) 

#Gestation time in days
#less than 37w (259days): premature. more than 37w(260days): full-term
MCS$GT <- MCS$ADGEST00
head(MCS$GT)
table(MCS$GT, useNA="ifany")
summary(MCS$GT)
MCS$GT <- ifelse(MCS$ADGEST00 <259, "premature", "full-term")
MCS[1:20, c("GT", "ADGEST00")]

####Parental health covariates
#Frequency of alcohol consumption during pregnancy
table(MCS$APDROF00_main, useNA="ifany")
MCS$ACP <- MCS$APDROF00_main
head(MCS$ACP)
MCS$ACP <- factor(MCS$ACP)
levels(MCS$ACP)
levels(MCS$ACP) <- c("yes", "yes", "yes", "yes", "yes", "yes", "no")
MCS[21:40, c("ACP","APDROF00_main")]
table(MCS$ACP)

#Tired most of the time
#yes or no
MCS$tired <- MCS$APTIRE00_main
head(MCS$tired)
MCS$tired <- factor(MCS$tired)
levels (MCS$tired) <- c("1", "0")
MCS$tired <- as.numeric(as.character(MCS$tired))
MCS[1:20, c("tired", "APTIRE00_main")]
table(MCS$tired, useNA="ifany")

#Often miserable or depressed
#yes or no
MCS$miser <- MCS$APDEPR00_main
head(MCS$miser)
MCS$miser <- factor(MCS$miser)
levels (MCS$miser)
levels (MCS$miser) <- c("1", "0")
MCS$miser <- as.numeric(as.character(MCS$miser))
MCS[1:20, c("miser", "APDEPR00_main")]

#Often worried about things
#yes or no
MCS$worri <- MCS$APWORR00_main
head(MCS$worri)
MCS$worri <- factor(MCS$worri)
levels (MCS$worri) <- c("1", "0")
MCS$worri <- as.numeric(as.character(MCS$worri))
MCS[1:20, c("worri", "APWORR00_main")]

#Often gets in violent rage
#yes or no
MCS$viole <- MCS$APRAGE00_main
head(MCS$viole)
MCS$viole <- factor(MCS$viole)
levels (MCS$viole) <- c("1", "0")
MCS$viole <- as.numeric(as.character(MCS$viole))
MCS[1:20, c("viole", "APRAGE00_main")]

#Suddenly scared for no good reason
#yes or no
MCS$scare <- MCS$APSCAR00_main
head(MCS$scare)
MCS$scare <- factor(MCS$scare)
levels (MCS$scare) <- c("1", "0")
MCS$scare <- as.numeric(as.character(MCS$scare))
MCS[1:20, c("scare", "APSCAR00_main")]

#Easily upset or irritated
#yes or no
MCS$upset <- MCS$APUPSE00_main
head(MCS$upset)
MCS$upset <- factor(MCS$upset)
levels (MCS$upset) <- c("1", "0")
MCS$upset <- as.numeric(as.character(MCS$upset))
MCS[1:20, c("upset", "APUPSE00_main")]

#Constantly keyed up or jittery
#yes or no
MCS$keyed <- MCS$APKEYD00_main
head(MCS$keyed)
MCS$keyed <- factor(MCS$keyed)
levels (MCS$keyed) <- c("1", "0")
MCS$keyed <- as.numeric(as.character(MCS$keyed))
MCS[1:20, c("keyed", "APKEYD00_main")]

#Every little thing gets on nerves
#yes or no
MCS$nerve <- MCS$APNERV00_main
head(MCS$nerve)
MCS$nerve <- factor(MCS$nerve)
levels (MCS$nerve) <- c("1", "0")
MCS$nerve <- as.numeric(as.character(MCS$nerve))
MCS[1:20, c("nerve", "APNERV00_main")]

#Heart often races like mad
#yes or no
MCS$heart <- MCS$APHERA00_main
head(MCS$heart)
MCS$heart <- factor(MCS$heart)
levels (MCS$heart) <- c("1", "0")
MCS$heart <- as.numeric(as.character(MCS$heart))
MCS[1:20, c("heart", "APHERA00_main")]

#Create new variable that derives the rutter scale
MCS$rutter <-  rowSums(cbind(MCS$tired, MCS$miser, MCS$worri, MCS$viole, MCS$scare, MCS$upset,MCS$keyed, MCS$nerve, MCS$heart, na.rm = FALSE))
MCS$rutter <- factor(MCS$rutter)
levels(MCS$rutter)
MCS$rutter <- as.numeric(as.character(MCS$rutter))
table(MCS$rutter, useNA="ifany")

#Maternal age
head(MCS$AHPAGE00_main)
MCS$mage <- MCS$AHPAGE00_main
levels(MCS$mage)
head(MCS$mage)
table(MCS$mage)
MCS$mage <- as.numeric(as.character(MCS$mage))
MCS$mage[MCS$mage == -2] <- NA
MCS$mage[MCS$mage == 64] <- NA
table(MCS$mage)


#Items
# https://cls.ucl.ac.uk/wp-content/uploads/2018/10/mcs6_user_guide_28march2017.pdf
table(MCS$BPSDGB00)
bemot_items <- c('BPSDHS00','BPSDMW00','BPSDUD00','BPSDNC00','BPSDFE00')
cemot_items <- c('CPSDHS00','CPSDMW00','CPSDUD00','CPSDNC00','CPSDFE00')
demot_items <- c('DPSDHS00','DPSDMW00','DPSDUD00','DPSDNC00','DPSDFE00')
eemot_items <- c('EPSDHS00','EPSDMW00','EPSDUD00','EPSDNC00','EPSDFE00')
femot_items <- c('FPSDHS00','FPSDMW00','FPSDUD00','FPSDNC00','FPSDFE00')

bcond_items <- c('BPSDTT00','BPSDFB00','BPSDCS00','BPSDOR00','BPSDOA00')
ccond_items <- c('CPSDTT00','CPSDFB00','CPSDCS00','CPSDOR00','CPSDOA00')
dcond_items <- c('DPSDTT00','DPSDFB00','DPSDCS00','DPSDOR00','DPSDOA00')
econd_items <- c('EPSDTT00','EPSDFB00','EPSDCS00','EPSDOR00','EPSDOA00')
fcond_items <- c('FPSDTT00','FPSDFB00','FPSDCS00','FPSDOR00','FPSDOA00')

bhype_items <- c('BPSDRO00','BPSDFS00','BPSDDC00','BPSDTE00','BPSDST00')
chype_items <- c('CPSDRO00','CPSDFS00','CPSDDC00','CPSDTE00','CPSDST00')
dhype_items <- c('DPSDRO00','DPSDFS00','DPSDDC00','DPSDTE00','DPSDST00')
ehype_items <- c('EPSDRO00','EPSDFS00','EPSDDC00','EPSDTE00','EPSDST00')
fhype_items <- c('FPSDRO00','FPSDFS00','FPSDDC00','FPSDTE00','FPSDST00')

bpeer_items <- c('BPSDSP00','BPSDGF00','BPSDLC00','BPSDPB00','BPSDGB00')
cpeer_items <- c('CPSDSP00','CPSDGF00','CPSDLC00','CPSDPB00','CPSDGB00')
dpeer_items <- c('DPSDSP00','DPSDGF00','DPSDLC00','DPSDPB00','DPSDGB00')
epeer_items <- c('EPSDSP00','EPSDGF00','EPSDLC00','EPSDPB00','EPSDGB00')
fpeer_items <- c('FPSDSP00','FPSDGF00','FPSDLC00','FPSDPB00','FPSDGB00')

bpros_items <- c('BPSDPF00','BPSDSR00','BPSDHU00','BPSDKY00','BPSDVH00')
cpros_items <- c('CPSDPF00','CPSDSR00','CPSDHU00','CPSDKY00','CPSDVH00')
dpros_items <- c('DPSDPF00','DPSDSR00','DPSDHU00','DPSDKY00','DPSDVH00')
epros_items <- c('EPSDPF00','EPSDSR00','EPSDHU00','EPSDKY00','EPSDVH00')
fpros_items <- c('FPSDPF00','FPSDSR00','FPSDHU00','FPSDKY00','FPSDVH00')

all_items <- c(bemot_items,cemot_items,demot_items,eemot_items,femot_items,
               bcond_items,ccond_items,dcond_items,econd_items,fcond_items,
               bhype_items,chype_items,dhype_items,ehype_items,fhype_items,
               bpeer_items,cpeer_items,dpeer_items,epeer_items,fpeer_items,
               bpros_items,cpros_items,dpros_items,epros_items,fpros_items)


#Distribution
for (i in all_items) {
  print(table(MCS[[i]], useNA = "ifany"))
}


# Transform category 4 into NA for all specified columns
MCS[all_items] <- lapply(MCS[all_items], function(x) {
  x[x == 4] <- NA
  return(x)
})

for (i in all_items) {
  print(table(MCS[[i]], useNA = "ifany"))
}


               
#Alpha (normal)
library(psych)
alpha(MCS[,bemot_items],check.keys = TRUE) # alpha=.52
alpha(MCS[,cemot_items],check.keys = TRUE) # alpha=.59
alpha(MCS[,demot_items],check.keys = TRUE) # alpha=.65
alpha(MCS[,eemot_items],check.keys = TRUE) # alpha=.71
alpha(MCS[,femot_items],check.keys = TRUE) # alpha=.72

alpha(MCS[,bcond_items],check.keys = TRUE) # alpha=.68 * key    # item 4 (generally obedient) is reverse scored
alpha(MCS[,ccond_items],check.keys = TRUE) # alpha=.56 * key
alpha(MCS[,dcond_items],check.keys = TRUE) # alpha=.60 * key
alpha(MCS[,econd_items],check.keys = TRUE) # alpha=.62 * key
alpha(MCS[,fcond_items],check.keys = TRUE) # alpha=.64 * key

alpha(MCS[,bhype_items],check.keys = TRUE) # alpha=.71 * key    # items 5 (Can stop and think before acting) and 6 (Sees tasks through to the end, good attention span) are reverse scored
alpha(MCS[,chype_items],check.keys = TRUE) # alpha=.76 * key
alpha(MCS[,dhype_items],check.keys = TRUE) # alpha=.79 * key
alpha(MCS[,ehype_items],check.keys = TRUE) # alpha=.79 * key
alpha(MCS[,fhype_items],check.keys = TRUE) # alpha=.77 * key

alpha(MCS[,bpeer_items],check.keys = TRUE) # alpha=.46 * key    # items 2 (Has at least one good friend) and 3 (Generally liked by other children) are reverse scored
alpha(MCS[,cpeer_items],check.keys = TRUE) # alpha=.52 * key
alpha(MCS[,dpeer_items],check.keys = TRUE) # alpha=.58 * key
alpha(MCS[,epeer_items],check.keys = TRUE) # alpha=.64 * key
alpha(MCS[,fpeer_items],check.keys = TRUE) # alpha=.62 * key

alpha(MCS[,bpros_items],check.keys = TRUE) # alpha=.66
alpha(MCS[,cpros_items],check.keys = TRUE) # alpha=.67
alpha(MCS[,dpros_items],check.keys = TRUE) # alpha=.70
alpha(MCS[,epros_items],check.keys = TRUE) # alpha=.67
alpha(MCS[,fpros_items],check.keys = TRUE) # alpha=.74

#Alpha (polychoric)
library(psych)
alpha(polychoric(MCS[,bemot_items])$rho,check.keys = TRUE) # alpha=.76
alpha(polychoric(MCS[,cemot_items])$rho,check.keys = TRUE) # alpha=.77
alpha(polychoric(MCS[,demot_items])$rho,check.keys = TRUE) # alpha=.79
alpha(polychoric(MCS[,eemot_items])$rho,check.keys = TRUE) # alpha=.82
alpha(polychoric(MCS[,femot_items])$rho,check.keys = TRUE) # alpha=.82

alpha(polychoric(MCS[,bcond_items])$rho,check.keys = TRUE) # alpha=.79 * key
alpha(polychoric(MCS[,ccond_items])$rho,check.keys = TRUE) # alpha=.77 * key
alpha(polychoric(MCS[,dcond_items])$rho,check.keys = TRUE) # alpha=.82 * key
alpha(polychoric(MCS[,econd_items])$rho,check.keys = TRUE) # alpha=.84 * key
alpha(polychoric(MCS[,fcond_items])$rho,check.keys = TRUE) # alpha=.85 * key

alpha(polychoric(MCS[,bhype_items])$rho,check.keys = TRUE) # alpha=.78 * key
alpha(polychoric(MCS[,chype_items])$rho,check.keys = TRUE) # alpha=.84 * key
alpha(polychoric(MCS[,dhype_items])$rho,check.keys = TRUE) # alpha=.86 * key
alpha(polychoric(MCS[,ehype_items])$rho,check.keys = TRUE) # alpha=.86 * key
alpha(polychoric(MCS[,fhype_items])$rho,check.keys = TRUE) # alpha=.85 * key

alpha(polychoric(MCS[,bpeer_items])$rho,check.keys = TRUE) # alpha=.62 * key
alpha(polychoric(MCS[,cpeer_items])$rho,check.keys = TRUE) # alpha=.71 * key
alpha(polychoric(MCS[,dpeer_items])$rho,check.keys = TRUE) # alpha=.76 * key
alpha(polychoric(MCS[,epeer_items])$rho,check.keys = TRUE) # alpha=.80 * key
alpha(polychoric(MCS[,fpeer_items])$rho,check.keys = TRUE) # alpha=.78 * key

alpha(polychoric(MCS[,bpros_items])$rho,check.keys = TRUE) # alpha=.76
alpha(polychoric(MCS[,cpros_items])$rho,check.keys = TRUE) # alpha=.81
alpha(polychoric(MCS[,dpros_items])$rho,check.keys = TRUE) # alpha=.83
alpha(polychoric(MCS[,epros_items])$rho,check.keys = TRUE) # alpha=.82
alpha(polychoric(MCS[,fpros_items])$rho,check.keys = TRUE) # alpha=.86



# Fix reverse-coded items
MCS$BPSDOR00 <- 4-MCS$BPSDOR00
MCS$CPSDOR00 <- 4-MCS$CPSDOR00
MCS$DPSDOR00 <- 4-MCS$DPSDOR00
MCS$EPSDOR00 <- 4-MCS$EPSDOR00
MCS$FPSDOR00 <- 4-MCS$FPSDOR00

MCS$BPSDTE00 <- 4-MCS$BPSDTE00
MCS$CPSDTE00 <- 4-MCS$CPSDTE00
MCS$DPSDTE00 <- 4-MCS$DPSDTE00
MCS$EPSDTE00 <- 4-MCS$EPSDTE00
MCS$FPSDTE00 <- 4-MCS$FPSDTE00

MCS$BPSDST00 <- 4-MCS$BPSDST00
MCS$CPSDST00 <- 4-MCS$CPSDST00
MCS$DPSDST00 <- 4-MCS$DPSDST00
MCS$EPSDST00 <- 4-MCS$EPSDST00
MCS$FPSDST00 <- 4-MCS$FPSDST00

MCS$BPSDGF00 <- 4-MCS$BPSDGF00
MCS$CPSDGF00 <- 4-MCS$CPSDGF00
MCS$DPSDGF00 <- 4-MCS$DPSDGF00
MCS$EPSDGF00 <- 4-MCS$EPSDGF00
MCS$FPSDGF00 <- 4-MCS$FPSDGF00

MCS$BPSDLC00 <- 4-MCS$BPSDLC00
MCS$CPSDLC00 <- 4-MCS$CPSDLC00
MCS$DPSDLC00 <- 4-MCS$DPSDLC00
MCS$EPSDLC00 <- 4-MCS$EPSDLC00
MCS$FPSDLC00 <- 4-MCS$FPSDLC00

table(MCS$BPSDOR00)



#Emotional
MCS$bemot <-    apply(MCS[,bemot_items],1,mean) 
MCS$cemot <-    apply(MCS[,cemot_items],1,mean) 
MCS$demot <-    apply(MCS[,demot_items],1,mean) 
MCS$eemot <-    apply(MCS[,eemot_items],1,mean) 
MCS$femot <-    apply(MCS[,femot_items],1,mean) 
   
#Conduct   
MCS$bcond <-    apply(MCS[,bcond_items],1,mean)
MCS$ccond <-    apply(MCS[,ccond_items],1,mean)
MCS$dcond <-    apply(MCS[,dcond_items],1,mean)
MCS$econd <-    apply(MCS[,econd_items],1,mean)
MCS$fcond <-    apply(MCS[,fcond_items],1,mean)
   
#Hyperactive   
MCS$bhype <-    apply(MCS[,bhype_items],1,mean)
MCS$chype <-    apply(MCS[,chype_items],1,mean)
MCS$dhype <-    apply(MCS[,dhype_items],1,mean)
MCS$ehype <-    apply(MCS[,ehype_items],1,mean)
MCS$fhype <-    apply(MCS[,fhype_items],1,mean)
   
#Peer problems
MCS$bpeer <-    apply(MCS[,bpeer_items],1,mean)
MCS$cpeer <-    apply(MCS[,cpeer_items],1,mean)
MCS$dpeer <-    apply(MCS[,dpeer_items],1,mean)
MCS$epeer <-    apply(MCS[,epeer_items],1,mean)
MCS$fpeer <-    apply(MCS[,fpeer_items],1,mean)

#Prosocial
MCS$bpros <- -1*apply(MCS[,bpros_items],1,mean)
MCS$cpros <- -1*apply(MCS[,cpros_items],1,mean)
MCS$dpros <- -1*apply(MCS[,dpros_items],1,mean)
MCS$epros <- -1*apply(MCS[,epros_items],1,mean)
MCS$fpros <- -1*apply(MCS[,fpros_items],1,mean)



################## FINAL DATASET #####################

MCS$suic_attempt
MCS$self_harm
table(MCS$suic_attempt, useNA="ifany")
table(MCS$self_harm, useNA="ifany")

m1 <- glm(suic_attempt ~ smokingA , family=binomial, data=MCS)
summary(m1)


MCS$self_harm <- as.numeric(MCS$self_harm)
MCS$self_harm <- ifelse(MCS$self_harm > 0, "1", "0")	
table(MCS$self_harm, useNA="ifany")


#select variables
variables_to_keep <- c( "smokingA", "self_harm", "suic_attempt", "PP", "sex", "FI", "PCH", 
                       "ACP", "rutter", "mage", "EG", "bemot", "cemot", "demot","eemot", "femot", "bcond", "ccond",
                       "dcond", "econd", "fcond", "bhype", "chype", "dhype", "ehype", "fhype", "bpeer", "cpeer", "dpeer", 
                       "epeer", "fpeer", "bpros", "cpros", "dpros", "epros", "fpros")

dtfinal <- MCS[,variables_to_keep]

#remove cases with NA suicide attempt
dtfinal <- dtfinal[!is.na(dtfinal$suic_attempt) & !is.na(dtfinal$smokingA),]
dim(dtfinal)
table(dtfinal$self_harm)
table(dtfinal$suic_attempt, useNA="ifany")
table(dtfinal$smokingA, useNA="ifany")

#Change from character to factor/numeric
dtfinal$PP <- factor(dtfinal$PP)
dtfinal$FI <- factor(dtfinal$FI)
dtfinal$smokingA <- factor(dtfinal$smokingA)
dtfinal$mage <- as.numeric(dtfinal$mage)
dtfinal$ACP <- factor(dtfinal$ACP)
dtfinal$EG <- factor(dtfinal$EG)
dtfinal$sex <- factor(dtfinal$sex)
dtfinal$PCH <- factor(dtfinal$PCH)
dtfinal$rutter <- as.numeric(as.character(dtfinal$rutter))
dtfinal$self_harm <- factor(dtfinal$self_harm)
dtfinal$suic_attempt <- factor(dtfinal$suic_attempt)

dtfinal$bemot <- as.numeric(dtfinal$bemot)
dtfinal$cemot <- as.numeric(dtfinal$cemot)
dtfinal$demot <- as.numeric(dtfinal$demot)
dtfinal$eemot <- as.numeric(dtfinal$eemot)
dtfinal$femot <- as.numeric(dtfinal$femot)
dtfinal$bcond <- as.numeric(dtfinal$bcond)
dtfinal$ccond <- as.numeric(dtfinal$ccond)
dtfinal$dcond <- as.numeric(dtfinal$dcond)
dtfinal$econd <- as.numeric(dtfinal$econd)
dtfinal$fcond <- as.numeric(dtfinal$fcond)
dtfinal$bhype <- as.numeric(dtfinal$bhype)
dtfinal$chype <- as.numeric(dtfinal$chype)
dtfinal$dhype <- as.numeric(dtfinal$dhype)
dtfinal$ehype <- as.numeric(dtfinal$ehype)
dtfinal$fhype <- as.numeric(dtfinal$fhype)
dtfinal$bpeer <- as.numeric(dtfinal$bpeer)
dtfinal$cpeer <- as.numeric(dtfinal$cpeer)
dtfinal$dpeer <- as.numeric(dtfinal$dpeer)
dtfinal$epeer <- as.numeric(dtfinal$epeer)
dtfinal$fpeer <- as.numeric(dtfinal$fpeer)
dtfinal$bpros <- as.numeric(dtfinal$bpros)
dtfinal$cpros <- as.numeric(dtfinal$cpros)
dtfinal$dpros <- as.numeric(dtfinal$dpros)
dtfinal$epros <- as.numeric(dtfinal$epros)
dtfinal$fpros <- as.numeric(dtfinal$fpros)

# Have a look at missing data
library(dlookr)
plot_na_pareto(dtfinal, only_na = TRUE)

mean(is.na(dtfinal)) * 100


######################################################

#         DESCRIPTIVE STATISTICS

######################################################

# to do
dtfinal$bexte <- (dtfinal$bcond + dtfinal$bhype) /2
dtfinal$cexte <- (dtfinal$ccond + dtfinal$chype) /2
dtfinal$dexte <- (dtfinal$dcond + dtfinal$dhype) /2
dtfinal$eexte <- (dtfinal$econd + dtfinal$ehype) /2
dtfinal$fexte <- (dtfinal$fcond + dtfinal$fhype) /2

summary(dtfinal$fpeer)

table(dtfinal$smokingA)

table(dtfinal$suic_attempt)

table(dtfinal$sex)
table(dtfinal$EG)
table(dtfinal$FI, useNA="ifany")
table(MCS$sex)
table(MCS$EG)
table(MCS$FI)

# Models predicting suicide attempt (c path)
m1 <- glm(suic_attempt ~ smokingA , family=binomial, data=dtfinal)
summary(m1)
exp(cbind(OR = coef(m1), confint(m1)))

m2 <- glm(suic_attempt ~ smokingA + sex + EG + FI + 
            PCH + ACP + rutter + mage + PP, family=binomial, data=dtfinal)
summary(m2)
exp(cbind(OR = coef(m2), confint(m2)))


# Models predicting suicide attempt while adding the mediators (c' and b path)
summary(glm(suic_attempt ~ smokingA + emot + exte + peer, family=binomial, data=dtfinal))

m3 <-glm(suic_attempt ~ smokingA + emot + exte + peer + 
              sex + EG + FI + PCH + ACP + rutter + mage + PP,
            family=binomial, data=dtfinal)
summary(m3)
exp(cbind(OR = coef(m3), confint(m3)))


#Correlation heatmap
install.packages("corrplot")
library(corrplot)
vars <- c(
  "smokingA", "suic_attempt",
  "bemot", "cemot", "demot", "eemot", "femot",
  "bexte", "cexte", "dexte", "eexte", "fexte",
  "bpeer", "cpeer", "dpeer", "epeer", "fpeer"
)

dt_sub <- dtfinal[, vars]
sapply(dt_sub, class)
levels(dt_sub$smokingA)
levels(dt_sub$suic_attempt)
dt_sub$smokingA <- ifelse(dt_sub$smokingA == "yes", 1, 0)
dt_sub$suic_attempt <- as.numeric(as.character(dt_sub$suic_attempt))
table(dt_sub$smokingA, useNA = "ifany")
table(dt_sub$suic_attempt, useNA = "ifany")

cor_mat <- cor(dt_sub, use = "complete.obs")


var_labels <- c(
  smokingA     = "Maternal smoking",
  suic_attempt = "Suicide attempt",
  
  bemot = "Internalizing (Age 3)",
  cemot = "Internalizing (Age 5)",
  demot = "Internalizing (Age 7)",
  eemot = "Internalizing (Age 11)",
  femot = "Internalizing (Age 14)",
  
  bexte = "Externalizing (Age 3)",
  cexte = "Externalizing (Age 5)",
  dexte = "Externalizing (Age 7)",
  eexte = "Externalizing (Age 11)",
  fexte = "Externalizing (Age 14)",
  
  bpeer = "Peer Problems (Age 3)",
  cpeer = "Peer Problems (Age 5)",
  dpeer = "Peer Problems (Age 7)",
  epeer = "Peer Problems (Age 11)",
  fpeer = "Peer Problems (Age 14)"
)
cor_mat_labeled <- cor_mat
colnames(cor_mat_labeled) <- var_labels[colnames(cor_mat)]
rownames(cor_mat_labeled) <- var_labels[rownames(cor_mat)]
par(bg = "white")
corrplot(
  cor_mat_labeled,
  method = "color",
  type = "full",
  order = "original",
  tl.col = "black",
  tl.srt = 45,
  addrect = 4,
  rect.col = "black",
  rect.lwd = 2
)

######################################################

#         IMPUTATION

######################################################

#Impute the missing data
imputed_datafinal <- missForest(as.data.frame(dtfinal))
dt_impfinal <- imputed_datafinal$ximp
sum(is.na(dt_impfinal))
summary(dt_impfinal)

#Export final imputed dataset
#write.csv(dt_impfinal,"dt_impfinal.csv", row.names = F)



######################################################

#         START FINAL ANALYSES HERE

######################################################

dt_impfinal <- read.csv("dt_impfinal.csv")
summary(dt_impfinal)

install.packages("naniar")
library(naniar)
print(miss_var_summary(dt_impfinal),n=Inf)

#Change to factor
dt_impfinal$PP <- factor(dt_impfinal$PP)
dt_impfinal$smokingA <- factor(dt_impfinal$smokingA)
dt_impfinal$mage <- as.numeric(dt_impfinal$mage)
dt_impfinal$ACP <- factor(dt_impfinal$ACP)
dt_impfinal$EG <- factor(dt_impfinal$EG)
dt_impfinal$sex <- factor(dt_impfinal$sex)
dt_impfinal$PCH <- factor(dt_impfinal$PCH)
dt_impfinal$rutter <- as.numeric(as.character(dt_impfinal$rutter))
dt_impfinal$self_harm <- factor(dt_impfinal$self_harm)
dt_impfinal$suic_attempt <- factor(dt_impfinal$suic_attempt)


#combine scores at each age
dt_impfinal$emot <- as.numeric(scale(rowMeans(dt_impfinal[,c("bemot","cemot","demot","eemot","femot")])))
dt_impfinal$cond <- as.numeric(scale(rowMeans(dt_impfinal[,c('bcond','ccond','dcond','econd','fcond')])))
dt_impfinal$hype <- as.numeric(scale(rowMeans(dt_impfinal[,c('bhype','chype','dhype','ehype','fhype')])))
dt_impfinal$peer <- as.numeric(scale(rowMeans(dt_impfinal[,c('bpeer','cpeer','dpeer','epeer','fpeer')])))
dt_impfinal$pros <- as.numeric(scale(rowMeans(dt_impfinal[,c('bpros','cpros','dpros','epros','fpros')])))

#new variable externalizing behavior
dt_impfinal$bexte <- (dt_impfinal$bcond + dt_impfinal$bhype) /2
dt_impfinal$cexte <- (dt_impfinal$ccond + dt_impfinal$chype) /2
dt_impfinal$dexte <- (dt_impfinal$dcond + dt_impfinal$dhype) /2
dt_impfinal$eexte <- (dt_impfinal$econd + dt_impfinal$ehype) /2
dt_impfinal$fexte <- (dt_impfinal$fcond + dt_impfinal$fhype) /2

dt_impfinal$exte <- as.numeric(scale(rowMeans(dt_impfinal[,c("bexte","cexte","dexte","eexte","fexte")])))

dt_impfinal$FI <- factor(dt_impfinal$FI)
levels(dt_impfinal$FI) <- c(3,1,2)
dt_impfinal$FI <- as.numeric(as.character(dt_impfinal$FI))


# Correlations
lowerCor(dt_impfinal[,c("bemot","cemot","demot","eemot","femot")])
lowerCor(dt_impfinal[,c('bcond','ccond','dcond','econd','fcond')])
lowerCor(dt_impfinal[,c('bhype','chype','dhype','ehype','fhype')])
lowerCor(dt_impfinal[,c('bpeer','cpeer','dpeer','epeer','fpeer')])
lowerCor(dt_impfinal[,c('bpros','cpros','dpros','epros','fpros')])
lowerCor(dt_impfinal[,c('bexte','cexte','dexte','eexte','fexte')])

lowerCor(dt_impfinal[,c('bexte','bcond','bhype',
                        'cexte','ccond','chype',
                        'dexte','dcond','dhype',
                        'eexte','econd','ehype',
                        'fexte','fcond','fhype')])


###############################
# Models - non-imputed dataset
###############################

#combine scores at each age
dtfinal$emot <- as.numeric(scale(mean.n(dtfinal[,c("bemot","cemot","demot","eemot","femot")],1)))
dtfinal$cond <- as.numeric(scale(mean.n(dtfinal[,c('bcond','ccond','dcond','econd','fcond')],1)))
dtfinal$hype <- as.numeric(scale(mean.n(dtfinal[,c('bhype','chype','dhype','ehype','fhype')],1)))
dtfinal$peer <- as.numeric(scale(mean.n(dtfinal[,c('bpeer','cpeer','dpeer','epeer','fpeer')],1)))
dtfinal$pros <- as.numeric(scale(mean.n(dtfinal[,c('bpros','cpros','dpros','epros','fpros')],1)))

#new variable externalizing behavior
dtfinal$bexte <- (dtfinal$bcond + dtfinal$bhype) /2
dtfinal$cexte <- (dtfinal$ccond + dtfinal$chype) /2
dtfinal$dexte <- (dtfinal$dcond + dtfinal$dhype) /2
dtfinal$eexte <- (dtfinal$econd + dtfinal$ehype) /2
dtfinal$fexte <- (dtfinal$fcond + dtfinal$fhype) /2

dtfinal$exte <- as.numeric(scale(rowMeans(dtfinal[,c("bexte","cexte","dexte","eexte","fexte")])))



# Models predicting suicide attempt (c path)
m1 <- glm(suic_attempt ~ smokingA , family=binomial, data=dtfinal)
summary(m1)

m2 <- glm(suic_attempt ~ smokingA + sex + EG + FI + 
            PCH + ACP + rutter + mage + PP, family=binomial, data=dtfinal)
summary(m2)

# Models predicting suicide attempt while adding the mediators (c' and b path)
summary(glm(suic_attempt ~ smokingA + emot + exte + peer, family=binomial, data=dtfinal))
summary(glm(suic_attempt ~ smokingA + emot + exte + peer + 
              sex + EG + FI + PCH + ACP + rutter + mage + PP,
            family=binomial, data=dtfinal))


# Models predicting mediators (a path)
m4 <- glm(hype ~ smokingA  , family=gaussian, data=dtfinal)
summary(m4)
exp(cbind(OR = coef(m4), confint(m4)))

m5 <-glm(exte ~ smokingA , family=gaussian, data=dtfinal)
summary(m5)
exp(cbind(OR = coef(m5), confint(m5)))

m6 <-glm(peer ~ smokingA , family=gaussian, data=dtfinal)
summary(m6)
exp(cbind(OR = coef(m6), confint(m6)))

m7 <- glm(emot ~ smokingA  + 
            sex + EG + FI + PCH + ACP + rutter + mage + PP , family=gaussian, data=dtfinal)
summary(m7)
exp(cbind(OR = coef(m7), confint(m7)))

m8 <-glm(exte ~ smokingA  + 
           sex + EG + FI + PCH + ACP + rutter + mage + PP, family=gaussian, data=dtfinal)
summary(m8)
exp(cbind(OR = coef(m8), confint(m8)))

m9 <-glm(peer ~ smokingA + 
           sex + EG + FI + PCH + ACP + rutter + mage + PP , family=gaussian, data=dtfinal)
summary(m9)
exp(cbind(OR = coef(m9), confint(m9)))


#Mediators and suicide attempt
m0 <-glm(suic_attempt ~ emot + 
           sex + EG + FI + PCH + ACP + rutter + mage + PP,
         family=binomial, data=dtfinal)
summary(m0)
exp(cbind(OR = coef(m0), confint(m0)))


m0 <-glm(suic_attempt ~ exte + 
           sex + EG + FI + PCH + ACP + rutter + mage + PP,
         family=binomial, data=dtfinal)
summary(m0)
exp(cbind(OR = coef(m0), confint(m0)))

m0 <-glm(suic_attempt ~ peer + 
           sex + EG + FI + PCH + ACP + rutter + mage + PP,
         family=binomial, data=dtfinal)
summary(m0)
exp(cbind(OR = coef(m0), confint(m0)))




############################
# Models - imputed dataset
############################

# Models predicting suicide attempt (c path)
m1 <- glm(suic_attempt ~ smokingA , family=binomial, data=dt_impfinal)
summary(m1)
exp(cbind(OR = coef(m1), confint(m1)))

m2 <- glm(suic_attempt ~ smokingA + sex + EG + FI + 
            PCH + ACP + rutter + mage + PP, family=binomial, data=dt_impfinal)
summary(m2)
exp(cbind(OR = coef(m2), confint(m2)))
  
# Models predicting suicide attempt while adding the mediators (c' and b path)
summary(glm(suic_attempt ~ smokingA + emot + exte + peer, family=binomial, data=dt_impfinal))

m3 <-glm(suic_attempt ~ smokingA + emot + exte + peer + 
              sex + EG + FI + PCH + ACP + rutter + mage + PP,
            family=binomial, data=dt_impfinal)
summary(m3)
exp(cbind(OR = coef(m3), confint(m3)))


# Models predicting mediators (a path)
m4 <- glm(hype ~ smokingA  , family=gaussian, data=dt_impfinal)
summary(m4)
exp(cbind(OR = coef(m4), confint(m4)))
  
m5 <-glm(exte ~ smokingA , family=gaussian, data=dt_impfinal)
summary(m5)
exp(cbind(OR = coef(m5), confint(m5)))

m6 <-glm(peer ~ smokingA , family=gaussian, data=dt_impfinal)
summary(m6)
exp(cbind(OR = coef(m6), confint(m6)))


m7 <- glm(emot ~ smokingA  + 
            sex + EG + FI + PCH + ACP + rutter + mage + PP , family=gaussian, data=dt_impfinal)
summary(m7)
exp(cbind(OR = coef(m7), confint(m7)))

m8 <-glm(exte ~ smokingA  + 
           sex + EG + FI + PCH + ACP + rutter + mage + PP, family=gaussian, data=dt_impfinal)
summary(m8)
exp(cbind(OR = coef(m8), confint(m8)))

m9 <-glm(peer ~ smokingA + 
           sex + EG + FI + PCH + ACP + rutter + mage + PP , family=gaussian, data=dt_impfinal)
summary(m9)
exp(cbind(OR = coef(m9), confint(m9)))



#Mediators and suicide attempt
m0 <-glm(suic_attempt ~ emot + 
           sex + EG + FI + PCH + ACP + rutter + mage + PP,
         family=binomial, data=dt_impfinal)
summary(m0)
exp(cbind(OR = coef(m0), confint(m0)))

m0 <-glm(suic_attempt ~ exte + 
           sex + EG + FI + PCH + ACP + rutter + mage + PP,
         family=binomial, data=dt_impfinal)
summary(m0)
exp(cbind(OR = coef(m0), confint(m0)))

m0 <-glm(suic_attempt ~ peer + 
           sex + EG + FI + PCH + ACP + rutter + mage + PP,
         family=binomial, data=dt_impfinal)
summary(m0)
exp(cbind(OR = coef(m0), confint(m0)))

m0 <-glm(suic_attempt ~ sdq + 
           sex + EG + FI + PCH + ACP + rutter + mage + PP,
         family=binomial, data=dtfinal)
summary(m0)
exp(cbind(OR = coef(m0), confint(m0)))

m0 <-glm(sdq ~ smokingA + 
           sex + EG + FI + PCH + ACP + rutter + mage + PP,
         family=gaussian, data=dtfinal)
summary(m0)
exp(cbind(OR = coef(m0), confint(m0)))




############################
# Mplus
############################


library(MplusAutomation)
dt_impfinal_mplus <- dt_impfinal

levels(dt_impfinal_mplus$smokingA) <- c(0,1)
levels(dt_impfinal_mplus$PP)       <- c(1,0)
levels(dt_impfinal_mplus$sex)      <- c(1,0)  # male=1
levels(dt_impfinal_mplus$ACP)      <- c(1,0)
levels(dt_impfinal_mplus$EG)       <- c(1,0)  # white = 1

dt_impfinal_mplus$PCH           <- as.numeric(as.character(dt_impfinal_mplus$PCH         ))
dt_impfinal_mplus$self_harm     <- as.numeric(as.character(dt_impfinal_mplus$self_harm   ))
dt_impfinal_mplus$suic_attempt  <- as.numeric(as.character(dt_impfinal_mplus$suic_attempt))
dt_impfinal_mplus$smokingA      <- as.numeric(as.character(dt_impfinal_mplus$smokingA    ))
dt_impfinal_mplus$PP            <- as.numeric(as.character(dt_impfinal_mplus$PP          ))
dt_impfinal_mplus$sex           <- as.numeric(as.character(dt_impfinal_mplus$sex         ))
dt_impfinal_mplus$ACP           <- as.numeric(as.character(dt_impfinal_mplus$ACP         ))
dt_impfinal_mplus$EG            <- as.numeric(as.character(dt_impfinal_mplus$EG          ))


prepareMplusData(dt_impfinal_mplus,"dt_impfinal_mediation.dat",inpfile = FALSE)



