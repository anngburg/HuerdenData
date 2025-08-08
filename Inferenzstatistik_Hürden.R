library(tidyverse)
library(psych)
library(car)

EmpraData <- read_csv("Empra25Data.csv")

EmpraData <- EmpraData %>% mutate(across(DepSter_Mis_01:DepSter_Mis_08, ~ 6 - .) %>% mutate(DepSter_MW = rowMeans(select(., DepSter_Lit_01:DepSter_Mis_08), na.rm = TRUE)))

#Fragestellungen 5a-5e
korr_5a <- cor.test(EmpraData$DepSter_MW, EmpraData$Hürden_Anzahl, alternative = "greater", method = 'pearson', use = "complete.obs")
print(korr_5a) 

korr_5b <- cor.test(EmpraData$HLS_Sum, EmpraData$Hürden_Anzahl, alternative = "greater", method = 'pearson', use = "complete.obs")
print(korr_5b) 

korr_5c <- cor.test(EmpraData$CMNI_MW, EmpraData$Hürden_Anzahl, alternative = "greater", method = 'pearson', use = "complete.obs")
print(korr_5c) 

korr_5d <- cor.test(EmpraData$MHSAS_MW, EmpraData$Hürden_Anzahl, alternative = "greater", method = 'pearson', use = "complete.obs")
print(korr_5d) 

korr_5e <- cor.test(EmpraData$SCS_MW, EmpraData$Hürden_Anzahl, alternative = "greater", method = 'pearson', use = "complete.obs")
print(korr_5e) 

#Fragestellung 6
table(EmpraData$Behandlungserfahrung_dich)
EmpraData_mBeh <- EmpraData %>% filter(Behandlungserfahrung_dich == 2) 
EmpraData_oBeh <- EmpraData %>% filter(Behandlungserfahrung_dich == 1) 
describe(EmpraData_mBeh$Hürden_Anzahl)
describe(EmpraData_oBeh$Hürden_Anzahl)

levTest_6 <- leveneTest(EmpraData$Hürden_Anzahl,EmpraData$Behandlungserfahrung_dich)
print(levTest_6) #n.s.
tTest_6 <- t.test(Hürden_Anzahl ~ Behandlungserfahrung_dich, alternative = "greater", var.equal = TRUE, data = EmpraData) #n.s.
print(tTest_6) 

#Fragestellung 7
table(EmpraData$Beziehung_dich)
EmpraData_mBez <- EmpraData %>% filter(Beziehung_dich == 2) 
EmpraData_oBez <- EmpraData %>% filter(Beziehung_dich == 1) 
describe(EmpraData_mBez$Hürden_Anzahl)
describe(EmpraData_oBez$Hürden_Anzahl)

levTest_7 <- leveneTest(EmpraData$Hürden_Anzahl,EmpraData$Beziehung_dich)
print(levTest_7) #n.s.
tTest_7 <- t.test(Hürden_Anzahl ~ Beziehung_dich, alternative = "greater", var.equal = TRUE, data = EmpraData) #n.s.
print(tTest_7) 