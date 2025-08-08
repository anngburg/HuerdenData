install.packages("psych")
install.packages("forcats")
library(forcats)
library(tidyverse)
library(psych)

empra_data <- read_csv("Empra25Data.csv")

EmpraData_nurHürden <- empra_data %>% select(Hürden_alleineSchaffen, 
                                               Hürden_keineZeit,
                                               Hürden_Antriebslos,
                                               Hürden_AngstKonsequenz,
                                               Hürden_keinVertrauen,
                                               Hürden_finanzielleBarrieren,
                                               Hürden_DruckPrivat,
                                               Hürden_DruckBeruf,
                                               Hürden_Substanzkonsum,
                                               Hürden_geringerSelbstwert,
                                               Hürden_keineUnterstützung,
                                               Hürden_StigmaUmfeld,
                                               Hürden_negErfahrungen,
                                               Hürden_negErwartungen,
                                               Hürden_Unwissenheit,
                                               Hürden_Wartezeiten,
                                               Hürden_keinProblembewusstsein,
                                               Hürden_keinVerständnis,
                                               Hürden_Scham,
                                               Hürden_TradGeschlechterrolle) %>%
  mutate(across(where(is.numeric), ~ . - 1)) 

EmpraData_nurHürden_t <- as.data.frame(t(EmpraData_nurHürden))
EmpraData_nurHürden_t$SUM <- rowSums(EmpraData_nurHürden_t, na.rm = TRUE)

EmpraData_nurHürden <- EmpraData_nurHürden_t %>% select(SUM)

label_Hürden <- c(
  "Überzeugung, es allein zu schaffen",
  "Keine Zeit aufgrund von Verpflichtungen",
  "Antriebslosigkeit",
  "Angst vor möglichen Konsequenzen",
  "Fehlendes Vertrauen in Bezugspersonen",
  "Finanzielle Barrieren",
  "Druck, nicht ausfallen zu können (privat)",
  "Druck, nicht ausfallen zu können (beruflich)",
  "Alkohol- und/oder Drogenmissbrauch",
  "Geringes Selbstwertgefühl",
  "Fehlende Unterstützung im sozialen Umfeld",
  "Stigmatisierung im sozialen Umfeld",
  "Negative Erfahrungen mit dem Gesundheitssystem",
  "Negative Erwartungen gegenüber dem Gesundheitssystem",
  "Unwissenheit über Anlaufstellen/ Behandlungsmöglichkeiten",
  "Lange Wartezeiten für Therapieplätze",
  "Mangelndes Problembewusstsein",
  "Mangelndes Verständnis, was bei mir los ist",
  "Scham, Hilfe zu benötigen",
  "Traditionelle Geschlechterrollen")

#Schwierige Hürden
EmpraData_schwierigeHürden <- EmpraData_SD %>% select(
  HüRang_Schwierig_alleineSchaffen, 
  HüRang_Schwierig_keineZeit,
  HüRang_Schwierig_Antriebslos,
  HüRang_Schwierig_AngstKonsequenz,
  HüRang_Schwierig_keinVertrauen,
  HüRang_Schwierig_finanzielleBarrieren,
  HüRang_Schwierig_DruckPrivat,
  HüRang_Schwierig_DruckBeruf,
  HüRang_Schwierig_Substanzkonsum,
  HüRang_Schwierig_geringerSelbstwert,
  HüRang_Schwierig_keineUnterstützung,
  HüRang_Schwierig_StigmaUmfeld,
  HüRang_Schwierig_negErfahrungen,
  HüRang_Schwierig_negErwartungen,
  HüRang_Schwierig_Unwissenheit,
  HüRang_Schwierig_Wartezeiten,
  HüRang_Schwierig_keinProblembewusstsein,
  HüRang_Schwierig_keinVerständnis,
  HüRang_Schwierig_Scham,
  HüRang_Schwierig_TradGeschelchterrolle)


EmpraData_schwierigeHürden <- EmpraData_schwierigeHürden %>% rowwise() %>% mutate(Max = if_else(all(is.na(c_across(everything()))), NA_real_, max(c_across(everything()), na.rm = TRUE))) 
EmpraData_schwierigeHürden <- EmpraData_schwierigeHürden %>% rowwise() %>% mutate(across(starts_with("Hü"), ~ Max+1 - . )) %>% ungroup()

EmpraData_schwierigeHürden <- EmpraData_schwierigeHürden %>%
  rowwise() %>%
  mutate(across(-Max, ~ . / Max)) %>%
  ungroup()

EmpraData_schwierigeHürden_t <- as.data.frame(t(EmpraData_schwierigeHürden))
EmpraData_schwierigeHürden_t$SUM <- rowSums(EmpraData_schwierigeHürden_t, na.rm = TRUE)

EmpraData_schwierigeHürden <- EmpraData_schwierigeHürden_t %>% select(SUM)

#Zeitspielige Hürden
EmpraData_ZeitHürden <- EmpraData_SD %>% select(
  HüRang_Zeit_alleineSchaffen, 
  HüRang_Zeit_keineZeit,
  HüRang_Zeit_Antriebslos,
  HüRang_Zeit_AngstKonsequenz,
  HüRang_Zeit_keinVertrauen,
  HüRang_Zeit_finanzielleBarrieren,
  HüRang_Zeit_DruckPrivat,
  HüRang_Zeit_DruckBeruf,
  HüRang_Zeit_Substanzkonsum,
  HüRang_Zeit_geringerSelbstwert,
  HüRang_Zeit_keineUnterstützung,
  HüRang_Zeit_StigmaUmfeld,
  HüRang_Zeit_negErfahrungen,
  HüRang_Zeit_negErwartungen,
  HüRang_Zeit_Unwissenheit,
  HüRang_Zeit_Wartezeiten,
  HüRang_Zeit_keinProblembewusstsein,
  HüRang_Zeit_keinVerständnis,
  HüRang_Zeit_Scham,
  HüRang_Zeit_TradGeschelchterrolle)


EmpraData_ZeitHürden <- EmpraData_ZeitHürden %>% rowwise() %>%  mutate(Max = if_else(all(is.na(c_across(everything()))), NA_real_, max(c_across(everything()), na.rm = TRUE))) %>%
  ungroup()
EmpraData_ZeitHürden <- EmpraData_ZeitHürden %>% rowwise() %>% mutate(across(starts_with("Hü"), ~ Max+1 - . )) %>% ungroup()

EmpraData_ZeitHürden <- EmpraData_ZeitHürden %>%
  rowwise() %>%
  mutate(across(-Max, ~ . / Max)) %>%
  ungroup()

EmpraData_ZeitHürden_t <- as.data.frame(t(EmpraData_ZeitHürden))
EmpraData_ZeitHürden_t$SUM <- rowSums(EmpraData_ZeitHürden_t, na.rm = TRUE)

EmpraData_ZeitHürden <- EmpraData_ZeitHürden_t %>% select(SUM)

#Scatterplots für Lineare Zusammenhänge

plot_Hürden_MHSAS <- ggplot(data = EmpraData_SD, aes(x = MHSAS_MW, y = Hürden_Anzahl))+
  geom_point()+
  geom_smooth(method = "lm", se = TRUE)

print(plot_Hürden_MHSAS)

plot_Hürden_DepSter <- ggplot(data = EmpraData_SD, aes(x = DepSter_MW, y = Hürden_Anzahl))+
  geom_point()+
  geom_smooth(method = "lm", se = TRUE)

print(plot_Hürden_DepSter)

plot_Hürden_SCS <- ggplot(data = EmpraData_SD, aes(x = SCS_MW, y = Hürden_Anzahl))+
  geom_point()+
  geom_smooth(method = "lm", se = TRUE)

print(plot_Hürden_SCS)

plot_Hürden_HLS <- ggplot(data = EmpraData_SD, aes(x = HLS_Sum, y = Hürden_Anzahl))+
  geom_point()+
  geom_smooth(method = "lm", se = TRUE)

print(plot_Hürden_HLS)

plot_Hürden_CMNI <- ggplot(data = EmpraData_SD, aes(x = CMNI_MW, y = Hürden_Anzahl))+
  geom_point()+
  geom_smooth(method = "lm", se = TRUE)

print(plot_Hürden_CMNI)

#Histogramme für Normalverteilung

plot_MHSAS <- ggplot(data = EmpraData_SD, aes(x = MHSAS_MW))+
  geom_histogram(fill = "steelblue4", colour = "white")
print(plot_MHSAS)

plot_DepSter_MW <- ggplot(data = EmpraData_SD, aes(x = DepSter_MW))+
  geom_histogram(binwidth = 0.25, fill = "steelblue4", colour = "white")
print(plot_DepSter_MW)

plot_SCS_MW <- ggplot(data = EmpraData_SD, aes(x = SCS_MW))+
  geom_histogram(fill = "steelblue4", colour = "white")
print(plot_SCS_MW)

plot_HLS_Sum <- ggplot(data = EmpraData_SD, aes(x = HLS_Sum))+
  geom_histogram(binwidth = 1, fill = "steelblue4", colour = "white")
print(plot_HLS_Sum)

plot_CMNI_MW <- ggplot(data = EmpraData_SD, aes(x = CMNI_MW))+
  geom_histogram(fill = "steelblue4", colour = "white")
print(plot_CMNI_MW)


Rel_all_MHSAS <- psych::alpha(EmpraData_SD[, c("MHSAS_01", "MHSAS_02", "MHSAS_03", "MHSAS_04", "MHSAS_05", "MHSAS_06", "MHSAS_07", "MHSAS_08", "MHSAS_09")])
Rel_MHSAS <- Rel_all_MHSAS$total$raw_alpha
print(Rel_MHSAS)

Rel_all_DepSter <- psych::alpha(EmpraData_SD[, c("DepSter_Lit_01", "DepSter_Lit_02", "DepSter_Lit_03", "DepSter_Lit_04", "DepSter_Lit_05", "DepSter_Mis_01", "DepSter_Mis_02", "DepSter_Mis_03", 
                                                 "DepSter_Mis_04", "DepSter_Mis_05", "DepSter_Mis_06", "DepSter_Mis_07", "DepSter_Mis_08")])
Rel_DepSter <- Rel_all_DepSter$total$raw_alpha
print(Rel_DepSter)

Rel_all_SCS <- psych::alpha(EmpraData_SD[, c("SCS_01", "SCS_02", "SCS_03", "SCS_04", "SCS_05", "SCS_06", "SCS_07", "SCS_08", "SCS_09", "SCS_10",
                                             "SCS_11", "SCS_12", "SCS_13", "SCS_14", "SCS_15", "SCS_16", "SCS_17", "SCS_18", "SCS_19", "SCS_20")])
Rel_SCS <- Rel_all_SCS$total$raw_alpha
print(Rel_SCS)

Rel_all_HLS <- psych::alpha(EmpraData_SD[, c("HLS_01", "HLS_02", "HLS_03", "HLS_04", "HLS_05", "HLS_06", "HLS_07", "HLS_08",
                                             "HLS_09", "HLS_10", "HLS_11", "HLS_12", "HLS_13", "HLS_14", "HLS_15", "HLS_16")])
Rel_HLS <- Rel_all_HLS$total$raw_alpha
print(Rel_HLS)

Rel_all_CMNI <- psych::alpha(EmpraData_SD[, c("CMNI_01", "CMNI_02", "CMNI_03", "CMNI_04", "CMNI_05", "CMNI_06", "CMNI_07", "CMNI_08", "CMNI_09", "CMNI_10",
                                              "CMNI_11", "CMNI_12", "CMNI_13", "CMNI_14", "CMNI_15", "CMNI_16", "CMNI_17", "CMNI_18", "CMNI_19", "CMNI_20",
                                              "CMNI_21", "CMNI_22", "CMNI_23", "CMNI_24", "CMNI_25", "CMNI_26", "CMNI_27", "CMNI_28", "CMNI_29", "CMNI_30")])
Rel_CMNI <- Rel_all_CMNI$total$raw_alpha
print(Rel_CMNI)

print(mean(EmpraData_SD$MHSAS_MW))
print(mean(EmpraData_SD$DepSter_MW))
print(mean(EmpraData_SD$SCS_MW))
print(mean(EmpraData_SD$HLS_Sum))
print(mean(EmpraData_SD$CMNI_MW))

print(sd(EmpraData_SD$MHSAS_MW))
print(sd(EmpraData_SD$DepSter_MW))
print(sd(EmpraData_SD$SCS_MW))
print(sd(EmpraData_SD$HLS_Sum))
print(sd(EmpraData_SD$CMNI_MW))

print(summary(EmpraData_SD$MHSAS_MW))
print(summary(EmpraData_SD$DepSter_MW))
print(summary(EmpraData_SD$SCS_MW))
print(summary(EmpraData_SD$HLS_Sum))
print(summary(EmpraData_SD$CMNI_MW))

nonna <- sum(!is.na(EmpraData_SD$CMNI_MW))
print(nonna
)