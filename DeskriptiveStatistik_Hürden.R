install.packages("forcats")
library(forcats)
library(tidyverse)
library(psych)
library(summarytools)
library(apaTables)

EmpraData <- read_csv("Empra25Data.csv")

EmpraData_SD <- EmpraData %>% mutate(
  SD_Berufsfeld = as.factor(SD_Berufsfeld),
  SD_Beziehung = as.factor(SD_Beziehung),
  SD_Bildung = as.factor(SD_Bildung),
  SD_Kinder = as.factor(SD_Kinder), 
  SD_Tätigkeit = as.factor(SD_Tätigkeit),
  SD_Wohnsituation = as.factor(SD_Wohnsituation),
  psychHilfe = as.factor(psychHilfe),
  Diagnose = as.factor(Diagnose))


a <- table(EmpraData_SD$SD_Tätigkeit)

descr(EmpraData$Wahrnehmungslatenz)

#psychHilfe
label_psychHilfe <- c("1" = "Ja, ich habe in der Vergangenheit eine solche Behandlung in Anspruch genommen.", "2" = "Ja, ich bin aktuell in einer solchen Behandlung.", "3" = "Ja, ich hatte ein Erst- bzw. Beratungsgespräch.",
                      "4" =  "Nein, aber ich habe mich aufgrund meiner Gemütslage an meine Hausarztpraxis gewandt.", "5" = "Nein, ich habe keine solche Hilfe in Anspruch genommen.","6" =  "Anderes:")
label_psychHilfe <- str_wrap(as.character(label_psychHilfe), width = 30)

plot_psychHilfe <- ggplot(EmpraData_SD, aes(y = psychHilfe)) +
  geom_bar(fill = "plum3") +
  scale_y_discrete(label = label_psychHilfe)+
  theme(axis.text.y.left = element_text(size=16, color="grey30"),
        axis.text.x=element_text(size=16, color="grey30"),
        axis.title.x=element_text(size=16, color="black"),
        axis.ticks.y.left = element_blank(),
        plot.background = element_rect(fill = "white"),  # Background color of entire plot
        panel.background = element_rect(fill = "white"), # Background color of plotting area
        panel.grid.major.x=element_line(color="gray90"), # Major horizontal grid lines
        panel.grid.minor.x=element_line(color="gray90"), # Minor horizontal grid lines
        panel.grid.major.y=element_blank(),              # Remove major vertical grid lines
        panel.grid.minor.y=element_blank())+               # Remove minor vertical grid lines)
  labs(title = "psychHilfe", x = "Häufigkeit", y ="")

print(plot_psychHilfe)

#Diagnose
label_Diagnose <- c("1" = "Ja, ich habe eine Diagnose durch Ärzt/innen und/oder Therapeut/innen erhalten.", "2" = "Ja, mir wurde durch Ärzt/innen und/oder Therapeut/innen der Verdacht geäußert.", "3" = "Mir wurde der Verdacht in meinem privaten Umfeld geäußert.",
                    "4" = "Ich habe selbst den Verdacht, dass ich aktuell eine Depression erlebe.", "5" = "Ich bin mir nicht sicher.", "6" =  "Nein, definitiv nicht.", "7" = "Anderes", "8" = "Ich habe selbst den Verdacht, dass ich in der Vergangenheit eine Depression hatte.")

label_Diagnose <- str_wrap(as.character(label_Diagnose), width = 30)

plot_Diagnose <- ggplot(EmpraData_SD, aes(y = Diagnose)) +
  geom_bar(fill = "cadetblue") +
  scale_y_discrete(label = label_Diagnose)+
  theme(axis.text.y.left = element_text(size=16, color="grey30"),
        axis.text.x=element_text(size=16, color="grey30"),
        axis.title.x=element_text(size=16, color="black"),
        axis.ticks.y.left = element_blank(),
        plot.background = element_rect(fill = "white"),  # Background color of entire plot
        panel.background = element_rect(fill = "white"), # Background color of plotting area
        panel.grid.major.x=element_line(color="gray90"), # Major horizontal grid lines
        panel.grid.minor.x=element_line(color="gray90"), # Minor horizontal grid lines
        panel.grid.major.y=element_blank(),              # Remove major vertical grid lines
        panel.grid.minor.y=element_blank())+               # Remove minor vertical grid lines)
  labs(title = "psychHilfe", x = "Häufigkeit", y ="")

print(plot_Diagnose)


#SD Beruf
label_Berufsfeld <- c("1" = "praktisch-technisch","2" = "wissenschaftlich-forschend", "3" = "künstlerisch-sprachlich", 
                      "4" = "sozial-erziehend-pflegend", "5" = "wirtschaftlich", "6" = "verwaltend", "7" = "rechtlich", "8" = "Sonstiges")

plot_Beruf <- ggplot(EmpraData_SD, aes(y = SD_Berufsfeld)) +
  geom_bar(fill = "skyblue") +
  scale_y_discrete(label = label_Berufsfeld)+
  theme(axis.text.y.left = element_text(size=16, color="grey30"),
        axis.text.x=element_text(size=16, color="grey30"),
        axis.title.x=element_text(size=16, color="black"),
        axis.ticks.y.left = element_blank(),
        plot.background = element_rect(fill = "white"),  # Background color of entire plot
        panel.background = element_rect(fill = "white"), # Background color of plotting area
        panel.grid.major.x=element_line(color="gray90"), # Major horizontal grid lines
        panel.grid.minor.x=element_line(color="gray90"), # Minor horizontal grid lines
        panel.grid.major.y=element_blank(),              # Remove major vertical grid lines
        panel.grid.minor.y=element_blank())+               # Remove minor vertical grid lines)
  labs(title = "Berufsfeld", x = "Häufigkeit", y ="")

print(plot_Beruf)


#SD Beziehung
label_Beziehung <- c("1" = "Single/Ledig","2" = "In fester Partnerschaft", "3" = "Verheiratet", "4" = "In Trennung/geschieden", "5" = "Verwitwet", "6" = "Anderes")

plot_Beziehung <- ggplot(EmpraData_SD, aes(y = fct_rev(fct_infreq(SD_Beziehung)))) +
  geom_bar(fill = "darkseagreen2") +
  scale_y_discrete(label = label_Beziehung)+
  theme(axis.text.y.left = element_text(size=16, color="grey30"),
        axis.text.x=element_text(size=16, color="grey30"),
        axis.title.x=element_text(size=16, color="black"),
        axis.ticks.y.left = element_blank(),
        plot.background = element_rect(fill = "white"),  # Background color of entire plot
        panel.background = element_rect(fill = "white"), # Background color of plotting area
        panel.grid.major.x=element_line(color="gray90"), # Major horizontal grid lines
        panel.grid.minor.x=element_line(color="gray90"), # Minor horizontal grid lines
        panel.grid.major.y=element_blank(),              # Remove major vertical grid lines
        panel.grid.minor.y=element_blank())+               # Remove minor vertical grid lines)
  labs(title = "Beziehung", x = "Häufigkeit", y ="")

print(plot_Beziehung)

#SD Bildung
label_Bildung <- c("1" = "kein Abschluss","2" = "Hauptschulabschluss", "3" = "Mittlere Reife", "4" = "Fachhochschulreife", "5" = "Abitur",
                   "6" = "Bachelor/Vordiplom", "7" = "Master/Diplom/Magister", "8" = "Promotion", "9" = "Anderes")

plot_Bildung <- ggplot(EmpraData_SD, aes(y = fct_rev(fct_infreq(SD_Bildung)))) +
  geom_bar(fill = "hotpink2") +
  scale_y_discrete(label = label_Bildung)+
  theme(axis.text.y.left = element_text(size=16, color="grey30"),
        axis.text.x=element_text(size=16, color="grey30"),
        axis.title.x=element_text(size=16, color="black"),
        axis.ticks.y.left = element_blank(),
        plot.background = element_rect(fill = "white"),  # Background color of entire plot
        panel.background = element_rect(fill = "white"), # Background color of plotting area
        panel.grid.major.x=element_line(color="gray90"), # Major horizontal grid lines
        panel.grid.minor.x=element_line(color="gray90"), # Minor horizontal grid lines
        panel.grid.major.y=element_blank(),              # Remove major vertical grid lines
        panel.grid.minor.y=element_blank())+               # Remove minor vertical grid lines)
  labs(title = "Bildung", x = "Häufigkeit", y ="")

print(plot_Bildung)


#SD Tätigkeit
label_Tätigkeit <- c("1" = "keine Tätigkeit (arbeitsunfähig)","2" = "keine Tätigkeit (arbeitssuchend)", "3" = "Schule", "4" = "Ausbildung", "5" = "Studium",
                     "6" = "Angestelltentätigkeit", "7" = "Selbstständigkeit", "8" = "Rente", "9" = "Anderes")

plot_Tätigkeit<- ggplot(EmpraData_SD, aes(y = fct_rev(fct_infreq(SD_Tätigkeit)))) +
  geom_bar(fill = "sienna2") +
  scale_y_discrete(label = label_Tätigkeit)+
  theme(axis.text.y.left = element_text(size=16, color="grey30"),
        axis.text.x=element_text(size=16, color="grey30"),
        axis.title.x=element_text(size=16, color="black"),
        axis.ticks.y.left = element_blank(),
        plot.background = element_rect(fill = "white"),  # Background color of entire plot
        panel.background = element_rect(fill = "white"), # Background color of plotting area
        panel.grid.major.x=element_line(color="gray90"), # Major horizontal grid lines
        panel.grid.minor.x=element_line(color="gray90"), # Minor horizontal grid lines
        panel.grid.major.y=element_blank(),              # Remove major vertical grid lines
        panel.grid.minor.y=element_blank())+               # Remove minor vertical grid lines)
  labs(title = "Tätigkeit", x = "Häufigkeit", y ="")

print(plot_Tätigkeit)

#SD Kinder
label_Kinder <- c("1" = "Nein, ich habe keine Kinder.","2" = "Ja, bei mir wohnend.", "3" = "Ja, anteilig bei mir wohnend.", "4" = "Ja, aber nicht bei mir wohnend.")

plot_Kinder<- ggplot(EmpraData_SD, aes(y = fct_rev(fct_infreq(SD_Kinder)))) +
  geom_bar(fill = "darkgoldenrod2") +
  scale_y_discrete(label = label_Kinder)+
  theme(axis.text.y.left = element_text(size=16, color="grey30"),
        axis.text.x=element_text(size=16, color="grey30"),
        axis.title.x=element_text(size=16, color="black"),
        axis.ticks.y.left = element_blank(),
        plot.background = element_rect(fill = "white"),  # Background color of entire plot
        panel.background = element_rect(fill = "white"), # Background color of plotting area
        panel.grid.major.x=element_line(color="gray90"), # Major horizontal grid lines
        panel.grid.minor.x=element_line(color="gray90"), # Minor horizontal grid lines
        panel.grid.major.y=element_blank(),              # Remove major vertical grid lines
        panel.grid.minor.y=element_blank())+               # Remove minor vertical grid lines)
  labs(title = "Kinder", x = "Häufigkeit", y ="")

print(plot_Kinder)

#SD Wohnsituation
label_Wohnsituation <- c("1" = "Mit Partner:in zusammen lebend","2" = "In einer WG/mit Freunden zusammen lebend", "3" = "Bei/mit sonstiger Familie zusammen lebend", 
                         "4" = "Alleine mit meinen Kindern zusammen lebend", "5" = "Alleine lebend", "6" = "Anderes")

plot_Wohnsituation <- ggplot(EmpraData_SD, aes(y = fct_rev(fct_infreq(SD_Wohnsituation)))) +
  geom_bar(fill = "steelblue3") +
  scale_y_discrete(label = label_Wohnsituation)+
  theme(axis.text.y.left = element_text(size=16, color="grey30"),
        axis.text.x=element_text(size=16, color="grey30"),
        axis.title.x=element_text(size=16, color="black"),
        axis.ticks.y.left = element_blank(),
        plot.background = element_rect(fill = "white"),  # Background color of entire plot
        panel.background = element_rect(fill = "white"), # Background color of plotting area
        panel.grid.major.x=element_line(color="gray90"), # Major horizontal grid lines
        panel.grid.minor.x=element_line(color="gray90"), # Minor horizontal grid lines
        panel.grid.major.y=element_blank(),              # Remove major vertical grid lines
        panel.grid.minor.y=element_blank())+               # Remove minor vertical grid lines)
  labs(title = "Wohnsituation", x = "Häufigkeit", y ="")

print(plot_Wohnsituation)


print(mean(EmpraData_SD$SD_Alter))
print(sd(EmpraData_SD$SD_Alter))

print(mean(EmpraData_SD$PHQ2_Sum))
print(sd(EmpraData_SD$PHQ2_Sum))

#Hürden Anzahl

plot_AnzahlHürden <- ggplot(EmpraData_SD, aes(x = Hürden_Anzahl)) +
  geom_bar(fill = "steelblue1")+
  theme(plot.background = element_rect(fill = "white"),  # Background color of entire plot
        panel.background = element_rect(fill = "white"), # Background color of plotting area
        panel.grid.major.y=element_line(color="gray90"), # Major horizontal grid lines
        panel.grid.minor.y=element_line(color="gray90"), # Minor horizontal grid lines
        panel.grid.major.x=element_blank(),              # Remove major vertical grid lines
        panel.grid.minor.x=element_blank()) 

print(plot_AnzahlHürden)
print(mean(EmpraData_SD$Hürden_Anzahl))
print(sd(EmpraData_SD$Hürden_Anzahl))
print(summary(EmpraData_SD$Hürden_Anzahl))



EmpraData_nurHürden <- EmpraData_SD %>% select(Hürden_alleineSchaffen, 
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


Rel_all_MHSAS <- psych::alpha(EmpraData[, c("MHSAS_01", "MHSAS_02", "MHSAS_03", "MHSAS_04", "MHSAS_05", "MHSAS_06", "MHSAS_07", "MHSAS_08", "MHSAS_09")])
Rel_MHSAS <- Rel_all_MHSAS$total$raw_alpha
print(Rel_MHSAS)

Rel_all_DepSter_Lit <- psych::alpha(EmpraData[, c("DepSter_Lit_01", "DepSter_Lit_02", "DepSter_Lit_03", "DepSter_Lit_04", "DepSter_Lit_05")])
Rel_DepSter_Lit <- Rel_all_DepSter_Lit$total$raw_alpha
print(Rel_DepSter_Lit)

Rel_all_DepSter_Mis <- psych::alpha(EmpraData[, c("DepSter_Mis_01", "DepSter_Mis_02", "DepSter_Mis_03", 
                                              "DepSter_Mis_04", "DepSter_Mis_05", "DepSter_Mis_06", "DepSter_Mis_07", "DepSter_Mis_08")])
Rel_DepSter_Mis <- Rel_all_DepSter_Mis$total$raw_alpha
print(Rel_DepSter_Mis)

Rel_all_SCS <- psych::alpha(EmpraData[, c("SCS_01", "SCS_02", "SCS_03", "SCS_04", "SCS_05", "SCS_06", "SCS_07", "SCS_08", "SCS_09", "SCS_10",
                                             "SCS_11", "SCS_12", "SCS_13", "SCS_14", "SCS_15", "SCS_16", "SCS_17", "SCS_18", "SCS_19", "SCS_20")])
Rel_SCS <- Rel_all_SCS$total$raw_alpha
print(Rel_SCS)

Rel_all_HLS <- psych::alpha(EmpraData[, c("HLS_01", "HLS_02", "HLS_03", "HLS_04", "HLS_05", "HLS_06", "HLS_07", "HLS_08",
                                             "HLS_09", "HLS_10", "HLS_11", "HLS_12", "HLS_13", "HLS_14", "HLS_15", "HLS_16")])
Rel_HLS <- Rel_all_HLS$total$raw_alpha
print(Rel_HLS)

Rel_all_CMNI <- psych::alpha(EmpraData[, c("CMNI_01", "CMNI_02", "CMNI_03", "CMNI_04", "CMNI_05", "CMNI_06", "CMNI_07", "CMNI_08", "CMNI_09", "CMNI_10",
                                              "CMNI_11", "CMNI_12", "CMNI_13", "CMNI_14", "CMNI_15", "CMNI_16", "CMNI_17", "CMNI_18", "CMNI_19", "CMNI_20",
                                              "CMNI_21", "CMNI_22", "CMNI_23", "CMNI_24", "CMNI_25", "CMNI_26", "CMNI_27", "CMNI_28", "CMNI_29", "CMNI_30")], check.keys = TRUE
                             )
Rel_CMNI <- Rel_all_CMNI$total$raw_alpha
print(Rel_CMNI)

descr(EmpraData$PHQ2_Sum)
descr(EmpraData$MHSAS_MW)
descr(EmpraData$DepSter_Lit_MW)
descr(EmpraData$DepSter_Mis_MW)
descr(EmpraData$SCS_MW)
descr(EmpraData$HLS_Sum)
descr(EmpraData$CMNI_MW)
descr(EmpraData$ProzEinschränkung)
descr(EmpraData$VergleichAndere)

KonstrukteTabelle <- EmpraData %>% select(PHQ2_Sum, MHSAS_MW, DepSter_Lit_MW, DepSter_Mis_MW, SCS_MW, HLS_Sum, CMNI_MW, ProzEinschränkung, VergleichAndere)
KonstrukteLatenz <- EmpraData %>% select(PHQ2_Sum, MHSAS_MW, DepSter_Lit_MW, DepSter_Mis_MW, SCS_MW, HLS_Sum, CMNI_MW, ProzEinschränkung, VergleichAndere, Wahrnehmungslatenz, Problemlatenz, Öffnungslatenz, Erkenntnislatenz, Gesamtlatenz, Hürden_Anzahl) %>% filter(Gesamtlatenz < 700)

n_matrix <- crossprod(!is.na(KonstrukteLatenz))

# Freiheitsgrade
df_matrix <- n_matrix - 2

df_matrix

apa.cor.table(KonstrukteTabelle, filename="corrTabelle_Konstrukte.doc", show.conf.interval=F)
apa.cor.table(KonstrukteLatenz, filename="corrTabelle_KonstrukteLatenz.doc", show.conf.interval=F)

###### Latenzen ######

#LatenzOnly %>% filter((Problemlatenz < Wahrnehmungslatenz) | (Öffnungslatenz < Wahrnehmungslatenz) | 
                      #(Erkenntnislatenz < Wahrnehmungslatenz) | (Gesamtlatenz < Wahrnehmungslatenz))

EmpraData %>% descr(Wahrnehmungslatenz)
EmpraData %>% descr(Problemlatenz)
EmpraData %>% descr(Öffnungslatenz)

EmpraData %>% filter(Behandlungserfahrung_dich == 1) %>% descr(Wahrnehmungslatenz)
EmpraData %>% filter(Behandlungserfahrung_dich == 1) %>% descr(Problemlatenz)
EmpraData %>% filter(Behandlungserfahrung_dich == 1) %>% descr(Öffnungslatenz)
EmpraData %>% filter(Behandlungserfahrung_dich == 1) %>% descr(Erkenntnislatenz)
EmpraData %>% filter(Behandlungserfahrung_dich == 1) %>% descr(Gesamtlatenz)

EmpraData %>% filter(Behandlungserfahrung_dich == 2) %>% descr(Wahrnehmungslatenz)
EmpraData %>% filter(Behandlungserfahrung_dich == 2) %>% descr(Problemlatenz)
EmpraData %>% filter(Behandlungserfahrung_dich == 2) %>% descr(Öffnungslatenz)

