install.packages("forcats")
install.packages("summarytools")
library(forcats)
library(tidyverse)
library(psych)
library(summarytools)

EmpraData <- read_csv("Empra25Data.csv")

EmpraData <-  EmpraData %>% mutate(Hürden_Anzahl = ifelse(Hürden_Anzahl > 0, Hürden_Anzahl, 0))

####### Hürden - Anzahl #######
plot_AnzahlHürden <- ggplot(EmpraData, aes(x = Hürden_Anzahl)) +
  geom_bar(fill = "steelblue1")+
  geom_text(stat='count', aes(label=paste0(round((..count.. / 178) * 100, 1), "%")), vjust = 1.3, size=11, color = "white")+
  geom_text(stat='count', aes(label=..count..), vjust = -0.4, size=12, color = "grey30")+
  theme_minimal()+
  scale_x_continuous(breaks = c(0, 1, 2, 3, 4, 5, 6, 7, 8))+
  theme(plot.title = element_text(size = 40, hjust = 0.5, color = "grey20", face = "bold"),
        axis.text.x = element_text(size = 35, color = "grey30"),
        axis.title.x = element_text(size = 35, color = "grey30"),
        axis.text.y = element_text(size = 35, color = "grey30"),
        axis.title.y = element_text(size = 35, color = "grey30"))+
  labs(title = "Anzahl ausgewählter Hürden", x = "", y = "Absolute Häufigkeit")
  

ggsave("plot_AnzahlHürden.svg", plot_AnzahlHürden, width = 25, height = 14)

plot_AnzahlHürden_Kontakt <- ggplot(EmpraData, aes(x = Hürden_Anzahl, fill = as.factor(Behandlungserfahrung_dich))) +
  geom_bar()+
  scale_fill_discrete(labels=c("1" = "Kontakt aufgenommen\nzu Hilfsangeboten", "2" = "keine Unterstützung\naufgesucht")) +
  theme_minimal()+
  scale_x_continuous(breaks = c(0, 1, 2, 3, 4, 5, 6, 7, 8))+
  theme(plot.title = element_text(size = 40, hjust = 0.5, color = "grey20", face = "bold"),
        axis.text.x = element_text(size = 35, color = "grey30"),
        axis.title.x = element_text(size = 35, color = "grey30"),
        axis.text.y = element_text(size = 35, color = "grey30"),
        axis.title.y = element_text(size = 35, color = "grey30"),
        legend.title =element_text(size = 35, color = "grey30", face = "bold"),
        legend.key.spacing.y = unit(10, "pt"),
        legend.text = element_text(size = 35, color = "grey30"))+
  labs(title = "Anzahl ausgewählter Hürden", x = "", y = "Absolute Häufigkeit", fill = "Gruppenzugehörigkeit")


ggsave("plot_AnzahlHürden_Kontakt.svg", plot_AnzahlHürden_Kontakt, width = 30, height = 14)

mean(EmpraData$Hürden_Anzahl)
sd(EmpraData$Hürden_Anzahl)
median(EmpraData$Hürden_Anzahl)

####### Daten vorbereiten für Ranking Auswertung #######

EmpraData_nurHürden <- EmpraData %>% select(Hürden_alleineSchaffen, 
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

####### Hürden - Emotionale Schwierigkeit ######
EmpraData_schwierigeHürden <- EmpraData %>% select(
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
  HüRang_Schwierig_TradGeschelchterrolle,
  Hürden_Anzahl) %>% rename(
     Anzahl                                                       = Hürden_Anzahl,
    `Überzeugung, es allein zu schaffen`                          = HüRang_Schwierig_alleineSchaffen,
    `Keine Zeit aufgrund von Verpflichtungen`                     = HüRang_Schwierig_keineZeit,
    `Antriebslosigkeit`                                           = HüRang_Schwierig_Antriebslos,
    `Angst vor möglichen Konsequenzen`                            = HüRang_Schwierig_AngstKonsequenz,
    `Fehlendes Vertrauen in Bezugspersonen`                       = HüRang_Schwierig_keinVertrauen,
    `Finanzielle Barrieren`                                       = HüRang_Schwierig_finanzielleBarrieren,
    `Druck, nicht ausfallen zu können (privat)`                   = HüRang_Schwierig_DruckPrivat,
    `Druck, nicht ausfallen zu können (beruflich)`                = HüRang_Schwierig_DruckBeruf,
    `Alkohol- und/oder Drogenmissbrauch`                          = HüRang_Schwierig_Substanzkonsum,
    `Geringes Selbstwertgefühl`                                   = HüRang_Schwierig_geringerSelbstwert,
    `Fehlende Unterstützung im sozialen Umfeld`                   = HüRang_Schwierig_keineUnterstützung,
    `Stigmatisierung im sozialen Umfeld`                          = HüRang_Schwierig_StigmaUmfeld,
    `Negative Erfahrungen mit dem Gesundheitssystem`              = HüRang_Schwierig_negErfahrungen,
    `Negative Erwartungen gegenüber dem Gesundheitssystem`        = HüRang_Schwierig_negErwartungen,
    `Unwissenheit über Anlaufstellen/ Behandlungsmöglichkeiten`   = HüRang_Schwierig_Unwissenheit,
    `Lange Wartezeiten für Therapieplätze`                        = HüRang_Schwierig_Wartezeiten,
    `Mangelndes Problembewusstsein`                               = HüRang_Schwierig_keinProblembewusstsein,
    `Mangelndes Verständnis, was bei mir los ist`                 = HüRang_Schwierig_keinVerständnis,
    `Scham, Hilfe zu benötigen`                                   = HüRang_Schwierig_Scham,
    `Traditionelle Geschlechterrollen`                            = HüRang_Schwierig_TradGeschelchterrolle
  )


#EmpraData_schwierigeHürden <- EmpraData_schwierigeHürden %>% rowwise() %>% mutate(Max = if_else(all(is.na(c_across(everything()))), NA_real_, max(c_across(everything()), na.rm = TRUE))) #maximalen Score ermitteln
EmpraData_schwierigeHürden <- EmpraData_schwierigeHürden %>% rowwise() %>% mutate(across(starts_with("Hü"), ~ (Anzahl)+1 - . )) %>% ungroup() #Rankings flippen, sodass hoher Wert = hoher Rang ist

EmpraData_schwierigeHürden <- EmpraData_schwierigeHürden %>%
  rowwise() %>%
  mutate(across(-Anzahl, ~ . / Anzahl)) %>%
  ungroup() %>% select(-Anzahl)

Deskriptionen_schwierigeHürden <- data.frame(
  Statistic = character(),
  Value = numeric(),
  row.names = NULL)

for (col_name in names(EmpraData_schwierigeHürden)) {
  
  # Calculate statistics
  col_mean <- mean(EmpraData_schwierigeHürden[[col_name]], na.rm = TRUE)
  col_sd <- sd(EmpraData_schwierigeHürden[[col_name]], na.rm = TRUE)
  col_min <- min(EmpraData_schwierigeHürden[[col_name]], na.rm = TRUE)
  col_max <- max(EmpraData_schwierigeHürden[[col_name]], na.rm = TRUE)
  
  # Append to summary dataframe
  Deskriptionen_schwierigeHürden <- rbind(Deskriptionen_schwierigeHürden,
                      data.frame(Statistic = paste(col_name, "Mean"), Value = col_mean),
                      data.frame(Statistic = paste(col_name, "SD"), Value = col_sd),
                      data.frame(Statistic = paste(col_name, "Min"), Value = col_min),
                      data.frame(Statistic = paste(col_name, "Max"), Value = col_max))
}

MW_schwierigeHürden <- data.frame(
  Statistic = character(),
  Value = numeric(),
  row.names = NULL)

for (col_name in names(EmpraData_schwierigeHürden)) {
  
  # Calculate statistics
  col_mean <- (mean(EmpraData_schwierigeHürden[[col_name]], na.rm = TRUE))*100
  
  # Append to summary dataframe
  MW_schwierigeHürden <- rbind(MW_schwierigeHürden,
                                          data.frame(Statistic = col_name, Value = col_mean))
}


EmpraData_schwierigeHürden_t <- as.data.frame(t(EmpraData_schwierigeHürden))
EmpraData_schwierigeHürden_t$SUM <- rowSums(EmpraData_schwierigeHürden_t, na.rm = TRUE)

EmpraData_schwierigeHürden_t$Relational <- ((EmpraData_schwierigeHürden_t$SUM) / 178)*100
EmpraData_schwierigeHürden <- EmpraData_schwierigeHürden_t %>% select(Relational) %>% rownames_to_column("Hürden")

####### Hürden - Zeitfaktor/Latenz #######
EmpraData_ZeitHürden <- EmpraData %>% select(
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
  HüRang_Zeit_TradGeschelchterrolle,
  Hürden_Anzahl) %>% rename(
     Anzahl                                                       = Hürden_Anzahl,
    `Überzeugung, es allein zu schaffen`                          = HüRang_Zeit_alleineSchaffen,
    `Keine Zeit aufgrund von Verpflichtungen`                     = HüRang_Zeit_keineZeit,
    `Antriebslosigkeit`                                           = HüRang_Zeit_Antriebslos,
    `Angst vor möglichen Konsequenzen`                            = HüRang_Zeit_AngstKonsequenz,
    `Fehlendes Vertrauen in Bezugspersonen`                       = HüRang_Zeit_keinVertrauen,
    `Finanzielle Barrieren`                                       = HüRang_Zeit_finanzielleBarrieren,
    `Druck, nicht ausfallen zu können (privat)`                   = HüRang_Zeit_DruckPrivat,
    `Druck, nicht ausfallen zu können (beruflich)`                = HüRang_Zeit_DruckBeruf,
    `Alkohol- und/oder Drogenmissbrauch`                          = HüRang_Zeit_Substanzkonsum,
    `Geringes Selbstwertgefühl`                                   = HüRang_Zeit_geringerSelbstwert,
    `Fehlende Unterstützung im sozialen Umfeld`                   = HüRang_Zeit_keineUnterstützung,
    `Stigmatisierung im sozialen Umfeld`                          = HüRang_Zeit_StigmaUmfeld,
    `Negative Erfahrungen mit dem Gesundheitssystem`              = HüRang_Zeit_negErfahrungen,
    `Negative Erwartungen gegenüber dem Gesundheitssystem`        = HüRang_Zeit_negErwartungen,
    `Unwissenheit über Anlaufstellen/ Behandlungsmöglichkeiten`   = HüRang_Zeit_Unwissenheit,
    `Lange Wartezeiten für Therapieplätze`                        = HüRang_Zeit_Wartezeiten,
    `Mangelndes Problembewusstsein`                               = HüRang_Zeit_keinProblembewusstsein,
    `Mangelndes Verständnis, was bei mir los ist`                 = HüRang_Zeit_keinVerständnis,
    `Scham, Hilfe zu benötigen`                                   = HüRang_Zeit_Scham,
    `Traditionelle Geschlechterrollen`                            = HüRang_Zeit_TradGeschelchterrolle
    )



EmpraData_ZeitHürden <- EmpraData_ZeitHürden %>% rowwise() %>% mutate(across(starts_with("Hü"), ~ (Anzahl)+1 - . )) %>% ungroup()

EmpraData_ZeitHürden <- EmpraData_ZeitHürden %>%
  rowwise() %>%
  mutate(across(-Anzahl, ~ . / Anzahl)) %>%
  ungroup() %>% select(-Anzahl)

MW_ZeitHürden <- data.frame(
  Statistic = character(),
  Value = numeric(),
  row.names = NULL)

for (col_name in names(EmpraData_ZeitHürden)) {
  
  # Calculate statistics
  col_mean <- (mean(EmpraData_ZeitHürden[[col_name]], na.rm = TRUE))*100
  
  # Append to summary dataframe
  MW_ZeitHürden <- rbind(MW_ZeitHürden,
                               data.frame(Statistic = col_name, Value = col_mean))
}

EmpraData_ZeitHürden_t <- as.data.frame(t(EmpraData_ZeitHürden))
EmpraData_ZeitHürden_t$SUM <- rowSums(EmpraData_ZeitHürden_t, na.rm = TRUE)

EmpraData_ZeitHürden_t$Relational <- ((EmpraData_ZeitHürden_t$SUM) / 178)*100
EmpraData_ZeitHürden <- EmpraData_ZeitHürden_t %>% select(Relational)  %>% rownames_to_column("Hürden")

EmpraData_Ranking <- left_join(EmpraData_schwierigeHürden, EmpraData_ZeitHürden, join_by("Hürden"))

EmpraData_Ranking <- EmpraData_Ranking %>% rename(`Emotionale Schwierigkeit` = Relational.x,
                                                  `Zeitliche Relevanz` = Relational.y) %>% mutate(
                                                    across(where(is.numeric), ~ round(., 2)))

EmpraData_MWRanking <- left_join(MW_schwierigeHürden, MW_ZeitHürden, join_by(Statistic))
EmpraData_MWRanking <- EmpraData_MWRanking %>% rename(`Emotionale Schwierigkeit` = Value.x,
                                                  `Zeitliche Relevanz` = Value.y) %>% mutate(
                                                    across(where(is.numeric), ~ round(., 2)))

Reihenfolge <- c("Lange Wartezeiten für Therapieplätze",
                 "Geringes Selbstwertgefühl",
                 "Antriebslosigkeit",
                 "Überzeugung, es allein zu schaffen",
                 "Scham, Hilfe zu benötigen",
                 "Druck, nicht ausfallen zu können (beruflich)",
                 "Angst vor möglichen Konsequenzen",
                 "Mangelndes Verständnis, was bei mir los ist",
                 "Druck, nicht ausfallen zu können (privat)",
                 "Stigmatisierung im sozialen Umfeld",
                 "Keine Zeit aufgrund von Verpflichtungen",
                 "Traditionelle Geschlechterrollen",
                 "Mangelndes Problembewusstsein",
                 "Unwissenheit über Anlaufstellen/ Behandlungsmöglichkeiten",
                 "Fehlendes Vertrauen in Bezugspersonen",
                 "Fehlende Unterstützung im sozialen Umfeld",
                 "Negative Erfahrungen mit dem Gesundheitssystem",
                 "Finanzielle Barrieren",
                 "Negative Erwartungen gegenüber dem Gesundheitssystem",
                 "Alkohol- und/oder Drogenmissbrauch")

Reihenfolge <- rev(Reihenfolge)
EmpraData_Ranking$Hürden <- factor(EmpraData_Ranking$Hürden, levels = Reihenfolge)

####### Ranking Plots ######

EmpraData_Ranking_long <- pivot_longer(EmpraData_Ranking, c("Emotionale Schwierigkeit", "Zeitliche Relevanz"), names_to = "Ranking", values_to =  "Platzierung")


RankingPlot <- ggplot(EmpraData_Ranking_long, aes(x = Hürden, y = Platzierung, fill = as.factor(Ranking), color = as.factor(Ranking)))+
  geom_bar(stat = "identity", position = position_dodge(width = 0.8), width = 0.85)+
  coord_flip()+
  geom_text(stat= "identity",
    aes(label = Platzierung, group = Ranking), 
    hjust = -0.25,
    position = position_dodge(width = 0.75),
    inherit.aes = TRUE,
    size=6, color = "grey30")+
  theme_minimal()+
  scale_fill_manual(values = c("#98bdd4", "#a2d498")) +    # Apply custom fill colors
  scale_color_manual(values = c("#98bdd4", "#a2d498")) +    # Apply custom border colors (if needed)
  theme(plot.title = element_text(size = 30, hjust = 0.5, color = "grey20", face = "bold"),
        axis.text.x = element_text(size = 24, color = "grey30"),
        axis.title.x = element_text(size = 28, color = "grey30"),
        axis.text.y = element_text(size = 28, color = "grey30"),
        axis.title.y = element_text(size = 28, color = "grey30"),
        legend.title = element_text(size = 28, color = "grey30", face = "bold"),
        legend.text = element_text(size = 28, color = "grey30"))+
  labs(title = "Gesamtes Ranking der verschiedenen Hürden (Häufigkeit x Relevanz)", x = "", y = "Ranking (mögliche Spanne: 0-100)", fill = "Ranking", color = "Ranking")   

RankingPlot

ggsave("RankingPlot.svg", RankingPlot, width = 35, height = 15)

EmpraData_MWRanking$Statistic <- factor(EmpraData_MWRanking$Statistic, levels = Reihenfolge)

EmpraData_MWRanking_long <- pivot_longer(EmpraData_MWRanking, c("Emotionale Schwierigkeit", "Zeitliche Relevanz"), names_to = "Ranking", values_to =  "Platzierung")

RankingPlot2 <- ggplot(EmpraData_MWRanking_long, aes(x = Statistic, y = Platzierung, fill = as.factor(Ranking), color = as.factor(Ranking)))+
  geom_bar(stat = "identity", position = position_dodge(width = 0.8), width = 0.85)+
  coord_flip()+
  geom_text(stat= "identity",
            aes(label = Platzierung, group = Ranking), 
            hjust = -0.25,
            position = position_dodge(width = 0.75),
            inherit.aes = TRUE,
            size=6, color = "grey30")+
  theme_minimal()+
  scale_fill_manual(values = c("#98bdd4", "#a2d498")) +    # Apply custom fill colors
  scale_color_manual(values = c("#98bdd4", "#a2d498")) +    # Apply custom border colors (if needed)
  theme(plot.title = element_text(size = 30, hjust = 0.5, color = "grey20", face = "bold"),
        axis.text.x = element_text(size = 24, color = "grey30"),
        axis.title.x = element_text(size = 28, color = "grey30"),
        axis.text.y = element_text(size = 28, color = "grey30"),
        axis.title.y = element_text(size = 28, color = "grey30"),
        legend.title = element_text(size = 28, color = "grey30", face = "bold"),
        legend.text = element_text(size = 28, color = "grey30"))+
  labs(title = "Individuelle Relevanz der verschiedenen Hürden", x = "", y = "Ranking (mögliche Spanne: 0-100)", fill = "Ranking", color = "Ranking")   

RankingPlot2

ggsave("RankingPlot2.svg", RankingPlot2, width = 35, height = 15)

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