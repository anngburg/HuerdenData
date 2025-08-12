library(tidyverse)
<<<<<<< HEAD
=======
install.packages("svglite")
>>>>>>> afb29043c76004e66fea365d16eaea2c6d5409c3

EmpraData <- read_csv("Empra25Data.csv")

EmpraData_MC <- EmpraData %>% select(Case,
<<<<<<< HEAD
=======
                                     Hürden_Anzahl,
>>>>>>> afb29043c76004e66fea365d16eaea2c6d5409c3
                                     Hürden_alleineSchaffen, 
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
<<<<<<< HEAD
  mutate(across(where(is.numeric), ~ . - 1)) 

EmpraData_MC[EmpraData_MC == 0] <- NA
EmpraData_MC_long <- pivot_longer(EmpraData_MC, starts_with("Hürden"), names_to = "Hürden", values_to = "Anzahl", values_drop_na = TRUE)

HürdenPlotMC <- ggplot(EmpraData_MC_long, aes(x = Hürden))+
  geom_bar(color = "#a1d3ed", fill = "#a1d3ed")+
=======
                              mutate(
                                     Hürden_Anzahl = ifelse(Hürden_Anzahl > 0, NA_real_, 2),
                                     across(where(is.numeric) & !any_of("Case"), ~ . - 1)
                        ) %>% rename(
    `Keine Hürden`                                                = Hürden_Anzahl,
    `Überzeugung, es allein zu schaffen`                          = Hürden_alleineSchaffen,
    `Keine Zeit aufgrund von Verpflichtungen`                     = Hürden_keineZeit,
    `Antriebslosigkeit`                                           = Hürden_Antriebslos,
    `Angst vor möglichen Konsequenzen`                            = Hürden_AngstKonsequenz,
    `Fehlendes Vertrauen in Bezugspersonen`                       = Hürden_keinVertrauen,
    `Finanzielle Barrieren`                                       = Hürden_finanzielleBarrieren,
    `Druck, nicht ausfallen zu können (privat)`                   = Hürden_DruckPrivat,
    `Druck, nicht ausfallen zu können (beruflich)`                = Hürden_DruckBeruf,
    `Alkohol- und/oder Drogenmissbrauch`                          = Hürden_Substanzkonsum,
    `Geringes Selbstwertgefühl`                                   = Hürden_geringerSelbstwert,
    `Fehlende Unterstützung im sozialen Umfeld`                   = Hürden_keineUnterstützung,
    `Stigmatisierung im sozialen Umfeld`                          = Hürden_StigmaUmfeld,
    `Negative Erfahrungen mit dem Gesundheitssystem`              = Hürden_negErfahrungen,
    `Negative Erwartungen gegenüber dem Gesundheitssystem`        = Hürden_negErwartungen,
    `Unwissenheit über Anlaufstellen/ Behandlungsmöglichkeiten`   = Hürden_Unwissenheit,
    `Lange Wartezeiten für Therapieplätze`                        = Hürden_Wartezeiten,
    `Mangelndes Problembewusstsein`                               = Hürden_keinProblembewusstsein,
    `Mangelndes Verständnis, was bei mir los ist`                 = Hürden_keinVerständnis,
    `Scham, Hilfe zu benötigen`                                   = Hürden_Scham,
    `Traditionelle Geschlechterrollen`                            = Hürden_TradGeschlechterrolle
     )

EmpraData_MC[EmpraData_MC == 0] <- NA

EmpraData_MC_long <- pivot_longer(EmpraData_MC, -(Case), names_to = "Hürden", values_to = "Anzahl", values_drop_na = TRUE)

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
                 "Alkohol- und/oder Drogenmissbrauch",
                 "Keine Hürden")

Reihenfolge <- rev(Reihenfolge)
EmpraData_MC_long$Hürden <- factor(EmpraData_MC_long$Hürden, levels = Reihenfolge)

Kontakt <- EmpraData %>% select(Case, Behandlungserfahrung_dich)

EmpraData_MC_long_added <- left_join(EmpraData_MC_long, Kontakt, join_by(Case))

HürdenPlotMC_abs <- ggplot(EmpraData_MC_long, aes(x = Hürden))+
  geom_bar(width = 0.8, color = "#a1d3ed", fill = "#a1d3ed")+
>>>>>>> afb29043c76004e66fea365d16eaea2c6d5409c3
  geom_text(stat='count', aes(label=..count..), hjust = -0.5, size=8.5, color = "grey30")+
  coord_flip()+
  theme_minimal()+
  theme(plot.title = element_text(size = 34, hjust = 0.5, color = "grey20", face = "bold"),
        axis.text.x = element_text(size = 30, color = "grey30"),
        axis.text.y = element_text(size = 30, color = "grey30"),
        axis.title.x = element_text(size = 30, color = "grey30"))+
  labs(title = "Multiple Choice Abfrage der erlebten Hürden", x = "", y = "Absolute Häufigkeit")

<<<<<<< HEAD
HürdenPlotMC

ggsave("HürdenPlotMC.svg", HürdenPlotMC, width = 30, height = 13)
=======
ggsave("HürdenPlotMC_abs.svg", HürdenPlotMC_abs, width = 30, height = 18)

HürdenPlotMC_rel <- ggplot(EmpraData_MC_long, aes(x = Hürden))+
  geom_bar(width = 0.8, color = "#a1d3ed", fill = "#a1d3ed")+
  geom_text(stat='count', aes(label=paste0(round((..count.. / 178) * 100, 1), "%")), hjust = 1.1, size=8, color = "white")+
  geom_text(stat='count', aes(label=..count..), hjust = -0.25, size=9, color = "grey30")+
  coord_flip()+
  theme_minimal()+
  theme(plot.title = element_text(size = 34, hjust = 0.5, color = "grey20", face = "bold"),
        axis.text.x = element_text(size = 30, color = "grey30"),
        axis.text.y = element_text(size = 30, color = "grey30"),
        axis.title.x = element_text(size = 30, color = "grey30"),
        legend.title =element_text(size = 28, color = "grey30", face = "bold"),
          legend.key.spacing.y = unit(10, "pt"),
          legend.text = element_text(size = 28, color = "grey30"))+
  labs(title = "Multiple Choice Abfrage der erlebten Hürden", x = "", y = "Absolute Häufigkeit")

ggsave("HürdenPlotMC_rel.svg", HürdenPlotMC_rel, width = 35, height = 18)

HürdenPlotMC_Kontakt <- ggplot(EmpraData_MC_long_added, aes(x = Hürden, fill = as.factor(Behandlungserfahrung_dich)))+
  geom_bar(width = 0.8)+
  #geom_text(stat='count', aes(label=paste0(round((..count.. / 178) * 100, 1), "%")), hjust = 1.1, size=8, color = "white")+
  #geom_text(stat='count', aes(label=..count..), hjust = -0.25, size=9, color = "grey30")+
  coord_flip()+
  scale_fill_discrete(labels=c("1" = "Kontakt aufgenommen\nzu Hilfsangeboten", "2" = "keine Unterstützung\naufgesucht")) +
  theme_minimal()+
  theme(plot.title = element_text(size = 34, hjust = 0.5, color = "grey20", face = "bold"),
        axis.text.x = element_text(size = 30, color = "grey30"),
        axis.text.y = element_text(size = 30, color = "grey30"),
        axis.title.x = element_text(size = 30, color = "grey30"),
        legend.title =element_text(size = 30, color = "grey30", face = "bold"),
        legend.key.spacing.y = unit(10, "pt"),
        legend.text = element_text(size = 30, color = "grey30"))+
  labs(title = "Multiple Choice Abfrage der erlebten Hürden", x = "", y = "Absolute Häufigkeit", fill = "Gruppenzugehörigkeit")

ggsave("HürdenPlotMC_Kontakt.svg", HürdenPlotMC_Kontakt, width = 35, height = 18)
>>>>>>> afb29043c76004e66fea365d16eaea2c6d5409c3
