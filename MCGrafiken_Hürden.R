library(tidyverse)

EmpraData <- read_csv("Empra25Data.csv")

EmpraData_MC <- EmpraData %>% select(Case,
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
  mutate(across(where(is.numeric), ~ . - 1)) 

EmpraData_MC[EmpraData_MC == 0] <- NA
EmpraData_MC_long <- pivot_longer(EmpraData_MC, starts_with("Hürden"), names_to = "Hürden", values_to = "Anzahl", values_drop_na = TRUE)

HürdenPlotMC <- ggplot(EmpraData_MC_long, aes(x = Hürden))+
  geom_bar(color = "#a1d3ed", fill = "#a1d3ed")+
  geom_text(stat='count', aes(label=..count..), hjust = -0.5, size=8.5, color = "grey30")+
  coord_flip()+
  theme_minimal()+
  theme(plot.title = element_text(size = 34, hjust = 0.5, color = "grey20", face = "bold"),
        axis.text.x = element_text(size = 30, color = "grey30"),
        axis.text.y = element_text(size = 30, color = "grey30"),
        axis.title.x = element_text(size = 30, color = "grey30"))+
  labs(title = "Multiple Choice Abfrage der erlebten Hürden", x = "", y = "Absolute Häufigkeit")

HürdenPlotMC

ggsave("HürdenPlotMC.svg", HürdenPlotMC, width = 30, height = 13)
