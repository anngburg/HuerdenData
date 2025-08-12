library(tidyverse)

qualHürden <- read_csv2("qual_HürdenxCase.csv")
EmpraData <- read_csv("Empra25Data.csv")

EmpraData_sub <- EmpraData %>% select(Case, Behandlungserfahrung_dich)
EmpraData_Lsub <- EmpraData %>% select(Case, Wahrnehmungslatenz, Problemlatenz, Öffnungslatenz, Erkenntnislatenz, Gesamtlatenz)

long_qualHürden <- qualHürden %>% pivot_longer(everything(), names_to = "Hürden", values_to = "Case", values_drop_na = TRUE)

long_qualHürden$Hürden <- as.factor(long_qualHürden$Hürden) 

combined_EmpraData <- left_join(long_qualHürden, EmpraData_sub, join_by(Case))
combinedL_EmpraData <- left_join(long_qualHürden, EmpraData_Lsub, join_by(Case))


reihenfolgeH <- c("Wartezeit/ Therapeut finden", "Eingestehen/ Erkennen der Erkrankung/ dass man Hilfe benötigt", "Scham/ Angst", "Stigmatisierung (von Gesellschaft, Familie)", "Depressive Symptome", "Unzureichende Unterstützung durch Haus-/ Fachärzt:innen",  
                  "Fehlendes Wissen & Informationen", "Sorgen um die berufliche Zukunft", "Sorge jemandem den Therapieplatz 'wegzunehmen'", "Kein Vertrauen in die Art der Hilfe", "Keine Hürden", "Sonstiges")
reihenfolgeH <- rev(reihenfolgeH)
long_qualHürden$Hürden <- factor(long_qualHürden$Hürden, levels = reihenfolgeH)
combined_EmpraData$Hürden <- factor(combined_EmpraData$Hürden, levels = reihenfolgeH)
combinedL_EmpraData$Hürden <- factor(combinedL_EmpraData$Hürden, levels = reihenfolgeH)

####### Hürden Plot - basic #######
HürdenPlot <- ggplot(long_qualHürden, aes(x = Hürden))+
  geom_bar(color = "#a1d3ed", fill = "#a1d3ed")+
  geom_text(stat='count', aes(label=..count..), hjust = -0.5, size=8.5, color = "grey30")+
  coord_flip()+
  theme_minimal()+
  theme(plot.title = element_text(size = 34, hjust = 0.5, color = "grey20", face = "bold"),
        axis.text.x = element_text(size = 30, color = "grey30"),
        axis.text.y = element_text(size = 30, color = "grey30"),
        axis.title.x = element_text(size = 30, color = "grey30"))+
  labs(title = "Offene Benennung der erlebten Hürden", x = "", y = "Absolute Häufigkeit")
HürdenPlot

ggsave("HürdenPlot.svg", HürdenPlot, width = 30, height = 13)

######## Hürden Plot - grouped ########

HürdenPlot_grouped <- ggplot(combined_EmpraData, aes(x = Hürden, group = Behandlungserfahrung_dich, fill = as.factor(Behandlungserfahrung_dich)))+
  geom_bar(position = "stack")+
  #geom_text(stat='count', aes(label=..count..), hjust = -0.5, size=4.5, color = "grey30")+
  scale_fill_discrete(labels=c("1" = "Kontakt aufgenommen\nzu Hilfsangeboten", "2" = "keine Unterstützung\naufgesucht")) + 
  coord_flip()+
  theme_minimal()+
  theme(plot.title = element_text(size = 34, hjust = 0.5, color = "grey20", face = "bold"),
        axis.text.x = element_text(size = 30, color = "grey30"),
        axis.text.y = element_text(size = 30, color = "grey30"),
        axis.title.x = element_text(size = 30, color = "grey30"),
        axis.title.y = element_text(size = 30, color = "grey30"),
        legend.title =element_text(size = 28, color = "grey30", face = "bold"),
        legend.key.spacing.y = unit(10, "pt"),
        legend.text = element_text(size = 28, color = "grey30")
  )+
  labs(title = "Offene Benennung der erlebten Hürden", x = "", y = "Absolute Häufigkeit", fill = "Kontaktaufnahme")

HürdenPlot_grouped

ggsave("HürdenPlot_grouped.svg", HürdenPlot, width = 30, height = 13)


