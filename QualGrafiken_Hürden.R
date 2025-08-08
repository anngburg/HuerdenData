library(tidyverse)

qualHürden <- read_csv2("qual_HürdenxCase.csv")

long_qualHürden <- qualHürden %>% pivot_longer(everything(), names_to = "Hürden", values_to = "Anzahl", values_drop_na = TRUE)

long_qualHürden$Hürden <- as.factor(long_qualHürden$Hürden) 

reihenfolgeH <- c("Wartezeit/ Therapeut finden", "Eingestehen/ Erkennen der Erkrankung/ dass man Hilfe benötigt", "Scham/ Angst", "Stigmatisierung (von Gesellschaft, Familie)", "Depressive Symptome", "Unzureichende Unterstützung durch Haus-/ Fachärzt:innen",  
                  "Fehlendes Wissen & Informationen", "Sorgen um die berufliche Zukunft", "Sorge jemandem den Therapieplatz 'wegzunehmen'", "Kein Vertrauen in die Art der Hilfe", "Keine Hürden", "Sonstiges")
reihenfolgeH <- rev(reihenfolgeH)
long_qualHürden$Hürden <- factor(long_qualHürden$Hürden, levels = reihenfolgeH)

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

