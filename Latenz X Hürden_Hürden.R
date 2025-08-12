library(tidyverse)
library(xlsx)
library(summarytools)

EmpraData <- read_csv("Empra25Data.csv")

EmpraData <- EmpraData %>% mutate(Hürden_Anzahl = ifelse(Hürden_Anzahl > 0, Hürden_Anzahl, 0))

EmpraData_LZ <- EmpraData %>% select(Case, Wahrnehmungslatenz, Problemlatenz, Öffnungslatenz, Erkenntnislatenz, Gesamtlatenz)

######## Qualitative Hürden ########
qualHürden <- read_csv2("qual_HürdenxCase.csv")

long_qualHürden <- qualHürden %>% pivot_longer(everything(), names_to = "Hürden", values_to = "Case", values_drop_na = TRUE)

long_qualHürden$Hürden <- as.factor(long_qualHürden$Hürden) 

combined_qualLatenz <- left_join(long_qualHürden, EmpraData_LZ, join_by(Case))

WZ_sub <- combined_qualLatenz %>% filter(Hürden == "Wartezeit/ Therapeut finden")
    descr(WZ_sub$Wahrnehmungslatenz)
    descr(WZ_sub$Problemlatenz)
    descr(WZ_sub$Öffnungslatenz)
    descr(WZ_sub$Erkenntnislatenz)
    descr(WZ_sub$Gesamtlatenz)

Eing_sub <- combined_qualLatenz %>% filter(Hürden == "Eingestehen/ Erkennen der Erkrankung/ dass man Hilfe benötigt")
    descr(Eing_sub$Wahrnehmungslatenz)
    descr(Eing_sub$Problemlatenz)
    descr(Eing_sub$Öffnungslatenz)
    descr(Eing_sub$Erkenntnislatenz)
    descr(Eing_sub$Gesamtlatenz)

Scham_sub <- combined_qualLatenz %>% filter(Hürden == "Scham/ Angst")
    descr(Scham_sub$Wahrnehmungslatenz)
    descr(Scham_sub$Problemlatenz)
    descr(Scham_sub$Öffnungslatenz)
    descr(Scham_sub$Erkenntnislatenz)
    descr(Scham_sub$Gesamtlatenz)

Stigma_sub <- combined_qualLatenz %>% filter(Hürden == "Stigmatisierung (von Gesellschaft, Familie)")
    descr(Stigma_sub$Wahrnehmungslatenz)
    descr(Stigma_sub$Problemlatenz)
    descr(Stigma_sub$Öffnungslatenz)
    descr(Stigma_sub$Erkenntnislatenz)
    descr(Stigma_sub$Gesamtlatenz)

Depr_sub <- combined_qualLatenz %>% filter(Hürden == "Depressive Symptome")
    descr(Depr_sub$Wahrnehmungslatenz)
    descr(Depr_sub$Problemlatenz)
    descr(Depr_sub$Öffnungslatenz)
    descr(Depr_sub$Erkenntnislatenz)
    descr(Depr_sub$Gesamtlatenz)

Ärzte_sub <- combined_qualLatenz %>% filter(Hürden == "Unzureichende Unterstützung durch Haus-/ Fachärzt:innen")
    descr(Ärzte_sub$Wahrnehmungslatenz)
    descr(Ärzte_sub$Problemlatenz)
    descr(Ärzte_sub$Öffnungslatenz)
    descr(Ärzte_sub$Erkenntnislatenz)
    descr(Ärzte_sub$Gesamtlatenz)

Wissen_sub <- combined_qualLatenz %>% filter(Hürden == "Fehlendes Wissen & Informationen")
    descr(Wissen_sub$Wahrnehmungslatenz)
    descr(Wissen_sub$Problemlatenz)
    descr(Wissen_sub$Öffnungslatenz)
    descr(Wissen_sub$Erkenntnislatenz)
    descr(Wissen_sub$Gesamtlatenz)

Beruf_sub <- combined_qualLatenz %>% filter(Hürden == "Sorgen um die berufliche Zukunft")
    descr(Beruf_sub$Wahrnehmungslatenz)
    descr(Beruf_sub$Problemlatenz)
    descr(Beruf_sub$Öffnungslatenz)
    descr(Beruf_sub$Erkenntnislatenz)
    descr(Beruf_sub$Gesamtlatenz)

wegn_sub <- combined_qualLatenz %>% filter(Hürden == "Sorge jemandem den Therapieplatz 'wegzunehmen'")
    descr(wegn_sub$Wahrnehmungslatenz)
    descr(wegn_sub$Problemlatenz)
    descr(wegn_sub$Öffnungslatenz)
    descr(wegn_sub$Erkenntnislatenz)
    descr(wegn_sub$Gesamtlatenz)

Vertr_sub <- combined_qualLatenz %>% filter(Hürden == "Kein Vertrauen in die Art der Hilfe")
    descr(Vertr_sub$Wahrnehmungslatenz)
    descr(Vertr_sub$Problemlatenz)
    descr(Vertr_sub$Öffnungslatenz)
    descr(Vertr_sub$Erkenntnislatenz)
    descr(Vertr_sub$Gesamtlatenz)

keine_sub <- combined_qualLatenz %>% filter(Hürden == "Keine Hürden")
    descr(keine_sub$Wahrnehmungslatenz)
    descr(keine_sub$Problemlatenz)
    descr(keine_sub$Öffnungslatenz)
    descr(keine_sub$Erkenntnislatenz)
    descr(keine_sub$Gesamtlatenz)

sonst_sub <- combined_qualLatenz %>% filter(Hürden == "Sonstiges")
    descr(sonst_sub$Wahrnehmungslatenz)
    descr(sonst_sub$Problemlatenz)
    descr(sonst_sub$Öffnungslatenz)
    descr(sonst_sub$Erkenntnislatenz)
    descr(sonst_sub$Gesamtlatenz)

####### Quantitative Hürden ########

EmpraData_LZMC <- EmpraData %>% select(Case, Hürden_Anzahl, Wahrnehmungslatenz, Problemlatenz, Öffnungslatenz, Erkenntnislatenz, Gesamtlatenz)
    
long_EmpraData_LZMC <- EmpraData_LZMC %>% pivot_longer(cols = c("Wahrnehmungslatenz", "Problemlatenz", "Öffnungslatenz", 
                                                                "Erkenntnislatenz", "Gesamtlatenz"
                                                      ), names_to = "Latenz_Name", values_to = "Latenz_Wert") 
    
    
LZfacetPlot <- ggplot(long_EmpraData_LZMC, aes(x=as.factor(Kontakt), y=Value, color = as.factor(Kontakt), fill = as.factor(Kontakt)))+
      geom_point(alpha = 0.2, size = 2)+
      facet_wrap(~ Variable, ncol=4, scales="free_y") + # Create a grid with three columns
      labs(title="Vergleich der erhobenen Konstrukte zwischen den beiden Gruppen",
           x="",
           y="Skalenwert", 
           color = "Gruppenzugehörigkeit",
           fill = "Gruppenzugehörigkeit")+
      scale_color_discrete(labels=c("1" = "Kontakt aufgenommen\nzu Hilfsangeboten", "2" = "keine Unterstützung\naufgesucht")) + 
      scale_fill_discrete(labels=c("1" = "Kontakt aufgenommen\nzu Hilfsangeboten", "2" = "keine Unterstützung\naufgesucht")) +
      theme_light()+
      theme(axis.text.x=element_blank(),
            panel.spacing=unit(1, "lines"),
            plot.title = element_text(size = 34, hjust = 0.5, color = "grey20", face = "bold"),
            axis.text.y = element_text(size = 24, color = "grey40"),
            axis.title.y = element_text(size = 30, color = "grey40"),
            legend.title =element_text(size = 28, color = "grey40", face = "bold"),
            legend.text = element_text(size = 28, color = "grey40"),
            legend.position = "inside",
            legend.position.inside = c(.8,.15),
            legend.key.spacing.y = unit(10, "pt"),
            strip.text = element_text(size = 24))
    


MCxLatenz <- EmpraData %>%
  gather(key = "Hürde", value = "Ausgewählt", c(Hürden_alleineSchaffen:Hürden_Antriebslos, Hürden_DruckBeruf:Hürden_negErwartungen, Hürden_Scham:Hürden_Wartezeiten)) %>% 
  filter(Ausgewählt == 2) %>% 
  group_by(Hürde) %>% 
  summarise(WL = str_c(round(mean(Wahrnehmungslatenz, na.rm = TRUE), 2), " (", median(Wahrnehmungslatenz, na.rm = TRUE), "; ", sum(!is.na(Wahrnehmungslatenz)), ")"), 
            PL = str_c(round(mean(Problemlatenz, na.rm = TRUE), 2)     , " (", median(Problemlatenz, na.rm = TRUE)     , "; ", sum(!is.na(Problemlatenz)), ")"), 
            ÖL = str_c(round(mean(Öffnungslatenz, na.rm = TRUE), 2)    , " (", median(Öffnungslatenz, na.rm = TRUE)    , "; ", sum(!is.na(Öffnungslatenz)), ")"), 
            EL = str_c(round(mean(Erkenntnislatenz, na.rm = TRUE), 2)  , " (", median(Erkenntnislatenz, na.rm = TRUE)  , "; ", sum(!is.na(Erkenntnislatenz)), ")"), 
            GL = str_c(round(mean(Gesamtlatenz, na.rm = TRUE), 2)      , " (", median(Gesamtlatenz, na.rm = TRUE)      , "; ", sum(!is.na(Gesamtlatenz)), ")")
            ) 

write.xlsx(MCxLatenz, "MC x Latenz_Tabelle.xlsx")

keine_MC <- EmpraData %>% filter(Hürden_Anzahl < 1)
descr(keine_MC$Wahrnehmungslatenz)
descr(keine_MC$Problemlatenz)
descr(keine_MC$Öffnungslatenz)
descr(keine_MC$Erkenntnislatenz)
descr(keine_MC$Gesamtlatenz)