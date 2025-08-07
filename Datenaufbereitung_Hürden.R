library(tidyverse)
library(xlsx)

EmpraData <- read_csv("data_EmpraHuerden25_2025.csv")

EmpraData_clean <- EmpraData %>% rename(
                                  SD_Alter = SD02_01,
                                  SD_Bildung = SD03,
                                  SD_Bildung_anderes = SD03_09,
                                  SD_Tätigkeit = SD04,
                                  SD_Tätigkeit_anderes = SD04_09,
                                  SD_Berufsfeld = SD05,
                                  SD_Berufsfeld_anderes = SD05_08,
                                  SD_Beziehung = SD06,
                                  SD_Beziehung_anderes = SD06_06,
                                  SD_Kinder = SD07,
                                  SD_Wohnsituation = SD08,
                                  SD_Wohnsituation_anderes = SD08_06,
                                  
                                  Bearbeitungszeit = TIME_SUM,
                                  Case = CASE,
                                  
                                  PHQ2_01 = DP01_01, #Depressivität 
                                  PHQ2_02 = DP01_02, 
                                  PHQ2_Zeitraum = DP03_01,
                                  ProzEinschränkung = DP04,
                                  VergleichAndere = DP05_01,
                                  Offenbarung_dich = DP24,
                                  Offenbarung_offen = DP24_02,
                                  
                                  Datenschutz = DS01, #Einschlusskriterien
                                  Volljährigkeit = DS02,
                                  Geschlecht = EK04,
                                  
                                  psychHilfe = EK01, #Fragen zum Stand der Kontaktaufnahme/Behandlung
                                  psychHilfe_anderes = EK01_06,
                                  
                                  Diagnose = EK09, #Fragen zum Vorliegen einer Diagnose (NB = Daten aus Nachbefragung)
                                  Diagnose_anderes = EK09_07,
                                  
                                  Umfeld_Tabu = DP09_01,
                                  Umfeld_Vorurteile_Kranke = DP09_02,
                                  Umfeld_Vorurteile_Therapie = DP09_03,
                                  Umfeld_Erkrankte = DP08,
                                  Umfeld_Erkrankte_nein = DP08_01,
                                  Umfeld_Erkrankte_entf = DP08_02,
                                  Umfeld_Erkrankte_nah = DP08_03,
                                  Umfeld_Erkrankte_unsicher = DP08_04,
                                  
                                  SCS_01 = SV01_01, #Soziale Verbundenheit/Social Connectedness Scale
                                  SCS_02 = SV01_02,
                                  SCS_03 = SV01_03,
                                  SCS_04 = SV01_04,
                                  SCS_05 = SV01_05,
                                  SCS_06 = SV01_06,
                                  SCS_07 = SV01_07,
                                  SCS_08 = SV01_08,
                                  SCS_09 = SV01_09,
                                  SCS_10 = SV01_10,
                                  SCS_11 = SV01_11,
                                  SCS_12 = SV01_12,
                                  SCS_13 = SV01_13,
                                  SCS_14 = SV01_14,
                                  SCS_15 = SV01_15,
                                  SCS_16 = SV01_16,
                                  SCS_17 = SV01_17,
                                  SCS_18 = SV01_18,
                                  SCS_19 = SV01_19,
                                  SCS_20 = SV01_20,
                                
                                  MHSAS_01 = AS02_01, #Akzeptanz von/Einstellung ggü. Psychotherapie
                                  MHSAS_02 = AS02_02,
                                  MHSAS_03 = AS02_03,
                                  MHSAS_04 = AS02_04,
                                  MHSAS_05 = AS02_05,
                                  MHSAS_06 = AS02_06,
                                  MHSAS_07 = AS02_07,
                                  MHSAS_08 = AS02_08,
                                  MHSAS_09 = AS02_09,
                                  
                                  DepSter_Lit_01 = GK04_01, #Depression Literacy
                                  DepSter_Lit_02 = GK04_02,
                                  DepSter_Lit_03 = GK04_03,
                                  DepSter_Lit_04 = GK04_04,
                                  DepSter_Lit_05 = GK04_05,
                                  #DepSter_Lit_06 = GK04_06, Item ausgelassen 
                                  
                                  DepSter_Mis_01 = GK04_06, #Depression Misconceptions
                                  DepSter_Mis_02 = GK04_07,
                                  DepSter_Mis_03 = GK04_08,
                                  DepSter_Mis_04 = GK04_09,
                                  DepSter_Mis_05 = GK04_10,
                                  DepSter_Mis_06 = GK04_11,
                                  DepSter_Mis_07 = GK04_12,
                                  DepSter_Mis_08 = GK04_13,
                                  
                                  HLS_01 = GK07_01, #HLS-EU-Q16 Allgemeine Gesundheitskompetenz
                                  HLS_02 = GK07_02,
                                  HLS_03 = GK07_03,
                                  HLS_04 = GK07_04,
                                  HLS_05 = GK07_05,
                                  HLS_06 = GK07_06,
                                  HLS_07 = GK07_07,
                                  HLS_08 = GK07_08,
                                  HLS_09 = GK07_09,
                                  HLS_10 = GK07_10,
                                  HLS_11 = GK07_11,
                                  HLS_12 = GK07_12,
                                  HLS_13 = GK07_13,
                                  HLS_14 = GK07_14,
                                  HLS_15 = GK07_15,
                                  HLS_16 = GK07_16,
  
                                  CMNI_01 = AS01_01, #Fragebogen zur maskulinen Rollenkonformität
                                  CMNI_02 = AS01_02,
                                  CMNI_03 = AS01_03,
                                  CMNI_04 = AS01_04,
                                  CMNI_05 = AS01_05,
                                  CMNI_06 = AS01_06,
                                  CMNI_07 = AS01_07,
                                  CMNI_08 = AS01_08,
                                  CMNI_09 = AS01_09,
                                  CMNI_10 = AS01_10,
                                  CMNI_11 = AS01_11,
                                  CMNI_12 = AS01_12,
                                  CMNI_13 = AS01_13,
                                  CMNI_14 = AS01_14,
                                  CMNI_15 = AS01_15,
                                  CMNI_16 = AS01_16,
                                  CMNI_17 = AS01_17,
                                  CMNI_18 = AS01_18,
                                  CMNI_19 = AS01_19,
                                  CMNI_20 = AS01_20,
                                  CMNI_21 = AS01_21,
                                  CMNI_22 = AS01_22,
                                  CMNI_23 = AS01_23,
                                  CMNI_24 = AS01_24,
                                  CMNI_25 = AS01_25,
                                  CMNI_26 = AS01_26,
                                  CMNI_27 = AS01_27,
                                  CMNI_28 = AS01_28,
                                  CMNI_29 = AS01_29,
                                  CMNI_30 = AS01_30,
  
                                  Hürden_offen = HU01_01, #allgemeine Hürdenabfragen
                                  Hürden_Anzahl = HU02,
  
                                  Hürden_alleineSchaffen = HU02_01, #Hürden Variablen in der ersten "einfachen" MC-Auswahl
                                  Hürden_keineZeit = HU02_02,
                                  Hürden_Antriebslos = HU02_03,
                                  Hürden_AngstKonsequenz = HU02_04,
                                  Hürden_keinVertrauen = HU02_05,
                                  Hürden_finanzielleBarrieren = HU02_06,
                                  Hürden_DruckPrivat = HU02_07,
                                  Hürden_DruckBeruf = HU02_08,
                                  Hürden_Substanzkonsum = HU02_09,
                                  Hürden_geringerSelbstwert = HU02_10,
                                  Hürden_keineUnterstützung = HU02_11,
                                  Hürden_StigmaUmfeld = HU02_12,
                                  Hürden_negErfahrungen = HU02_13,
                                  Hürden_negErwartungen = HU02_14,
                                  Hürden_Unwissenheit = HU02_15,
                                  Hürden_Wartezeiten = HU02_16,
                                  Hürden_keinProblembewusstsein = HU02_17,
                                  Hürden_keinVerständnis = HU02_18,
                                  Hürden_Scham = HU02_19,
                                  Hürden_TradGeschlechterrolle = HU02_20,
  
                                  HüRang_Schwierig_alleineSchaffen = HU03_01, #Rankingposition der einzelnen Hürden hinsichtlich der Schwierigkeit
                                  HüRang_Schwierig_keineZeit = HU03_02,
                                  HüRang_Schwierig_Antriebslos = HU03_03,
                                  HüRang_Schwierig_AngstKonsequenz = HU03_04,
                                  HüRang_Schwierig_keinVertrauen = HU03_05,
                                  HüRang_Schwierig_finanzielleBarrieren = HU03_06,
                                  HüRang_Schwierig_DruckPrivat = HU03_07,
                                  HüRang_Schwierig_DruckBeruf = HU03_08,
                                  HüRang_Schwierig_Substanzkonsum = HU03_09,
                                  HüRang_Schwierig_geringerSelbstwert = HU03_10,
                                  HüRang_Schwierig_keineUnterstützung = HU03_11,
                                  HüRang_Schwierig_StigmaUmfeld = HU03_12,
                                  HüRang_Schwierig_negErfahrungen = HU03_13,
                                  HüRang_Schwierig_negErwartungen = HU03_14,
                                  HüRang_Schwierig_Unwissenheit = HU03_15,
                                  HüRang_Schwierig_Wartezeiten = HU03_16,
                                  HüRang_Schwierig_keinProblembewusstsein = HU03_17,
                                  HüRang_Schwierig_keinVerständnis = HU03_18,
                                  HüRang_Schwierig_Scham = HU03_19,
                                  HüRang_Schwierig_TradGeschelchterrolle = HU03_20,
                                  
                                  HüRang_Zeit_alleineSchaffen = HU04_01, #Rankingposition der einzelnen Hürden hinsichtlich der Schwierigkeit
                                  HüRang_Zeit_keineZeit = HU04_02,
                                  HüRang_Zeit_Antriebslos = HU04_03,
                                  HüRang_Zeit_AngstKonsequenz = HU04_04,
                                  HüRang_Zeit_keinVertrauen = HU04_05,
                                  HüRang_Zeit_finanzielleBarrieren = HU04_06,
                                  HüRang_Zeit_DruckPrivat = HU04_07,
                                  HüRang_Zeit_DruckBeruf = HU04_08,
                                  HüRang_Zeit_Substanzkonsum = HU04_09,
                                  HüRang_Zeit_geringerSelbstwert = HU04_10,
                                  HüRang_Zeit_keineUnterstützung = HU04_11,
                                  HüRang_Zeit_StigmaUmfeld = HU04_12,
                                  HüRang_Zeit_negErfahrungen = HU04_13,
                                  HüRang_Zeit_negErwartungen = HU04_14,
                                  HüRang_Zeit_Unwissenheit = HU04_15,
                                  HüRang_Zeit_Wartezeiten = HU04_16,
                                  HüRang_Zeit_keinProblembewusstsein = HU04_17,
                                  HüRang_Zeit_keinVerständnis = HU04_18,
                                  HüRang_Zeit_Scham = HU04_19,
                                  HüRang_Zeit_TradGeschelchterrolle = HU04_20,
                                  
                                  Erkenntnis = LZ02,
                                  Erkenntnis_anderes = LZ02_04,
                                  Erstkontakt = LZ03, 
                                  Erstkontakt_anderes = LZ03_04,
                                  PrivÖffnen = LZ09,
                                  PrivÖffnen_anderes = LZ09_05,
                                  
                                  Wahrnehmungslatenz_oK = LZ22_01,
                                  Problemlatenz_oK = LZ23_01,
                                  Öffnungslatenz_oK = LZ17_01,
                                  
                                  retr_Wahrnehmungslatenz_mK = LZ15_01,
                                  retr_Problemlatenz_mK = LZ16_01,
                                  retr_Öffnungslatenz_mK = LZ10_01,
                                  retr_Erkenntnislatenz_mK = LZ04_01,
                                  Gesamtlatenz_mK = LZ05_01
                                  
                                  ) %>% select(-TIME_RSI, -MISSREL, -MISSING, -MAXPAGE, -LASTPAGE, -Q_VIEWER, -FINISHED, -STATUS, 
                                               -LASTDATA, -MAILSENT, -TIME001, -TIME002, -TIME003, -TIME004, -TIME005, -TIME006, 
                                               -TIME007, -TIME008, -TIME009, -TIME010, -TIME011, -TIME012, -TIME013, -TIME014, -TIME015, 
                                               -TIME016, -TIME017, -TIME018, -SERIAL, -REF, -QUESTNNR, -MODE, -STARTED,
                                               -IV01_01, -IV02_01, -IV03_01, -IV04_01) 

EmpraData_recoded <- EmpraData_clean %>% select(order(colnames(.))) %>% 
                                         mutate(
                                         across(PHQ2_01:PHQ2_02, ~ . - 1), #PHQ-2 auf 0-3 umcodieren
         
                                         MHSAS_02 = 8 - MHSAS_02, #inverse Items umcodieren  
                                         MHSAS_05 = 8 - MHSAS_05,  
                                         MHSAS_06 = 8 - MHSAS_06,  
                                         MHSAS_08 = 8 - MHSAS_08,  
                                         MHSAS_09 = 8 - MHSAS_09,
                                         
                                         SCS_03 = 7 - SCS_03,
                                         SCS_06 = 7 - SCS_06,
                                         SCS_07 = 7 - SCS_07,
                                         SCS_09 = 7 - SCS_09,
                                         SCS_11 = 7 - SCS_11,
                                         SCS_13 = 7 - SCS_13,
                                         SCS_15 = 7 - SCS_15,
                                         SCS_17 = 7 - SCS_17,
                                         SCS_18 = 7 - SCS_18,
                                         SCS_20 = 7 - SCS_20,
                                         
                                         across(HLS_01:HLS_16, ~ifelse(. %in% c(1, 2), 0, ifelse(. %in% c(3, 4), 1, NA))),
         
                                         across(CMNI_01:CMNI_03, ~ 7 - .), #Emotional Control umcodieren
                                         across(c(CMNI_10, CMNI_12), ~ 7 - .), #Zwei der Gewalt Items umcodieren
                                         across(CMNI_16:CMNI_18, ~ 7 - .), #Status umcodieren
                                         CMNI_26 = 7 - CMNI_26, #Ein Self Reliance Item umcodieren
         
                                         ProzEinschränkung = (ProzEinschränkung - 1)*10, #von 1-11 auf 0-10 recodieren (quasi stellevrtretend für 0-100%)
         
                                         VergleichAndere = 9 - VergleichAndere, #recodieren sodass Hohe Ausprägung = Schlechter Zustand
                                         
                                         Behandlungserfahrung_dich = case_when(psychHilfe %in% c(1, 2, 3, 4) ~ 1, #1 = hat Hilfe aufgesucht
                                                                              psychHilfe %in% c(5, 6) ~ 2,), #2 = hat keinerlei Hilfe aufgesucht
                                         
                                         Beziehung_dich = case_when(SD_Beziehung %in% c(1, 4, 5, 6) ~ 1, #1 = keine Partnerschaft
                                                                   SD_Beziehung %in% c(2, 3) ~ 2), #2 = feste Partnerschaft
                                         
                                         Bearbeitungszeite = Bearbeitungszeit/60) 
                                         
#interim <- EmpraData_recoded %>% select(retr_Erkenntnislatenz_mK, retr_Öffnungslatenz_mK, retr_Problemlatenz_mK, retr_Wahrnehmungslatenz_mK, 
#Problemlatenz_oK, Wahrnehmungslatenz_oK, Öffnungslatenz_oK, Gesamtlatenz_mK) %>%  filter(is.na(suppressWarnings(
#as.numeric(Gesamtlatenz_mK)))) 

#interim <- EmpraData_recoded %>% select(Case, retr_Erkenntnislatenz_mK) %>%  filter(is.na(suppressWarnings(as.numeric(retr_Erkenntnislatenz_mK)))) 

EmpraData_recoded <- EmpraData_recoded %>% mutate(retr_Problemlatenz_mK = iconv(retr_Problemlatenz_mK, to = "ASCII//TRANSLIT", sub = ""),
                                                  retr_Wahrnehmungslatenz_mK = iconv(retr_Wahrnehmungslatenz_mK, to = "ASCII//TRANSLIT", sub = "")
                                                  
            ) %>% mutate(Problemlatenz_oK = 
               case_when(Case %in%  c(457, 487, 663, 774, 921, 946) ~ NA_real_,
                         Case ==  571 ~ 1.5,
                         Case ==  671 ~ 20,
                         TRUE ~ as.numeric(Problemlatenz_oK)) 
             
            ) %>% mutate(Wahrnehmungslatenz_oK = 
               case_when(Case %in% c(663, 774, 921) ~ NA_real_,
                         Case == 521 ~ 3.5,
                         Case == 671 ~ 20,
                         Case %in% c(375, 926) ~ 2.5,
                         TRUE ~ as.numeric(Wahrnehmungslatenz_oK))
             
            ) %>% mutate(Öffnungslatenz_oK = 
               case_when(Case == 478 ~ NA_real_,
                         Case == 571 ~ 1,
                         Case == 671 ~ NA_real_,
                         TRUE   ~ as.numeric(Öffnungslatenz_oK))
             
            ) %>% mutate(retr_Problemlatenz_mK = 
               case_when(Case %in% c(212, 462, 683) ~ NA_real_,
                         Case == 433 ~ 35,
                         Case == 489 ~ 0.5,
                         TRUE ~ as.numeric(retr_Problemlatenz_mK))
             
            ) %>% mutate(retr_Wahrnehmungslatenz_mK =
               case_when(Case %in% c(212, 462, 502, 683) ~ NA_real_,
                         Case == 489 ~ 1.5,
                         Case == 619 ~ 1000,
                         Case == 485 ~ 250,
                         Case == 318 ~ 200,
                         Case == 297 ~ 208,
                         Case == 433 ~ 35,
                         Case == 696 ~ 550,
                         Case == 976 ~ 260,
                         TRUE ~ as.numeric(retr_Wahrnehmungslatenz_mK))
             
                        #retr_Öffnungslatenz_mK - gibt keine non-numerischen
             
            ) %>% mutate(retr_Erkenntnislatenz_mK = 
               case_when(Case %in% c(713, 725) ~ NA_real_,
                         Case == 976 ~ 0.5,
                         Case == 489 ~ 1.5,
                         Case == 703 ~ 620,
                         TRUE ~ as.numeric(retr_Erkenntnislatenz_mK))
             
            ) %>% mutate(Gesamtlatenz =
               case_when(Case %in% c(253, 462, 502, 659) ~ NA_real_,
                         Case == 359 ~ 260,
                         Case == 683 ~ 26,
                         Case == 433 ~ 45,
                         Case == 297 ~ 260,
                         Case == 619 ~ 1000,
                         Case == 489 ~ 1.5,
                         Case == 976 ~ 417,
                         Case == 736 ~ 21,
                         TRUE ~ as.numeric(Gesamtlatenz_mK))
              
            ) %>% mutate(SD_Bildung =
                           case_when(Case %in% c() ~ 1, #kein Abschluss
                                     Case %in% c() ~ 2, #Haputschulabschluss
                                     Case %in% c(348, 663) ~ 3, #Mittlere Reife
                                     Case %in% c(664, 1041) ~ 4, #Abitur/Fachhochschulreife
                                     Case %in% c() ~ 5, #Bachelor/Vordiplom
                                     Case %in% c(713, 479) ~ 6, #Master/Diplom/etc.
                                     Case %in% c() ~ 7, #Promotion/Habilitation
                                     TRUE ~ SD_Bildung)
                          
            ) %>% mutate(SD_Tätigkeit =
                           case_when(Case %in% c() ~ 1, #keine - au
                                     Case %in% c() ~ 2, #keine - as
                                     Case %in% c(260, 628) ~ 3, #Ausbildung
                                     Case %in% c(284, 409, 412) ~ 4, #Studium
                                     Case %in% c(586, 667, 780, 834) ~ 5, #Angestelltentätigkeit
                                     Case %in% c() ~ 6, #Selbststänidgkeit
                                     Case %in% c() ~ 7, #Rente
                                     Case %in% c(1041) ~ 8, #Hausmann
                                     TRUE ~ SD_Tätigkeit)
                         
            ) %>% mutate(SD_Berufsfeld =
                           case_when(Case %in% c(422, 684, 715, 360) ~ 1, #praktisch-technisch
                                     Case %in% c(985, 350, 394, 1041, 976, 406) ~ 2, #wissenschaftlich-forschend
                                     Case %in% c() ~ 3, #künstlerisch-sprachlich
                                     Case %in% c(833, 558) ~ 4, #sozial-erziehend-pflegend
                                     Case %in% c(594, 911, 821, 330, 502, 619, 359, 238) ~ 5, #wirtschaftlich
                                     Case %in% c() ~ 6, #verwaltend
                                     Case %in% c() ~ 7, #rechtlich
                                     Case %in% c(427, 740, 754, 260, 524, 1037) ~ 8, #nicht zuordbar
                                     TRUE ~ SD_Berufsfeld)
                         
            ) %>% mutate(SD_Beziehung =
                           case_when(Case %in% c() ~ 1, #single
                                     Case %in% c(327, 571, 492) ~ 2, #fester Partnerschaft
                                     Case %in% c() ~ 3, #verheiratet
                                     Case %in% c() ~ 4, #in Trennung geschieden
                                     TRUE ~ SD_Beziehung)
            
            #interim <- EmpraData_recoded %>% select(Case, SD_Wohnsituation_anderes)             
            ) %>% mutate(SD_Wohnsituation =
                           case_when(Case %in% c() ~ 1, #mit Partner:in
                                     Case %in% c(681) ~ 2, #in einer WG/mit Freunden
                                     Case %in% c() ~ 3, #alleine, mit Kindern
                                     Case %in% c(434) ~ 4, #bei/mit Familie
                                     Case %in% c(725) ~ 5, #alleine
                                     TRUE ~ SD_Wohnsituation)
             
            ) %>% mutate(Problemlatenz_mK = Gesamtlatenz - retr_Problemlatenz_mK,
                         Wahrnehmungslatenz_mK = Gesamtlatenz - retr_Wahrnehmungslatenz_mK,
                         Öffnungslatenz_mK = Gesamtlatenz - retr_Öffnungslatenz_mK,
                         Erkenntnislatenz = Gesamtlatenz - retr_Erkenntnislatenz_mK
                                           
            ) %>% mutate(Problemlatenz = coalesce(Problemlatenz_mK, Problemlatenz_oK),
                         Wahrnehmungslatenz = coalesce(Wahrnehmungslatenz_mK, Wahrnehmungslatenz_oK),
                         Öffnungslatenz = coalesce(Öffnungslatenz_mK, Öffnungslatenz_oK)
                                           
            ) %>% select(-Problemlatenz_mK, -Problemlatenz_oK, -Wahrnehmungslatenz_mK, -Wahrnehmungslatenz_oK, 
                         -Öffnungslatenz_mK, -Öffnungslatenz_oK, -retr_Problemlatenz_mK, -retr_Wahrnehmungslatenz_mK,
                         -retr_Öffnungslatenz_mK, -retr_Erkenntnislatenz_mK, -Gesamtlatenz_mK
            
            ) %>% mutate(Wahrnehmungslatenz = case_when(Case %in% c(293, 335, 388, 411, 428, 454, 489, 493, 511, 546, 563, 609, 653, 680, 682, 695, 703, 750, 834, 865, 926, 945, 1011) ~ NA_real_, TRUE ~ Wahrnehmungslatenz)
            ) %>% mutate(Problemlatenz      = case_when(Case %in% c(293, 335, 388, 395, 428, 441, 489, 511, 546, 563, 609, 653, 680, 684, 682, 695, 703, 713, 750, 834, 865, 926, 945, 1011) ~ NA_real_, TRUE ~ Problemlatenz)
            ) %>% mutate(Öffnungslatenz     = case_when(Case %in% c(293, 335, 388, 395, 428, 477, 489, 511, 546, 563, 620, 653, 680, 682, 695, 703, 739, 750, 834, 845, 865, 945, 1011) ~ NA_real_, TRUE ~ Öffnungslatenz)
            ) %>% mutate(Erkenntnislatenz   = case_when(Case %in% c(293, 335, 388, 395, 428, 489, 546, 563, 653, 680, 682, 695, 703, 750, 834, 865, 945, 1011) ~ NA_real_, TRUE ~ Erkenntnislatenz)
            ) %>% mutate(Gesamtlatenz       = case_when(Case %in% c(293, 335, 388, 428, 489, 546, 563, 653, 680, 682, 695, 703, 750, 834, 865, 945, 1011) ~ NA_real_, TRUE ~ Gesamtlatenz))


EmpraData_extended <- EmpraData_recoded %>% mutate(
                                            PHQ2_Sum = rowSums(select(., PHQ2_01:PHQ2_02), na.rm = TRUE),
                                            MHSAS_MW = rowMeans(select(., MHSAS_01:MHSAS_09), na.rm = TRUE),
                                            SCS_MW = rowMeans(select(., SCS_01:SCS_20), na.rm = TRUE),
                                            DepSter_Lit_MW = rowMeans(select(., DepSter_Lit_01:DepSter_Lit_05), na.rm = TRUE),
                                            DepSter_Mis_MW = rowMeans(select(., DepSter_Mis_01:DepSter_Mis_08), na.rm = TRUE),
                                            HLS_Sum = rowSums(select(., HLS_01:HLS_16), na.rm = TRUE),
                                            CMNI_MW = rowMeans(select(., CMNI_01:CMNI_30), na.rm = TRUE),
                                            NAs = rowSums(is.na(select(., SD_Alter, SD_Berufsfeld, SD_Beziehung, SD_Bildung, SD_Kinder, SD_Tätigkeit, SD_Wohnsituation, PHQ2_01, PHQ2_02, 
                                                                         MHSAS_01:MHSAS_09, SCS_01:SCS_20, DepSter_Lit_01:DepSter_Mis_08, HLS_01:HLS_16, CMNI_01:CMNI_30,
                                                                         psychHilfe, Diagnose, Hürden_Anzahl, Umfeld_Erkrankte:Umfeld_Vorurteile_Therapie, VergleichAndere,
                                                                         ProzEinschränkung))))


EmpraData_reduced <- EmpraData_extended %>% filter(NAs < 11) #Wir haben 104 Variablen in die Berechnung der NAs einbezogen (Variablen, die durch alle bearbeitet wurden und bei d

write_csv(EmpraData_reduced, "Empra25Data.csv")

write.xlsx(EmpraData_reduced, "Empra25Data.xlsx")
