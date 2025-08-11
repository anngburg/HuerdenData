EmpraData_SD <- EmpraData_reduced %>% mutate(
  SD_Berufsfeld = as.factor(SD_Berufsfeld),
  SD_Beziehung = as.factor(SD_Beziehung),
  SD_Bildung = as.factor(SD_Bildung),
  SD_Kinder = as.factor(SD_Kinder), 
  SD_Tätigkeit = as.factor(SD_Tätigkeit),
  SD_Wohnsituation = as.factor(SD_Wohnsituation),
  psychHilfe = as.factor(psychHilfe),
  Diagnose = as.factor(Diagnose))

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
