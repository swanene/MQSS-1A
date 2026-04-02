install.packages("readxl")

library(data.table)
library(readxl)

etupol_1402_net <- read_excel("etupol 1402_net.xlsx", 
                              sheet = "etupol")


etupol <- as.data.table(etupol_1402_net) #as data table simplifie recodage 

#ETAPE 1 RECODAGE DES VARIABLES (que la pcs pck trop de catégories et pour l'autre juste pour que ca sois plus clair)
etupol[PCS_MEN_GRP %in% c("VI. Ménages d'un employé ou ouvrier","V. Ménages à dominante ouvrière","III. Ménages à dominante employée"), PCS:= "PCS5,6"]
etupol[PCS_MEN_GRP %in% c("IV. Ménages à dominante indépendante"), PCS:= "PCS1,2"]
etupol[PCS_MEN_GRP %in% c("I. Ménages à dominante cadre"), PCS:= "PCS3"]
etupol[PCS_MEN_GRP %in% c("II. Ménages à dominante intermédiaire"), PCS:= "PCS4"]
etupol[PCS_MEN_GRP %in% c("VII. Ménages d'inactifs"), PCS:= "PCS8"]
table(etupol$PCS)

etupol[CAUSES_PALESTINE %in% c("Oui"), PALESTINE:= "Réagis"]
etupol[CAUSES_PALESTINE %in% c("Non"), PALESTINE:= "Ne réagis pas"]
table(etupol$PALESTINE)

# On ne garde que les lignes où les variables ne sont pas NA
etupol <- etupol[!is.na(PALESTINE)]
etupol <- etupol[!is.na(PCS)]

#-----ANALYSE UNIVARIEES----------
#On commence par la fréquence des deux variables 
install.packages("questionr")
library(questionr)

freq(etupol$PALESTINE)
round(prop.table(table(etupol$PALESTINE))*100, 1) #pour avoir juste pourcentage

freq(etupol$PCS)
round(prop.table(table(etupol$PCS))*100, 1) #//

#Puis on fait des diagrammes en barre avec les résultats 
install.packages("ggplot2")
library(ggplot2)

ggplot(etupol, aes(x = PALESTINE)) +
  geom_bar(fill = "lightblue") +
  theme_minimal() +
  labs(title = "Cause Palestine",
       x = "",
       y = "Fréqence") +
  coord_flip()

ggplot(etupol, aes(x = PCS)) +
  geom_bar(fill = "red") +
  theme_minimal() +
  labs(title = "Cause Palestine",
       x = "",
       y = "Fréqence") +
  coord_flip()

#On peut aussi regarder en proportion chaque variables 

install.packages("gtsummary")
library(gtsummary)

etupol %>%
  select(PALESTINE) %>%
  tbl_summary(
    label = list(PALESTINE ~ "Réaction posts Palestine"),
    statistic = list(all_categorical() ~ "{n} ({p}%)")
  ) %>%
  bold_labels()

etupol %>%
  select(PCS) %>%
  tbl_summary(
    label = list(PCS ~ "Catégorie Socio-Professionnelle"),
    statistic = list(all_categorical() ~ "{n} ({p}%)")
  ) %>%
  bold_labels()


