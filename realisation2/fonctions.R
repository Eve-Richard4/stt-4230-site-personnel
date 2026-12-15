library(shiny)
donnees_an <- readRDS("donnees_iqa_annee.rds")
stations <- unique(donnees_an[!is.na(donnees_an$id_station),c("id_station", "RA")])
indicateurs <- list(
  jour = c(
    "IQA moyen" = "iqa_moyen",
    "IQA maximal" = "max_iqa",
    "IQA minimal" =  "min_iqa",
    "Heures acceptables" = "prop_heure_acceptable",
     "Heures mauvaises" = "prop_heure_mauvais"),

   an = c( 
    "IQA moyen" = "iqa_moyen",
     "IQA maximal" =  "max_iqa",
     "IQA minimal"=  "min_iqa",
    "Heures acceptables" =     "prop_heure_acceptable",
    "Heures mauvaises"  =   "prop_heure_mauvais",
      "Jours IQA minimal acceptable" = "jours_min_acceptable",
    "Jours IQA minimal mauvais"= "jours_min_mauvais",
    "Jours IQA maximal acceptable"=  "jours_max_acceptable",
    "Jours IQA maximal mauvais" =      "jours_max_mauvais")
)


long_nom <- c( 
  "IQA moyen" = "iqa_moyen",
  "IQA maximal" =  "max_iqa",
  "IQA minimal"=  "min_iqa",
  "Proportion (moyenne) journalière d'heures au niveau acceptable" =     "prop_heure_acceptable",
  "Proportion (moyenne) journalière d'heures au niveau mauvais"  =   "prop_heure_mauvais",
  "Jours où l'IQA minimal est au niveau acceptable" = "jours_min_acceptable",
  "Jours où l'IQA minimal est au niveau mauvais"= "jours_min_mauvais",
  "Jours où l'IQA maximal est au niveau acceptable"=  "jours_max_acceptable",
  "Jours où l'IQA maximal est au niveau mauvais" =      "jours_max_mauvais")

indicateur_iqa <- c( 
  "Oui" = "iqa_moyen",
  "Oui" =  "max_iqa",
  "Oui"=  "min_iqa",
  "Proportion (moyenne) journalière d'heures au niveau acceptable" =     "prop_heure_acceptable",
  "Proportion (moyenne) journalière d'heures au niveau mauvais"  =   "prop_heure_mauvais",
  "Jours où l'IQA minimal est au niveau acceptable" = "jours_min_acceptable",
  "Jours où l'IQA minimal est au niveau mauvais"= "jours_min_mauvais",
  "Jours où l'IQA maximal est au niveau acceptable"=  "jours_max_acceptable",
  "Jours où l'IQA maximal est au niveau mauvais" =      "jours_max_mauvais")


region_labels <- c(
  "Tout" = 100,
  "Bas-Saint-Laurent" = 1,
   "Saguenay-Lac-Saint-Jean" =2 ,
   "Capitale-Nationale" = 3,
   "Mauricie" = 4,
   "Estrie" = 5,
   "Montréal" = 6,
   "Outaouais" = 7,
   "Abitibi-Témiscamingue" = 8,
   "Côte-Nord" = 9,
  "Nord-du-Québec" = 10,
   "Gaspésie-Îles-de-la-Madeleine" =11,
  "Chaudière-Appalaches" = 12,
   "Laval" = 13,
  "Lanaudière" = 14,
  "Laurentides" =15,
   "Montérégie" =16,
  "Centre-du-Québec" = 17
)

reversed_regions <- names(region_labels)

names(reversed_regions) <- region_labels

stations_groupe <- list(
  "Bas-Saint-Laurent" = list(1810),
  "Saguenay-Lac-Saint-Jean" = c(2016,2022,2610),
  "Capitale-Nationale" = c(3006,3021,3058,3039,3052,3200,3701,3712),
  "Mauricie" = c(4021,4048,4126,4130,4740,4750),
  "Estrie" = c(5018,5019,5100,5800,5810),
  "Montréal" = c(3,6,7,17,28,31,50,55,61,66,68,80,99,103),
  "Outaouais" = c(7002,7400),
  "Abitibi-Témiscamingue" = c(8008,8042,8044,8401,8450),
  "Côte-Nord" = list(9001),
  "Nord-du-Québec" = list(10200),
  "Gaspésie-Îles-de-la-Madeleine" =list(),
  "Chaudière-Appalaches" = c(3061,3062,3720,3730),
  "Laval" = list(6205),
  "Lanaudière" = c(6300,6500),
  "Laurentides" =c(6501, 7200),
  "Montérégie" = c(6600,6603,6613,6620,6641,6672,6678,6760,6804),
  "Centre-du-Québec" = c(4203,4504,4711,4730,4761)
)

nom_y <-function(x){ 
  names(indicateurs[["an"]])[indicateurs[["an"]]== x]}
  
nom_titre <-function(x){ 
    names(long_nom)[long_nom== x]}
                             


t_sideb_layout <- sidebarLayout(
  sidebarPanel("input province"),
  mainPanel("contenu province")
)


radio_echelle <- function(nom_variable) {radioButtons( 
    inputId = nom_variable, 
    label = "Échelle temporelle", 
    choices = list( 
      "Par année" = "an", 
      "Par jour" = "jour" 
    ),
    inline = TRUE
  )
}

