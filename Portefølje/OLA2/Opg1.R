# OLA 2 - Opgave 1

library(dkstat)
library(ggplot2)

#### Opgave 1.1 – Det første skridt ####
#Skriv en kode, der viser hvordan du finder en tabel som kan give en liste over byer med indbyggertal vha
#DST-pakken dkstat.

#for at finde en tabel med indbyggertal i byer søger vi i DST's tabeller
df_søg <- dst_search(string = "Befolkning", field = "text")
df_søg[df_søg$id == "BY3", ]  #BY3 viser befolkningen i byområder

#derefter henter vi tabellens beskrivelse og ser, hvilke variable vi kan vælge på
by3_meta <- dst_meta(table = "BY3", lang = "da")
by3_meta$variables

#nu kan vi hente alle byer for 2026
df_byer_folketal <- dst_get_data(
  table = "BY3",
  BYER = "*",
  Tid = "2026",
  FOLKARTAET = "Folketal",
  meta_data = by3_meta,
  lang = "da"
)

sum(df_byer_folketal$value)  #samlet folketal før rensning: 6025603

#rækker med 0 indbyggere, "Uden fast bopæl" og "Landdistrikter" er ikke byer, så de fjernes
df_byer_renset <- df_byer_folketal[df_byer_folketal$value != 0, ]
df_byer_renset <- df_byer_renset[!grepl("Uden fast bopæl", df_byer_renset$BYER), ]
df_byer_renset <- df_byer_renset[!grepl("Landdistrikter", df_byer_renset$BYER), ]

nrow(df_byer_renset)  #rækker tilbage: 1419 (før 1821)
sum(df_byer_renset$value)  #folketal efter rensning: 5342281
sum(df_byer_folketal$value) - sum(df_byer_renset$value)  #antal fjernede indbyggere: 683322
sum(df_byer_renset$value) / sum(df_byer_folketal$value)  #andel der er tilbage: ca. 0,887


#### Opgave 1.2 – Kategori-variabel ####
#Lav en kategorivariabel i R hvor du skal inddele byerne i følgende kategorier: "landsby","lille by", "almindelig
#by", "større by", "storby" ud fra et interval på indbyggertal som du selv definerer.

#før vi kan lave kategorien skal bynavnene renses, så hver by står én gang og kan matches med boligdata
rens_by <- function(x) {
  x <- tolower(x)
  x <- ifelse(grepl("hovedstad", x), "københavn", x)  #hovedstadsområdet samles under København
  x <- gsub("\\s*\\(.*?\\)", "", x)  #fjerner parenteser, fx "(del af flere kommuner)"
  x <- gsub("[0-9]", "", x)  #fjerner tallene foran bynavnet
  x <- gsub("æ", "ae", x)
  x <- gsub("ø", "oe", x)
  x <- gsub("å", "aa", x)
  x <- gsub("é", "e", x)
  x <- gsub("-", " ", x)
  trimws(x)
}

df_byer_renset$by <- rens_by(df_byer_renset$BYER)
head(df_byer_renset[, c("BYER", "by")])

#derefter tjekker vi byer, der står flere gange, fordi de ligger i flere kommuner
dubletter <- df_byer_renset$by[duplicated(df_byer_renset$by)]
df_byer_renset[df_byer_renset$by %in% dubletter, c("BYER", "value")]

#nu kan vi lægge delene sammen, så hver by står én gang
df_byer_bycat <- aggregate(value ~ by, data = df_byer_renset, FUN = sum)
names(df_byer_bycat) <- c("by", "folketal")

#og nu kan vi lave kategorien ud fra folketal
df_byer_bycat$bycat <- ifelse(df_byer_bycat$folketal < 1000, "landsby",
                              ifelse(df_byer_bycat$folketal < 5000, "lille by",
                                     ifelse(df_byer_bycat$folketal < 20000, "almindelig by",
                                            ifelse(df_byer_bycat$folketal < 100000, "større by",
                                                   "storby"))))

table(df_byer_bycat$bycat)  #antal byer i hver kategori

#### Opgave 1.3 – Merge de to dataframes ####
#Indlæs filen med boliger og tilpas de to dataframes så du kan merge de to sammen via variablen ”by”
#således at du får kategorien bycat med i dit bolig-datasæt fra OLA 1.

#opgaven beder om bolig-datasættet fra OLA 1, så vi bruger det rensede datasæt, som OLA1/Opg1.R gemmer
#der er allerede fjernet boliger uden pris, adresse eller liggetid
df_bolig_renset <- readRDS("Portefølje/OLA1/df_boligsiden.rds")
df_bolig_renset <- na.omit(df_bolig_renset)
nrow(df_bolig_renset)  #2.367 boliger

#tre boliger har postnummer og by byttet om, så byen står som et tal. Dem finder vi med grepl
byttet <- grepl("^[0-9]+$", df_bolig_renset$by)
df_bolig_renset[byttet, c("vej", "postnr", "by")]

#postnummeret flyttes over, og byen slås op ud fra postnummeret
#postnummer er en kode og ikke et tal, så det bliver ved med at være tekst
postnr_byttet <- df_bolig_renset$by[byttet]
df_bolig_renset$postnr[byttet] <- postnr_byttet
df_bolig_renset$by[byttet] <- c("moeldrup", "kibaek", "hilleroed")[match(postnr_byttet, c("9632", "6933", "3400"))]

#tal-kolonnerne er tekst som "3.195.000 kr." og "2 dag", så vi fjerner alt andet end cifre og laver dem om til tal
#postnr er ikke med, fordi det er en kode. Man kan ikke regne med et postnummer
tal_kolonner <- c("pris", "opført", "kvmpris", "størrelse", "mdudg", "grund", "værelser", "vejnr", "liggetid")
for (kol in tal_kolonner) {
  df_bolig_renset[[kol]] <- as.numeric(gsub("[^0-9]", "", df_bolig_renset[[kol]]))
}

#alder regnes ud fra opførelsesåret
df_bolig_renset$alder <- ifelse(df_bolig_renset$opført > 0, 2026 - df_bolig_renset$opført, NA)

#derefter renser vi bynavnene med samme funktion som DST-data og fjerner postdistrikt-bogstaver som "c" i "aarhus c"
df_bolig_renset$by <- rens_by(df_bolig_renset$by)
df_bolig_renset$by <- gsub(" (c|k|v|n|s|m|sv|nv|oe|soe|noe)$", "", df_bolig_renset$by)

#kommunerne som DST lægger under Hovedstadsområdet, fx "Gentofte"
hovedstad_navne <- df_byer_renset$BYER[grepl("Hovedstadsområdet", df_byer_renset$BYER)]
hovedstad_navne <- gsub(" \\(.*", "", hovedstad_navne)
hovedstad_navne <- gsub("^[0-9]+ [0-9-]+ ", "", hovedstad_navne)
hovedstad_navne <- rens_by(hovedstad_navne)

#boliger i de kommuner hører til København i DST's opgørelse
df_bolig_renset$by[df_bolig_renset$by %in% hovedstad_navne] <- "koebenhavn"

#nu kan vi merge på "by": boligdata til venstre, bycat og folketal til højre
df_bolig_bycat <- merge(
  df_bolig_renset[, c("by", "pris", "kvmpris")],
  df_byer_bycat[, c("by", "bycat", "folketal")],
  by = "by",
  all.x = TRUE
)

sum(is.na(df_bolig_bycat$bycat))  #boliger uden match i DST: 354
head(sort(table(df_bolig_bycat$by[is.na(df_bolig_bycat$bycat)]), decreasing = TRUE), 50)

#til sidst fjerner vi boliger uden bycat
df_bolig_bycat <- df_bolig_bycat[!is.na(df_bolig_bycat$bycat), ]
nrow(df_bolig_bycat)  #boliger tilbage: 2.013

#den merge'ede dataframe, som opgaven beder om
head(df_bolig_bycat, 10)


#### Opgave 1.4 – Plot ####
#Din merge skal producere en dataframe og et plot, som minder om det du ser nedenfor - men den
#præcise udformning kommer naturligvis an på hvilken inddeling du vælger.

#KONKLUSION: Storby er dyrest med 27.996 kr. pr. m², og lille by er billigst med 9.744 kr. Det er 187% dyrere.
#Prisen stiger med bystørrelsen, undtagen at landsby (12.844 kr.) er dyrere end lille by
#for at lave plottet beregner vi først gennemsnitlig kvm-pris og antal boliger pr. bykategori
df_kvmpris_bycat <- aggregate(kvmpris ~ bycat, data = df_bolig_bycat, FUN = mean)
df_antal_bycat <- aggregate(kvmpris ~ bycat, data = df_bolig_bycat, FUN = length)
df_kvmpris_bycat$antal <- df_antal_bycat$kvmpris

#derefter sætter vi kategorierne i størrelsesorden
df_kvmpris_bycat$bycat <- factor(df_kvmpris_bycat$bycat,
                                 levels = c("landsby", "lille by", "almindelig by", "større by", "storby"))

#kategorierne med højest og lavest pris bruges i plottets tekst
højeste <- df_kvmpris_bycat$bycat[df_kvmpris_bycat$kvmpris == max(df_kvmpris_bycat$kvmpris)]
laveste <- df_kvmpris_bycat$bycat[df_kvmpris_bycat$kvmpris == min(df_kvmpris_bycat$kvmpris)]
forskel_pct <- round((max(df_kvmpris_bycat$kvmpris) / min(df_kvmpris_bycat$kvmpris) - 1) * 100)

ggplot(df_kvmpris_bycat, aes(x = bycat, y = kvmpris)) +
  geom_bar(stat = "identity", fill = "pink", width = 0.7) +
  geom_text(aes(label = paste0(format(round(kvmpris), big.mark = ".", decimal.mark = ","), " kr.\n(n = ", antal, ")")), vjust = -0.3, size = 3.5) +
  #y-aksen går 15% over den højeste søjle, så teksten over søjlen kan være der
  scale_y_continuous(limits = c(0, max(df_kvmpris_bycat$kvmpris) * 1.15), expand = c(0, 0),
                     labels = scales::label_number(big.mark = ".", decimal.mark = ",", suffix = " kr.")) +
  labs(title = paste0("Højeste gennemsnitspris pr. m² er i ", højeste, " på ",
                     format(round(max(df_kvmpris_bycat$kvmpris)), big.mark = ".", decimal.mark = ","), " kr."),
       subtitle = paste0(højeste, " har den højeste pris pr. m² (", format(round(max(df_kvmpris_bycat$kvmpris)), big.mark = ".", decimal.mark = ","),
                         " kr.), ", forskel_pct, " % over laveste, ", laveste, " (", format(round(min(df_kvmpris_bycat$kvmpris)), big.mark = ".", decimal.mark = ","),
                         " kr.)"),
       x = "Bykategori",
       y = "Kr. pr. m²",
       caption = "Inddeling: landsby under 1.000, lille by under 5.000, almindelig by under 20.000, større by under 100.000, storby 100.000 og op.\nKilde: Boligsiden, Danmarks Statistik og egne beregninger") +
  theme_bw()

