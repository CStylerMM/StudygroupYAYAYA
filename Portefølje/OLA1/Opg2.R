# OLA 1 - Opgave 2
# Kør hele scriptet fra toppen i en frisk R-session (Ctrl+Shift+F10)
# boligsiden.csv skal ligge i samme mappe som scriptet

# Forudsætning fra opgave 1
# Indlæser data og fjerner boliger uden liggetid, pris eller adresse
boligsiden <- read.csv("boligsiden.csv")
boligsiden_clean <- boligsiden[
  !is.na(boligsiden$liggetid),
]
kandidater <- boligsiden_clean[
  !is.na(boligsiden_clean$pris) &
    !is.na(boligsiden_clean$vej),
]

#Opgave 2.1 – Beskrivende statistik
#Lav beskrivende statistik for data på boliger til salg via boligsiden.dk fra opgave 1. Vær opmærksom på,
#hvilke variable I mener kan betragtes som x’er og y i en række af simpel lineære regressioner.


#Vi har indlæst datasæt. Så vi skal bare have gjort alle tallene til faktiske tal med as.numeric da de lige nu er characters
#Vi beholder bare datasættet som det er, det er sat fint op

#tager data "boligsiden" og vi skal bruge kolonne $pris 
#[^0-9] betyder tag alle tal der ikke er 0-9 for det er alle tal.[] sammenlign enhver af disse characters 
#"^" betyder IKKE sammen, så altså tager enhver character der ikke er et tal
# " " anførselstegn rundt om for at sige udskift med dette - da der ikke står noget mellem dem bliver det udskiftet med intet. så altså slettet
#as.numeric gør resultatet til tal
#_num gør bare at der bliver gemt en ny kolonne kaldet num med resultaterne
#gsub = søg efter noget tekst og udskift hvert enkelt match med noget andet.
#i det her tilfælde intet

kandidater$pris_num <- as.numeric(
  gsub("[^0-9]", "", kandidater$pris)
)

kandidater$kvm_num <- as.numeric(
  gsub("[^0-9]", "", kandidater$størrelse)
)

kandidater$grund_num <- as.numeric(
  gsub("[^0-9]", "", kandidater$grund)
)

kandidater$vaer_num <- as.numeric(
  gsub("[^0-9]", "", kandidater$vaer)
)

kandidater$alder_num <- as.numeric(
  gsub("[^0-9]", "", kandidater$opført)
)

kandidater$ejerudg_num <- as.numeric(
  gsub("[^0-9]", "", kandidater$mdudg)
)

kandidater$liggetid_num <- as.numeric(
  gsub("[^0-9]", "", kandidater$liggetid)
)

kandidater$vaer_num <- as.numeric(
  gsub("[^0-9]", "", kandidater$værelser)
)
kandidatersub$vaer_num<-as.numeric(
  gsub("[^0-9]", "", kandidatersub$værelser)
)

kandidater$pris_pr_kvm <- kandidater$pris_num/kandidater$kvm_num
#vil gerne have 2 decimaler
kandidater$pris_pr_kvm<-round(kandidater$pris_pr_kvm, 0)
str(kandidater)

besstat<-summary(kandidater[, c(
  "pris_num",
  "pris_pr_kvm",
  "kvm_num",
  "grund_num",
  "liggetid_num",
  "ejerudg_num",
  "opført"
)])

besstat
library(ggplot2)
ggplot(kandidatersub, aes(y=pris_pr_kvm))+
  geom_boxplot()
#kontrollerer hvor mange prisprkvm over 50000 vi har og om det kan betale sig at fjerne dem for et bedre boxplot
table(kandidater$pris_pr_kvm>50000)

sum(kandidater$pris_pr_kvm > 40000, na.rm = TRUE) /
  sum(!is.na(kandidater$pris_pr_kvm)) * 100
#“Datasættet havde enkelte meget ekstreme værdier i pris pr. m², med et maksimum på ¨
#ca. 249.000 kr./m² mod et gennemsnit på ca. 21.420 kr./m². For at undgå at meget ekstreme observationer dominerede 
#visualiseringen og de efterfølgende analyser, afgrænsede vi datasættet til observationer under 40.000 kr./m².”
#10.56189% outliers udgør af totale datasæt
summary(kandidater$pris_pr_kvm)

#summary(kandidater$pris_pr_kvm)
#Min. 1st Qu.  Median    Mean 3rd Qu.    Max. 
#825    9473   15250   21016   25577  242944 

#subsetting

kandidatersub<-kandidater[(kandidater$pris_pr_kvm < 40000)& 
                          (kandidater$pris_pr_kvm >=5000), ]


#Vælger pris_pr_kvm som vores y variabel vi vil forklare i vores simpel lineær regression

#vores x variabler kunne fx. være 
# 1x kvm_num areal af hus
# 2x grund_num grundareal
# 3x vaer_num værelser
# 4x alder_num året huset blev grundlagt
# 5x ejerudg_num ejerudgiften prmåned
# 6x liggetid_num hvor længe boligen har været opslået som annonce på boligsiden.dk
#Overvejede også postnr. som x værdi, ku være sjovt at se sammenhæng mellem jo tættere man var på københavn hvordan prisen udvikler sig


#Opgave 2.2 - Korrelation
#Hvad er korrelationen mellem m2 og prisen for boliger lagt på boligsiden.dk? Giv en forklaring på begrebet
#korrelation.


#Er okay simpel eftersom vi har gjort alle "tal" til faktiske tal i systemet nu med as.numeric

#Bruger vores cor funktion for at finde korelation giver et nr. mellem -1 og +1 
#ud fra hvor tæt variabler bevæger sig på hinanden
#complete.obs ignorerer alle rækker med NA værdier så vi får valide svar.

cor(
  kandidater$størrelse,
  kandidater$pris_num,
  use = "complete.obs"
)
#[1] 0.2864522R korrelation
#0.2864522*0.2864522 = #0.08205486 så 8,2% korrelation mellem prisen og størrelsen på et hus

#1    = perfekt positiv sammenhæng
#0    = ingen lineær sammenhæng
#-1   = perfekt negativ sammenhæng

#Opgave 2.3 – Simple regressioner
#Lav minimum 5 simple regressioner mellem pris pr. m2 og 5 andre variable i csv-filen fra opgave 1. Giv en
#forklaring på, hvilken af de fem modeller, der bedst forklarer pris pr. m2
#Derudover skal I understøtte jeres 5
  #modeller med et bud på om, der er sammenhæng (korrelation) mellem jeres 5 udvalgte variable (hint: lav en korrelationsmatrix).
  

lmstørrelse <- lm(pris_pr_kvm ~ kvm_num, data = kandidatersub)
lmgrund <- lm(pris_pr_kvm ~ grund_num, data = kandidatersub)
lmvaer <- lm(pris_pr_kvm ~ vaer_num, data = kandidatersub)
lmalder <- lm(pris_pr_kvm ~ alder_num, data = kandidatersub)
lmejerudg <- lm(pris_pr_kvm ~ ejerudg_num, data = kandidatersub)

#Jeg prøver at lave en lm model for alle vores variable til sammen.
lm_alle <- lm(
  pris_pr_kvm ~ kvm_num + grund_num + vaer_num + alder_num + ejerudg_num,
  data = kandidatersub
)
#summary(lm_alle)
#Coefficients:
#  Estimate Std. Error t value Pr(>|t|)    
#(Intercept) -4.206e+04  7.812e+03  -5.383 8.20e-08 ***
#  kvm_num     -4.117e+01  5.350e+00  -7.695 2.22e-14 ***
#  grund_num    6.886e-02  4.284e-02   1.607   0.1082    
#vaer_num     3.309e+02  1.728e+02   1.915   0.0557 .  
#alder_num    2.943e+01  3.977e+00   7.399 2.03e-13 ***
#  ejerudg_num  2.431e+00  1.419e-01  17.138  < 2e-16 ***
 # ---
  #Signif. codes:  0 ‘***’ 0.001 ‘**’ 0.01 ‘*’ 0.05 ‘.’ 0.1 ‘ ’ 1
#Residual standard error: 7865 on 1963 degrees of freedom
#Multiple R-squared:  0.1665,	Adjusted R-squared:  0.1644 
#F-statistic: 78.45,  p-value: < 2.2e-16 

#Denne spørger nu hvordan prisprkvm hænger sammen med hver variabel 
#fx. kvm_num når man også tager højde for alle de andre variabler
#Multiple R-squared: 0.1665 16,5% af udviklingen i prisprkvm kan forklares af vores 5 variable tilsammen
#Adjusted R-squared: 0.1644 er interessant. Den tager højde for at der er tilføjet flere x variable. ca. det samme som multipl rsq.

#Da vi tog ejerudg alene sammenhængt med prisprkvm fik vi 10,8%.
#nu får vi 16,55% Vi kan altså med de resterende variabler tilføjet forklare 5,8pp mere af udviklingen i prisprkvm

#Dette er interessant med den multiple model:
#Estimate på kvm_num=-41.17 Altså har 2 boliger samme grund, værelser, alder og ejerudg
#forudsiger modellen at hvis en bolig har 1 ekstra kvm får boligen -41kr lavere prisprkvm
#P værdi er 2.22e-14 *** så stærkt signifikant

#vaer er også interessant. Estimate = 330.9 og p = 0.0557 så altså 330kr højere prisprkvm pr ekstra værelse
#P dog for høj så ikke signifikant

#alder er også interessant. Estimate = 29.43 p = 2.03e-13 *** 
#Hvis byggeåret er nyere hænger det sammen med at prisprkvm stiger 29kr. Stærk signifikant.

#og self ejerudgiften som også var stærk før. ejerudg_num = 2.431p < 2e-16 ***
#når ejerudg stiger 1kr.pr.måned. forudsiger modellen 2,43kr. højere prisprkvm.

##F-statistic: 78.45 on 5 and 1963 DF,  p-value: < 2.2e-16viser om modellen er bedre med alle x variabler samlet end kun 1
#svaret er JA 

#vores std. error er høj  7865. Altså rammer modellen ofte 7865kr. ved siden af stadig
#Det viser at der stadig er mange andre faktorer der forklarer prisprkvm. Det passer med at R2 kun er 16,7%
#Fx. er beliggenhed slet ikke med.

#Vi tjekker ud fra afstand til storbyer x med prisprkvm

#Vi tager dataforsyningens DAWA-API. Det har nemlig et visueltcenter for hvert postnr.i WGS84-koordinater
#herudfra beregner vi afstanden i km til storbyerne kbh, aarhus, odense, og aalborg. Herudfra vælges den korteste

install.packages("jsonlite")
install.packages("geosphere")
library("jsonlite")
library("geosphere")
library("ggplot2")
postdata <- fromJSON(
  "https://api.dataforsyningen.dk/postnumre?landpostnumre",
  simplifyVector = FALSE
)
#Simplifyvector for at få en list

get_coord <- function(x, nr) {
  if (is.null(x$visueltcenter) || length(x$visueltcenter) < 2) {
    return(NA_real_)
  }
  
  as.numeric(x$visueltcenter[[nr]])
}

postcenter <- data.frame(
  postnr = as.integer(sapply(postdata, function(x) x$nr)),
  lon = sapply(postdata, get_coord, nr = 1),
  lat = sapply(postdata, get_coord, nr = 2)
)

head(postcenter)

match_postnr <- match(
  as.integer(kandidatersub$postnr),
  postcenter$postnr
)

kandidatersub$lon <- postcenter$lon[match_postnr]
kandidatersub$lat <- postcenter$lat[match_postnr]

head(kandidatersub[, c("postnr", "by", "lon", "lat")])
sum(is.na(kandidatersub$lon))
#Der er 3 na værdier
#vi vil gerne se hvor de er
kandidatersub[
  is.na(kandidatersub$lon),
  c("postnr", "by", "vej", "vejnr")
]

#Vi laver lige et nyt datasæt uden na værdierne

kandidater_geo <- kandidatersub[
  !is.na(kandidatersub$lon) &
    !is.na(kandidatersub$lat),
]

nrow(kandidatersub)
nrow(kandidater_geo)
#tjekkede bare lige at de 3 na værdier var fjernet

#Definerer storbyer deres lattitude og longitude er lon og lat. 
#Ud fra disse kan vi nemlig regne hvor langt de andre byer er herfra

storbyer <- data.frame(
  storby = c(
    "København",
    "Aarhus",
    "Odense",
    "Aalborg"
  ),
  lon = c(
    12.5683,
    10.2039,
    10.4024,
    9.9217
  ),
  lat = c(
    55.6761,
    56.1629,
    55.4038,
    57.0488
  )
)
storbyer #Det lykkedes
#storby     lon     lat
#1 København 12.5683 55.6761
#2    Aarhus 10.2039 56.1629
#3    Odense 10.4024 55.4038
#4   Aalborg  9.9217 57.0488


#nu definerer vi afstandene.
#Sapply - gør det samme for hver værdi i en række værdier og saml resultaterne
#Værdierne er = 1:nrow (storbyer) altså bare alle rækker i storbyer 

afstande <- sapply(
  1:nrow(storbyer),
  function(i) {  #her kommer en midlertidig function. Altså den siger bare i fordi det er det tal sapply er nået til
    distHaversine( #Så i=1 i=2 osv. #Disthaversine giver os afstandene i meter
      cbind(  #Samler koordinater alts lon og lat for alle boliger. Hver bolig har en lon og lat.
        kandidater_geo$lon, #Den binder alle kolonner.
        kandidater_geo$lat #basically laver vi en liste/matrix med koordinater for alle boligerne
      ),
      c( #kombiner lon og lat til en vector fx. var kbh vector "12.56:55:67"
        storbyer$lon[i], #[i] er bare hvilken den er nået til. så i=1 først i=2 efter og her
        storbyer$lat[i]  # giver den jo så outputtet som er lon og lat
      )
    ) / 1000 #dividerer med 1000 for at få disthaversine meterne til km 
  }
)
#Sapply functionen beregner altså først alle boliger ift. [1] som er kbh. Finder afstandene fra boligerne til kbh i km
#Derefter [2] aarhus osv...

afstande
#Nu har vi afstandene. De er i samme rækkefølge som vores geokandidater
#Derfor tilføjer vi bare kolonnerne til vores afstande så der er en sammenhæng
#Først navne på vores afstande til storby dokument
colnames(afstande) <- c(
  "afstand_kbh",
  "afstand_aarhus",
  "afstand_odense",
  "afstand_aalborg"
)
#nu kan vi lave et rigtigt dataframe

afstande_df <- cbind(
  kandidater_geo[, c("vej", "vejnr", "postnr", "by")],
  afstande
)
#nu har vi altså boligens vej, vejnr, postnr og by og deres afstand til de forskellige storbyer.

#vi vil jo self gerne se hvilken by boligen så er tættest på. 
#Det tilføjer vi
#laver ny kolonne "afstand_storby_km" bruger apply til at sige - Gå ind og find det laveste afstandstal og put det i kolonnen for denne bolig
afstande_df$afstand_storby_km <- apply(
  afstande,
  1,
  min
)

#nu skal vi bare have defineret en kolonne med storbyen der er tættest pås navn

afstande_df$naermeste_storby <- apply(
  afstande,
  1,
  function(x) {
    storbyer$storby[which.min(x)]
  }
)

#Vi vil gerne bare stadig bruge vores rene flotte dokument kandidater_geo så vi putter de nye kolonner ind i den dataframe
kandidater_geo$afstand_storby_km <- afstande_df$afstand_storby_km
kandidater_geo$naermeste_storby <- afstande_df$naermeste_storby
#tjekker lige at kolonnerne er kommet med
#gør storbyen til en factor altså en kategori
kandidater_geo$naermeste_storby <- as.factor(
  kandidater_geo$naermeste_storby
)
head(kandidater_geo)
#tjekker lige at kategorierne alle har oplysninger i sig
typeof(kandidater_geo$afstand_storby_km) #tjekker at kmtal er numeric
table(kandidater_geo$naermeste_storby)

#nu laver vi lm modellen for om prisprkvm bliver lavere jo længere væk man kommer fra en storby
lm_afstand <- lm(
  pris_pr_kvm ~ afstand_storby_km,
  data = kandidater_geo
)

summary(lm_afstand)
#VI kan se estimate=-83.57. Så for hver 1km væk fra en storby forudsiges prisprkvm 83,57kr. lavere
#10 km længere væk  → ca. 836 kr./m² lavere
#25 km længere væk  → ca. 2.089 kr./m² lavere - Der er også høj statistisk signifikans p-value: < 2.2e-16
#50 km længere væk  → ca. 4.179 kr./m² lavere - Der er altså en negativ lineær sammenhæng   
#100 km længere væk → ca. 8.357 kr./m² lavere - R^2 er 0.10 så 10% af variation i prisprkvm kan forklares af afstand til storby
#std.error er 8164 så her er altså også store udsving i prisprkvm så andre faktorer forklarer prisen

#en bolig 5km fra kbh har nok et højere prisniveau end en bolig 5km fra aalborg. Vores næste model tester dette
#Vi bruger her københavn som referencekategori Det kan vi se da kbh ikke er sin egen koefficient i summary
#intercept på 24469kr. prisprkvm er prisprkvm på en bolig der har 0km til københavn
#estimate ligger på -83 altså nærmest det samme som på vores tidligere model p < 2e-16


#NU BLIVER DET SINDSSYGT
#naermeste_storbyOdense  -4893.654 altså er en bolig der ligger ved samme afstand til odense
#Som en der ligger ved samme afstand til hovedstaden 4893kr. billigere prisprkvm i odense ift. den der ligger ved samme afstand til kbh
#Aalborg 6795kr. billigere ved samme afstand
#Aarhus 3787kr. billigere ved samme afstand.
#Område	Forventet pris/m²
#København	ca. 22.808 kr.
#Aarhus	ca. 19.020 kr.
#Odense	ca. 17.915 kr.
#Aalborg	ca. 16.013 kr.

#derudover forklarer den her model 0.17 17% af variationen i prisprkvm ift. de 10% før
#error også faldet til 7846
#Dog viser denne kun at boligerne starter ved forskellige priser de falder allesammen stadig -83kr. pr 1km de kommer væk

#dog kan vi teste hvor meget de faktisk falder hvis man kommer væk fra kbh ift. aarhus
lm_interaktion <- lm(
  pris_pr_kvm ~ afstand_storby_km * naermeste_storby, # "*" betyder undersøg både afstand, storby og om effekten af afstanden er forskellig mellem byerne
  data = kandidater_geo
)

summary(lm_interaktion)

#nu er det vildt. 128 kr. lavere prisprkvm 1km væk fra kbh
# odense er det 106afstand+de -128 fra kbh som giver os -22kr.prisprkvm pr 1km væk fra odense
#Altså langt mindre end fra kbh

#Aalborg 77kr
#Aarhus 102kr

#Konklusionen er at jo større en storby du bevæger boligen væk fra desto mere falder prisprkvm for den bolig pr 1km
#Derudover er modellen også blevet bedre. En R^2 på 0.19 altså nu kan 19% af variationen i prisprkvm forklares af boligens afstand til storby
#error faldt også 100 til 7735

lm_storby <- lm(
  pris_pr_kvm ~ afstand_storby_km + naermeste_storby,
  data = kandidater_geo
)


#NU TIL DET VI ALLE HAR VENTET PÅ. SAMLE DET HELE OG SE HVOR MEGET VI KAN FÅ R^2 op på

lm_alle_geo <- lm(
  pris_pr_kvm ~
    kvm_num +
    grund_num +
    vaer_num +
    alder_num +
    ejerudg_num +
    afstand_storby_km * naermeste_storby, #igen * Det vil sige, at modellen prøver at forklare pris pr. m² ud fra både boligens egenskaber og dens geografiske placering.
  data = kandidater_geo
)

#Vi vil gerne have noget visuelt at vise til fremlæggelsen. VI laver en regressionslinje for hver storby
ggplot(
  kandidater_geo,
  aes(
    x = afstand_storby_km, 
    y = pris_pr_kvm,
    color = naermeste_storby
  )
) +
  geom_smooth(
    method = "lm", #for at få en lineær regressionslinje
    se = FALSE  #for kun at få selve linjen og ikke det grå konfidensinterval
  ) +
  labs(
    title = "Afstand til storby og pris pr. m²", #sætter titler på
    x = "Afstand til nærmeste storby (km)",
    y = "Pris pr. m²",
    color = "Nærmeste storby"
  ) +
  theme_minimal()




summary(lm_alle_geo)
#nu forklarer vores model 25% af variationen i prisprkvm også selvom der korrigeres for mængden af variable

#takeaways
#-32kr prisprkvm når +1kvm p < 0,001
#+0,11kr. prisprkvm når +1grundkvm p = 0,0082
#værelser +1 = +302kr. prisprkvm dog ikke signifikant p = 0,0677
#byggår/alder et år nyere bolig = +29kr. prisprkvm p < 0,001
#ejerudg +1kr. prmåned = +1,30kr. prisprkvm p < 0,001 #før vi tog geografi med var denne 2,43. noget af sammenhæng ejerudg og prisprkvm også hænger sammen med beliggenhed

#Geografi
#1km far kbh = 90,6kr. lavere prisprkvm p < 2e-16
#1km fra aarhus = 90,89kr. lavere prisprkvm p = 0,981 altså slet ingen evidens for at der er forskel på udviklingen i prisprkvm når man bevæger sig væk fra aarhus eller kbh
#1km fra aalborg = 66,45kr. lavere prisprkvm p = 0,191 Vi kan ikke være sikre på at afstand ift. prisprkvm omkring aalborg og københavn er anderled
#1km VORES VINDER fra odense = 22,36kr. lavere prisprkvm p = 0,00000262 Rigtig høj statistisk signifikans vi kan altså være rigtig sikre på dette er korrekt.

#for hele modellen:
#F-statistic = 55,95
#p < 2,2e-16 Høj statistisk signifikans
#igen endnu lavere error 7445
summary(lm_storby)




summary(lmstørrelse)
#RSquared 0.003255 RAdjusted 0.002748 P-værdi: 0.0113 * 
#Signifikant, men meget lav forklaringsgrad "R"
summary(lmgrund)
#RSquared 0.0002266 RAdjusted -0.0002816 P-værdi: 0.504 ""
#Ikke statistisk signifikant >0.5 og lav forklaringsgrad "R"
summary(lmvaer)
#RSquared 0.0002598 RAdjust -0.0002484 P-værdi: 0.475 ""
#Ikke statistisk signifikant tæt på 0.5 og lav forklaringsgrad "R"
summary(lmalder)
#RSquared 0.03626 RAdjust 0.03577 P-værdi: < 2e-16 "***"
#Rigtig høj statistisk signifikans, men forklarer kun ca. 3,6% af variationen i prisprkvm
summary(lmejerudg)
#Rsquared 0.1082 Radjust 0.1078 P-værdi: < 2e-16 "***"
#Rigtig høj statistisk signifikans, og den bedste af modellerne med 10,8%. ejerudg forklarer altså 10,8%
#af variationen i prisprkvm.

#Ejerudgiften pr. måned er altså den variabel der forklarer pris_pr_kvm bedst
#Den forklarer 10,8% af af variationen i prisprkvm

#laver nyt sæt kun med vores lm variabler
kor_kandidater <- kandidatersub[, c(
  "pris_pr_kvm",
  "kvm_num",
  "grund_num",
  "vaer_num",
  "alder_num",
  "ejerudg_num"
)]
#laver korrelationstabel mellem alle variabler
cor(
  kor_kandidater,
  use = "complete.obs"
)

#laver matrixen mellem variablerne
kor_matrix <- cor(
  kor_kandidater,
  use = "complete.obs"
)

install.packages("corrplot")
library(corrplot)

#Bruger corrplot til at gøre den visuel
#vælger matrix, vil have farver, typeupper for ikke få samme tal 2 gange både over og under diag
#addcoef.col tal sort, tl.col variabelnavne, tl.srt 45grader variabel øverst så de kan læses. 
corrplot(
  kor_matrix,
  method = "color",
  type = "upper",
  addCoef.col = "black",
  tl.col = "black",
  tl.srt = 45
)

#få variable har indbyrdes lineære sammenhænge. Tydeligst mellem kvm og værelser 0,71. 
#Større boliger=Flere værelser. 
#kvm og ejerudgift på 0,35 også rimelig højt. 
#De øvrige korrelationer er relativt lave.

#Opgave 2.4 – Korrelation og lineær regression
#Forklar den teoretiske sammenhæng mellem korrelation og simple lineær regression.

#Korrelation beskriver retningen for udviklingen mellem y og x altså >0 y og x udvikler sig positivt sammen
#<0 x udvikler sig fx positivt mens y udvikler sig negativt. Der er stadig en sammenhæng hvis den fx. er -0.8 det betyder bare de udvikler sig modsat hinadne
#lm beskriver hvordan y ændrer sig når x ændrer sig

#Fx. vores cor mellem ejerudg og prisprkvm
#r = 0,329 korrelationen Den siger når ejerudg(x) er højere er prisprkvm(y) også ofte højere
#r² ≈ 0,108 #korrelationen^2 
#R² ≈ 0,108 #lineære regression Ejerudg(x) forklarer 10,8% af den udvikling der sker i prisprkvm(y)
#Så y prisprkvm stiger. så forklarer ejerudg 10,8%. af stigningen.
#Alt udover 89,2% det er andre faktorer der er skyld i stigningen.
