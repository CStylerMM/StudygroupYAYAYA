# OLA 2 - Opgave 2

library(dkstat)
library(tidyr)
library(ggplot2)

#### Opgave 2.1 – Opdatering af DI's forbrugertillidsindikator ####
#Opdatér DI’s forbrugertillidsindikator med data frem til og med 2023 fra artiklen ”Forbruget
#fortsætter fremgangen i 2016” (Baum, 2016). Lav vurdering af om forbrugertillidsindikatoren fra DI
#fortsat er bedre end forbrugertillidsindikatoren fra DST. (Hint: I bliver nødt til at nærlæse bilaget for
#DI-FTI for at finde starttidspunktet for estimationen, spørgsmålene, samt tabel, der sammenligner
#FTI og DI-FTI)

#KONKLUSION: DI-FTI er stadig bedre end DST's indikator. Med data til 2026K3 har DI-FTI R² = 0,37 og DST 0,25.
#Baum fik 0,54 og 0,42, så begge forklarer mindre i dag, men rækkefølgen holder i alle udsnit vi har prøvet
#lm_di: realvækst = 2,244 + 0,185 * DI-FTI. lm_dst: realvækst = 1,440 + 0,153 * DST FTI

#for at beregne den årlige realvækst henter vi husholdningernes forbrug fra NKH1
nkh1_meta <- dst_meta(table = "NKH1", lang = "da")

df_forbrug <- dst_get_data(
  table = "NKH1",
  TRANSAKT = "P.31 Husholdningernes forbrugsudgifter",
  PRISENHED = "2020-priser, kædede værdier",
  SÆSON = "Sæsonkorrigeret",
  Tid = "*",
  meta_data = nkh1_meta,
  lang = "da"
)

df_forbrug <- df_forbrug[order(df_forbrug$TID), ]
head(df_forbrug, 1)  #starter 1990K1
tail(df_forbrug, 1)  #slutter 2026K3 (udgivet 20.11.2026, næste udgivelse 22.12.2026)

#derefter laver vi forbruget om til en tidsserie og regner væksten i forhold til samme kvartal året før
ts_forbrug <- ts(df_forbrug$value, start = c(1990, 1), frequency = 4)
vaekst <- (exp(diff(log(as.numeric(ts_forbrug)), lag = 4)) - 1) * 100
ts_realvaekst <- ts(vaekst, start = c(1991, 1), frequency = 4)

#nu kan vi starte i 2000K1, ligesom DI
ts_realvaekst_fra2000 <- window(ts_realvaekst, start = c(2000, 1))
end(ts_realvaekst_fra2000)  #seneste kvartal med vækst: 2026K3

#for at finde spørgsmålene bag indikatorerne henter vi forbrugertilliden fra FORV1
forv1_meta <- dst_meta(table = "FORV1", lang = "da")
forv1_meta[[3]]$INDIKATOR  #spørgsmålene F1 til F13

#derefter henter vi de seks spørgsmål, som DI-FTI og DST FTI bygger på
forv1_query <- list(
  INDIKATOR = c(
    "Familiens økonomiske situation i dag, sammenlignet med for et år siden",
    "Familiens økonomiske  situation om et år, sammenlignet med i dag",
    "Danmarks økonomiske situation i dag, sammenlignet med for et år siden",
    "Danmarks økonomiske situation om et år, sammenlignet med i dag",
    "Anskaffelse af større forbrugsgoder, fordelagtigt for øjeblikket",
    "Anskaffelse af større forbrugsgoder, inden for de næste 12 mdr."
  ),
  Tid = "*"
)

df_tillid_raa <- dst_get_data(
  table = "FORV1",
  query = forv1_query,
  meta_data = forv1_meta,
  lang = "da"
)

#pivot_wider fra tidyr sætter hvert spørgsmål i sin egen kolonne
df_tillid_raa <- df_tillid_raa[order(df_tillid_raa$TID), ]
df_tillid_bred <- pivot_wider(df_tillid_raa, names_from = INDIKATOR, values_from = value)
df_tillid_bred <- df_tillid_bred[df_tillid_bred$TID >= as.Date("2000-01-01"), ]

ncol(df_tillid_bred) - 1  #6 spørgsmål

#for at lave de to indikatorer vælger vi spørgsmålene ud fra deres kode (mellemrummet gør, at "F1 " ikke fanger "F10 ")
kol <- colnames(df_tillid_bred)
#^ betyder "starter med", og | betyder "eller"
di_kol <- grepl("^(F2|F4|F9|F10) ", kol)
dst_kol <- grepl("^(F2|F3|F4|F5|F9) ", kol)

sum(di_kol)  #4
sum(dst_kol)  #5

#først regner vi de to indikatorer for hver måned
df_tillid_md <- data.frame(
  TID = df_tillid_bred$TID,
  di_fti = rowMeans(df_tillid_bred[, di_kol]),
  dst_fti = rowMeans(df_tillid_bred[, dst_kol])
)

#derefter giver vi hver måned sit kvartal: januar-marts = år + 0, april-juni = år + 0.25 osv.
#%/% er heltalsdivision, så (måned - 1) %/% 3 giver 0, 1, 2 eller 3
df_tillid_md$kvartal <- as.numeric(format(df_tillid_md$TID, "%Y")) +
  (as.numeric(format(df_tillid_md$TID, "%m")) - 1) %/% 3 / 4

#nu kan vi lave kvartalsgennemsnit. Et kvartal, hvor ikke alle tre måneder er udgivet endnu, kommer også med
#det er vigtigt, fordi det seneste kvartal er det, vi skal forudsige
df_fti_kvartal <- aggregate(cbind(di_fti, dst_fti) ~ kvartal, data = df_tillid_md, FUN = mean)
df_fti_kvartal$antal_md <- aggregate(di_fti ~ kvartal, data = df_tillid_md, FUN = length)$di_fti

tail(df_fti_kvartal, 3)  #2026K4 bygger kun på oktober og november (antal_md = 2), december udgives 21.12.2026

df_vaekst_kvartal <- data.frame(
  kvartal = round(as.numeric(time(ts_realvaekst_fra2000)), 2),
  realvaekst = as.numeric(ts_realvaekst_fra2000)
)

#nu kan vi merge tillid (x) og vækst (y), så hver række er ét kvartal (2000.00 = 2000K1, 2000.25 = 2000K2 osv.)
df_fti_vaekst <- merge(df_fti_kvartal, df_vaekst_kvartal, by = "kvartal")

head(df_fti_vaekst, 3)
tail(df_fti_vaekst, 3)  #107 kvartaler, 2000K1 til 2026K3

#laver fx 2026.5 om til teksten "2026K3"
kvartal_tekst <- function(k) {
  paste0(floor(k), "K", round((k - floor(k)) * 4) + 1)
}

seneste <- max(df_fti_vaekst$kvartal)
seneste_tekst <- kvartal_tekst(seneste)
seneste_tekst  #2026K3

#derefter laver vi to simple lineære regressioner, én for hver indikator
lm_di <- lm(realvaekst ~ di_fti, data = df_fti_vaekst)
lm_dst <- lm(realvaekst ~ dst_fti, data = df_fti_vaekst)

summary(lm_di)
summary(lm_dst)

#for at sammenligne med DI's tabel laver vi en funktion, der regner R2 og korrelation på et udsnit af data
baum_tabel <- function(test) {
  data.frame(
    Maal = c("Forklaringsgrad (R2)", "Korrelation"),
    DI_FTI = round(c(summary(lm(realvaekst ~ di_fti, data = test))$r.squared,
                     cor(test$di_fti, test$realvaekst)), 2),
    FTI = round(c(summary(lm(realvaekst ~ dst_fti, data = test))$r.squared,
                  cor(test$dst_fti, test$realvaekst)), 2)
  )
}

#DI's egne tal for 2000K1-2016K2
df_baum_original <- data.frame(
  Maal = c("Forklaringsgrad (R2)", "Korrelation"),
  DI_FTI = c(0.54, 0.73),
  FTI = c(0.42, 0.65)
)

#nu kan vi regne vores tal på DI's periode, på perioden til og med 2023K4 og på alle data
df_r2_kor_baum_periode <- baum_tabel(df_fti_vaekst[df_fti_vaekst$kvartal <= 2016.25, ])
df_r2_kor_til2023 <- baum_tabel(df_fti_vaekst[df_fti_vaekst$kvartal <= 2023.75, ])
df_r2_kor_alle_kvartaler <- baum_tabel(df_fti_vaekst)

nrow(df_fti_vaekst[df_fti_vaekst$kvartal <= 2016.25, ])  #66
nrow(df_fti_vaekst[df_fti_vaekst$kvartal <= 2023.75, ])  #96

df_baum_original
df_r2_kor_baum_periode
df_r2_kor_til2023
df_r2_kor_alle_kvartaler

#for at se, hvad der trækker forklaringsgraden ned, regner vi R2 og korrelation på fire delperioder
r2_kor_udsnit <- function(test, navn) {
  data.frame(
    Udsnit = navn,
    Kvartaler = nrow(test),
    R2_DI = round(summary(lm(realvaekst ~ di_fti, data = test))$r.squared, 2),
    R2_DST = round(summary(lm(realvaekst ~ dst_fti, data = test))$r.squared, 2),
    Kor_DI = round(cor(test$di_fti, test$realvaekst), 2),
    Kor_DST = round(cor(test$dst_fti, test$realvaekst), 2)
  )
}

df_alle <- df_fti_vaekst
df_foer_corona <- df_fti_vaekst[df_fti_vaekst$kvartal <= 2019.75, ]
df_uden_krise <- df_fti_vaekst[df_fti_vaekst$kvartal < 2020 | df_fti_vaekst$kvartal > 2022.75, ]
df_efter_krise <- df_fti_vaekst[df_fti_vaekst$kvartal >= 2023, ]

df_r2_kor_udsnit <- rbind(
  r2_kor_udsnit(df_alle, paste0("Alle data, 2000K1-", seneste_tekst)),
  r2_kor_udsnit(df_foer_corona, "Før Corona, 2000K1-2019K4"),
  r2_kor_udsnit(df_uden_krise, "Uden 2020K1-2022K4"),
  r2_kor_udsnit(df_efter_krise, "Kun 2023K1 og frem")
)
df_r2_kor_udsnit

nrow(df_alle) - nrow(df_uden_krise)  #12 kvartaler

#til sidst laver vi plottet: søjler er årlig realvækst (højre akse), linjer er de to indikatorer (venstre akse)
skala <- 4  #højre akse er venstre akse delt med 4

ggplot(df_fti_vaekst, aes(x = kvartal)) +
  geom_bar(aes(y = realvaekst * skala), stat = "identity", fill = "hotpink") +
  geom_line(aes(y = dst_fti, color = "DST FTI"), linewidth = 0.8, linetype = "14", lineend = "round") +
  geom_line(aes(y = di_fti, color = "DI-FTI"), linewidth = 0.8) +
  geom_vline(xintercept = 2016.25, linetype = "dotted") +
  scale_x_continuous(expand = c(0, 0), breaks = seq(2000, floor(seneste), by = 1)) +
  scale_y_continuous(name = "Nettotal", sec.axis = sec_axis(~ . / skala, name = "Pct.")) +
  scale_color_manual(values = c("DI-FTI" = "blue", "DST FTI" = "black")) +
  labs(x = "Årstal", color = NULL,
       title = "DI-FTI følger privatforbruget bedre end DST FTI",
       subtitle = paste0("Tillidsindikatorer og årlig realvækst, 2000K1-", seneste_tekst, ". Søjler: årlig realvækst i pct. Prikket linje er 2016K2"),
       caption = paste0("Forklaringsgrad (R2): DI-FTI ", round(summary(lm_di)$r.squared, 2),
                        ", DST FTI ", round(summary(lm_dst)$r.squared, 2),
                        ".\nKilde: Danmarks Statistik (FORV1, NKH1) og egne beregninger")) +
  theme_bw() +
  theme(legend.position = "top",
        panel.background = element_rect(fill = "lightgrey"),
        legend.key = element_rect(fill = "lightgrey"),
        legend.text = element_text(size = 20),
        legend.key.width = unit(2, "cm"),
        axis.title.y = element_text(angle = 0),
        axis.title.y.right = element_text(angle = 0),
        plot.title = element_text(size = 20),
        plot.subtitle = element_text(size = 15),
        plot.caption = element_text(size = 10),
        axis.title = element_text(size = 15),
        axis.text = element_text(size = 8))


#### Opgave 2.2 – Forudsigelser af forbruget ####
#Beregn/forudsig den årlige realvækst i husholdningernes forbrugsudgift for 3. kvartal 2023 med
#henholdsvis DI’s forbrugertillidsindikator og forbrugertillidsindikatoren fra DST.

#KONKLUSION: DI-FTI forudsiger -0,76% i 2026K4 og DST FTI -1,35%. Begge siger fald,
#men 95%-intervallet går fra ca. -5% til +3,6%, så usikkerheden er stor
#vi forudsiger altid det første kvartal efter den seneste kendte vækst, så koden følger med, når DST udgiver nyt
#vækst kendes til og med 2026K3, så vi forudsiger 2026K4 ud fra tilliden i oktober og november
naeste_kvartal <- seneste + 0.25
naeste_tekst <- kvartal_tekst(naeste_kvartal)
naeste_tekst  #2026K4

df_x_naeste <- df_fti_kvartal[df_fti_kvartal$kvartal == naeste_kvartal, ]
df_x_naeste  #antal_md viser, hvor mange måneders tillid forudsigelsen bygger på

#derefter bruger vi predict(), som sætter tilliden ind i hver model
pred_di_naeste <- predict(lm_di, newdata = df_x_naeste)
pred_dst_naeste <- predict(lm_dst, newdata = df_x_naeste)
pred_di_naeste  #-0,76
pred_dst_naeste  #-1,35


#nu kan vi se usikkerheden med et 95 pct. prediktionsinterval
predict(lm_di, newdata = df_x_naeste, interval = "prediction")
predict(lm_dst, newdata = df_x_naeste, interval = "prediction")

#opgaven spørger til 2023K3. Vi estimerer modellerne kun på data til 2023K2 og forudsiger 2023K3, hvor facit findes
#så kan vi både svare på opgaven og se, hvor godt metoden rammer
df_til_2023 <- df_fti_vaekst[df_fti_vaekst$kvartal <= 2023.25, ]
nrow(df_til_2023)  #94

model_di_2023 <- lm(realvaekst ~ di_fti, data = df_til_2023)
model_dst_2023 <- lm(realvaekst ~ dst_fti, data = df_til_2023)

df_x_2023k3 <- df_fti_vaekst[df_fti_vaekst$kvartal == 2023.5, ]
pred_di_2023 <- predict(model_di_2023, newdata = df_x_2023k3)
pred_dst_2023 <- predict(model_dst_2023, newdata = df_x_2023k3)
facit_2023 <- df_x_2023k3$realvaekst

df_forudsagt_vs_facit <- data.frame(
  Model = c("DI-FTI", "DST FTI"),
  Forudsagt = round(c(pred_di_2023, pred_dst_2023), 2),
  Facit = round(facit_2023, 2),
  Afvigelse = round(c(pred_di_2023, pred_dst_2023) - facit_2023, 2)
)
df_forudsagt_vs_facit


#### Opgave 2.3 – Salg resten af året ####
#Med afsæt i jeres forudsigelse fra opgave 2.2, ville I så være bekymrede for virksomhedernes salg
#til hr. og fru Danmark resten af året. Giv en uddybende forklaring på jeres svar.

#KONKLUSION: Nej, vi er ikke bekymrede. Modellen siger fald i 2026K4, men den har gættet ca. 3 procentpoint for lavt
#de seneste fire kvartaler, hvor den faktiske vækst lå mellem 1,81 % og 2,69 %. Forudsigelsen bygger også kun på to måneders tillid

#for at vurdere forudsigelsen ser vi først på væksten de seneste kvartaler
tail(df_fti_vaekst[, c("kvartal", "realvaekst")], 4)

#derefter ser vi, om modellen de seneste kvartaler har gættet for lavt eller for højt (afvigelse = faktisk minus gæt)
seneste_kvartaler <- df_fti_vaekst$kvartal %in% tail(df_fti_vaekst$kvartal, 4)
df_seneste_gaet <- data.frame(
  kvartal = df_fti_vaekst$kvartal[seneste_kvartaler],
  faktisk = round(df_fti_vaekst$realvaekst[seneste_kvartaler], 2),
  gaet_di = round(fitted(lm_di)[seneste_kvartaler], 2),
  afvigelse_di = round(resid(lm_di)[seneste_kvartaler], 2)
)
df_seneste_gaet

mean(resid(lm_di)[seneste_kvartaler])  #2,97: modellen har gættet ca. 3 procentpoint for lavt de seneste 4 kvartaler
mean(resid(lm_di)[df_fti_vaekst$realvaekst < 0])  #-1,89: i kvartaler med faldende forbrug gætter den for højt


#### Opgave 2.4 – Prognoser fra DI og Nationalbanken ####
#Hvor stor realvækst i privatforbruget forventer DI og Nationalbanken i deres seneste prognoser?
#Sammenhold deres tal med jeres svar i opgave 2.3.

#KONKLUSION: Vores model giver 1,55% for 2026, 0,25 procentpoint under DI og Nationalbankens 1,8%.
#K4 skal blot vise +0,22% for at året ender på 1,8%
di_prognose <- 1.8  #DI, prognose maj 2026
nb_prognose <- 1.8  #Nationalbanken, prognose 23.09.2026

#for at få et tal for hele året bruger vi de kendte kvartaler og vores forudsigelse for det næste
aar <- floor(naeste_kvartal)
vaekst_kendt <- df_fti_vaekst$realvaekst[floor(df_fti_vaekst$kvartal) == aar]
vaekst_aar <- c(vaekst_kendt, as.numeric(pred_di_naeste))
length(vaekst_aar)  #4: K1-K3 er kendte og K4 er forudsagt

#årsvæksten er cirka gennemsnittet af de fire kvartalers årlige vækst
aarsvaekst_model <- mean(vaekst_aar)

#nu kan vi regne ud, hvad 4. kvartal skal være for at året ender på DI's tal
vaekst_krav <- 4 * di_prognose - sum(vaekst_kendt)

df_aar_kvartaler <- data.frame(
  Kvartal = c(paste0(aar, "K", seq_along(vaekst_kendt)),
              paste0(naeste_tekst, " (forudsigelse)"),
              paste0(naeste_tekst, " (krav for at nå DI)")),
  Vaekst = round(c(vaekst_aar, vaekst_krav), 2)
)
df_aar_kvartaler

df_aarsvaekst_di_nb_model <- data.frame(
  Kilde = c("DI (maj 2026)", "Nationalbanken (23.09.2026)", "Vores model"),
  Aarsvaekst = c(di_prognose, nb_prognose, round(aarsvaekst_model, 2))
)
df_aarsvaekst_di_nb_model

di_prognose - aarsvaekst_model  #0,25 procentpoint under DI

#Gemmer data til opgave 3 og 4
saveRDS(df_fti_kvartal, "Portefølje/OLA2/df_fti_kvartal.rds")
saveRDS(df_fti_vaekst, "Portefølje/OLA2/df_fti_vaekst.rds")
