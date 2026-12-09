# OLA 2 - Opgave 3

library(ggplot2)

#Indlæser data fra opgave 2 og laver de to modeller igen
df_fti_vaekst <- readRDS("Portefølje/OLA2/df_fti_vaekst.rds")
lm_di <- lm(realvaekst ~ di_fti, data = df_fti_vaekst)
lm_dst <- lm(realvaekst ~ dst_fti, data = df_fti_vaekst)

#### Opgave 3.1 – Modellens forudsigelser ####
#Med udgangspunkt i jeres besvarelse i opgave 2, bedes I beregne jeres estimerede værdier for den
#kvartalsvise årlige vækstrate i husholdningernes forbrug. (hint: I skal gange jeres estimerede
#koefficienter med x-variablene fra den estimerede model).

#KONKLUSION: De estimerede værdier er skæring + hældning * indikator, fx 2,244 + 0,185 * DI-FTI

#for at beregne de estimerede værdier henter vi skæring og hældning fra de to modeller
koef_di <- coef(lm_di)
koef_dst <- coef(lm_dst)

#derefter ganger vi indikatoren med hældningen og lægger skæringen til
df_fti_vaekst$est_di <- koef_di[1] + koef_di[2] * df_fti_vaekst$di_fti
df_fti_vaekst$est_dst <- koef_dst[1] + koef_dst[2] * df_fti_vaekst$dst_fti


round(coef(lm_di), 3)  #2,244 og 0,185
round(coef(lm_dst), 3)  #1,440 og 0,153

df_estimeret_vaekst <- data.frame(
  Kvartal = df_fti_vaekst$kvartal,
  Faktisk = round(df_fti_vaekst$realvaekst, 2),
  Est_DI = round(df_fti_vaekst$est_di, 2),
  Est_DST = round(df_fti_vaekst$est_dst, 2)
)
head(df_estimeret_vaekst)
tail(df_estimeret_vaekst)


#### Opgave 3.2 – Residualer ####
#Med udgangspunkt i jeres besvarelse i opgave 3.1, bedes I beregne residualer for henholdsvis DI’s
#og DST’s forbrugertillidsindikator og plot disse i forhold til jeres forudsagte resultater fra opgave
#3.1 for de to modeller.

#KONKLUSION: DI-modellen afviger typisk med 2,17 procentpoint og DST-modellen med 2,37. De store afvigelser ligger i stribe
#omkring finanskrisen 2008-09, corona 2020-22 og igen fra 2025K3, hvor modellen gætter for lavt

#en residual er det, der faktisk skete, minus det modellen gættede
df_fti_vaekst$res_di <- df_fti_vaekst$realvaekst - df_fti_vaekst$est_di
df_fti_vaekst$res_dst <- df_fti_vaekst$realvaekst - df_fti_vaekst$est_dst


df_residualer <- data.frame(
  Kvartal = df_fti_vaekst$kvartal,
  Faktisk = round(df_fti_vaekst$realvaekst, 2),
  Est_DI = round(df_fti_vaekst$est_di, 2),
  Res_DI = round(df_fti_vaekst$res_di, 2),
  Est_DST = round(df_fti_vaekst$est_dst, 2),
  Res_DST = round(df_fti_vaekst$res_dst, 2)
)
head(df_residualer)
tail(df_residualer)

#nu kan vi plotte residualerne mod modellernes gæt
ggplot(df_fti_vaekst, aes(x = est_di, y = res_di)) +
  geom_point(color = "blue", size = 3) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "black") +
  labs(x = "Estimeret vækst (DI-FTI), pct.", y = "Residual, procentpoint",
       title = "Residualer mod estimerede værdier, DI-FTI",
       caption = paste0("Modellen afviger typisk med ", round(sd(df_fti_vaekst$res_di), 2),
                        " procentpoint.\nKilde: Danmarks Statistik (FORV1, NKH1) og egne beregninger")) +
  theme_classic()

ggplot(df_fti_vaekst, aes(x = est_dst, y = res_dst)) +
  geom_point(color = "hotpink", size = 3) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "black") +
  labs(x = "Estimeret vækst (DST FTI), pct.", y = "Residual, procentpoint",
       title = "Residualer mod estimerede værdier, DST FTI",
       caption = paste0("Modellen afviger typisk med ", round(sd(df_fti_vaekst$res_dst), 2),
                        " procentpoint.\nKilde: Danmarks Statistik (FORV1, NKH1) og egne beregninger")) +
  theme_classic()

#derefter plotter vi residualerne over tid, så vi kan se, om afvigelserne ligger i stribe
ggplot(df_fti_vaekst, aes(x = kvartal)) +
  geom_point(aes(y = res_di, color = "DI-FTI"), size = 3) +
  geom_point(aes(y = res_dst, color = "DST FTI"), size = 3) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "black") +
  scale_color_manual(name = NULL, values = c("DI-FTI" = "blue", "DST FTI" = "hotpink")) +
  labs(x = NULL, y = "Residual, procentpoint",
       title = "Residualer over tid",
       caption = paste0("Modellerne gætter for lavt de seneste fire kvartaler: i snit ", round(mean(tail(df_fti_vaekst$res_di, 4)), 2),
                        " (DI-FTI) og ", round(mean(tail(df_fti_vaekst$res_dst, 4)), 2),
                        " (DST FTI) procentpoint.\nPositiv = faktisk vækst over modellens gæt.\nKilde: Danmarks Statistik (FORV1, NKH1) og egne beregninger")) +
  theme_classic() +
  theme(legend.position = "top")

#til sidst ser vi på kvartaler med afvigelser over 3 procentpoint og på spredningen
df_fti_vaekst[abs(df_fti_vaekst$res_di) > 3, c("kvartal", "realvaekst", "est_di", "res_di")]
df_fti_vaekst[abs(df_fti_vaekst$res_dst) > 3, c("kvartal", "realvaekst", "est_dst", "res_dst")]

sd(df_fti_vaekst$res_di)  #2,17
sd(df_fti_vaekst$res_dst)  #2,37
sd(df_fti_vaekst$realvaekst)  #2,74: til sammenligning svinger selve væksten


#### Opgave 3.3 – RSS og TSS ####
#Med udgangspunkt i jeres besvarelse i opgave 3.1, bedes I beregne residualer for henholdsvis DI’s
#og DST’s forbrugertillidsindikator og plot disse i forhold til jeres forudsagte resultater fra opgave
#3.1 for de to modeller.

#KONKLUSION: RSS er 499,5 for DI og 593,2 for DST. TSS er 795,4

#RSS er alle modellens afvigelser i anden og lagt sammen
#TSS er alle udsving i væksten omkring dens gennemsnit i anden og lagt sammen
rss_di <- sum(df_fti_vaekst$res_di^2)
rss_dst <- sum(df_fti_vaekst$res_dst^2)
tss <- sum((df_fti_vaekst$realvaekst - mean(df_fti_vaekst$realvaekst))^2)


df_rss_tss <- data.frame(
  Maal = c("RSS (modellens afvigelser)", "TSS (udsving i væksten)"),
  DI = round(c(rss_di, tss), 1),
  DST = round(c(rss_dst, tss), 1)
)
df_rss_tss


#### Opgave 3.4 – Forklaringsgraden ####
#Opstil ligningen for forklaringsgraden og brug denne til at beregne forklaringsgraden for jeres
#model i opgave 2.

#KONKLUSION: R² = 1 - 499,5 / 795,4 = 0,37 for DI og 1 - 593,2 / 795,4 = 0,25 for DST. Samme tal som summary(lm)

#R2 = 1 - RSS / TSS viser, hvor stor en del af udsvingene modellen fjerner
r2_di <- 1 - rss_di / tss
r2_dst <- 1 - rss_dst / tss


df_forklaringsgrad <- data.frame(
  Model = c("DI-FTI", "DST FTI"),
  RSS = round(c(rss_di, rss_dst), 1),
  TSS = round(c(tss, tss), 1),
  R2 = round(c(r2_di, r2_dst), 2)
)
df_forklaringsgrad
