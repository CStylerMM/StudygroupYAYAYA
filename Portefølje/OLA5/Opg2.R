# graf til opgave 2: prisændringer #
library(tidyverse)
df_priser <- read_csv("OLA5/priser.csv")

df_priser <- dbGetQuery(con, "
  SELECT b.carid, b.soegning, p.pris, p.prisid
  FROM pris p JOIN biler b ON b.carid = p.carid
  WHERE b.soegning IS NOT NULL")


# der kommer kun en ny prisrække, når prisen ændrer sig
## så biler med mere end én række har fået ny pris
df_ændring <- df_priser %>%
  group_by(carid, soegning) %>%
  arrange(prisid, .by_group = TRUE) %>%
  filter(n() > 1) %>%
  summarise(første = first(pris), seneste = last(pris), .groups = "drop") %>%
  mutate(ændring_pct = (seneste - første) / første * 100,
         retning = ifelse(ændring_pct < 0, "faldet", "steget"))

df_ændring %>% count(retning)    # tallene til teksten

n_faldet <- sum(df_ændring$retning == "faldet")

# graf til opgave 2: hvor mange biler er faldet i pris #
df_ændring %>%
  mutate(model = ifelse(soegning == "soegning_1", "A-Klasse", "CLA-Klasse")) %>%
  count(model, retning) %>%
  ggplot(aes(x = model, y = n, fill = retning)) +
  geom_col(position = "dodge") +
  geom_text(aes(label = n), position = position_dodge(width = 0.9), vjust = -0.4) +
  scale_fill_manual(values = c(faldet = "green", steget = "red")) +
  scale_y_continuous(expand = expansion(mult = c(0, 0.1))) +
  labs(title = paste(n_faldet, "af", nrow(df_ændring), "biler er faldet i pris siden OLA4"),
       x = "", y = "Antal biler", fill = "",
       caption = "Kilde: egne data fra Bilbasen, 17. nov. til 4. dec.") +
  theme_classic()

ggsave("OLA5/graf_prisaendringer.png", width = 8, height = 5, dpi = 300)

df_ændring %>%
  mutate(forskel_kr = seneste - første) %>%
  count(forskel_kr, sort = TRUE) %>%
  head(10)
