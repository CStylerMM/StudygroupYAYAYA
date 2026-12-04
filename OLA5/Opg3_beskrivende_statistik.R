# ============================================================
# OLA 5 - Opgave 3.2: - Beskrivende statistik
# ============================================================
# Indlæse opgave 3 samt pakker
library(ggplot2)
source("Opgave 3.R")

# ------------------------------------------------------------
# 0. Subsette opgave 3 data, til plot data
# ------------------------------------------------------------
var_plot_data <- data_sub_clm
# Lave til char så de kan overskrives
var_plot_data$svar <- as.character(var_plot_data$svar)

# Samle i positiv, neutral og negativ
var_plot_data[var_plot_data$svar == "Meget dårlige" | 
                var_plot_data$svar == "Dårlige", 1] <- "Meget dårlige/dårlige"
var_plot_data[var_plot_data$svar == "Meget gode" | 
                var_plot_data$svar == "Gode", 1] <- "Meget gode/gode"

# Tilbage som factor
var_plot_data$svar <- factor(var_plot_data$svar,
                            levels = c("Meget dårlige/dårlige", "Neutrale", "Meget gode/gode"),
                            ordered = TRUE)

#### --- Balance --- ####
ggplot(var_plot_data, aes(x = svar, y = balance, fill = svar)) + 
  stat_summary(fun = mean, geom = "col") +
  stat_summary(fun = mean, geom = "text",
               aes(label = paste0(format(round(after_stat(y)), big.mark = ".", decimal.mark = ",", trim = TRUE), " t.kr.")),
               vjust = -0.5, size = 4.5) +
  theme_minimal() +
  theme(plot.title = element_text(size = 20),
        axis.text.x = element_text(size = 12),
        axis.title.x = element_text(size = 15, vjust = -0.75),
        axis.text.y = element_text(size = 12),
        axis.title.y = element_text(size = 15),
        plot.caption = element_text(size = 10, face = "italic"),
        legend.position = "none") +
  scale_y_continuous(labels = label_number(big.mark = ".", decimal.mark = ","),
                     expand = expansion(mult = c(0, 0.1))) +
  scale_x_discrete(limits = c("Meget gode/gode", "Neutrale", "Meget dårlige/dårlige")) +
  scale_fill_manual(values = c("Meget gode/gode" = "palevioletred3",
                               "Neutrale" = "palevioletred2",
                               "Meget dårlige/dårlige" = "pink")) +
  labs(y = "Gns. balancesum (1.000 kr.)",
       x = "Anser lånemuligheder som",
       title = "Virksomheder med høj gns. balancesum, ser mere positivt på lånemuligheder",
       caption = "Kilde: Fiktiv data & Egne beregninger")



#### --- Soliditetsgrad --- ####
ggplot(var_plot_data, aes(x = svar, soliditet, fill = svar)) + 
  stat_summary(fun = mean, geom = "col") +
  theme_minimal() +
  theme(plot.title = element_text(size = 20),
        axis.text.x = element_text(size = 12),
        axis.title.x = element_text(size = 15, vjust = -0.75),
        axis.text.y = element_text(size = 12),
        axis.title.y = element_text(size = 15),
        plot.caption = element_text(size = 10, face = "italic"),
        legend.position = "none") +
  scale_x_discrete(limits = c("Meget gode/gode", "Neutrale", "Meget dårlige/dårlige")) +
  scale_fill_manual(values = c("Meget gode/gode" = "palevioletred3",
                               "Neutrale" = "palevioletred2",
                               "Meget dårlige/dårlige" = "pink")) +
  scale_y_continuous(labels = label_number(suffix = " %")) +
  labs(x = "Anser lånemuligheder som",
       y = "Soliditetsgrad",
       title = "Virksomheder med en højere soliditetsgrad, ser mere positivt på lånemulighederne",
       caption = "Kilde: Fiktiv data & Egne beregninger")



#### --- Afkastning --- ####
ggplot(var_plot_data, aes(x = svar, afkast20, fill = svar)) + 
  stat_summary(fun = mean, geom = "col") +
  theme_minimal() +
  theme(plot.title = element_text(size = 20),
        axis.text.x = element_text(size = 12),
        axis.title.x = element_text(size = 15, vjust = -0.75),
        axis.text.y = element_text(size = 12),
        axis.title.y = element_text(size = 15),
        plot.caption = element_text(size = 10, face = "italic"),
        legend.position = "none") +
  scale_y_continuous(labels = label_number(suffix = " %")) +
  scale_x_discrete(limits = c("Meget gode/gode", "Neutrale", "Meget dårlige/dårlige")) +
  scale_fill_manual(values = c("Meget gode/gode" = "palevioletred3",
                               "Neutrale" = "palevioletred2",
                               "Meget dårlige/dårlige" = "pink")) +
  labs(y = "Afkastningsgrad",
       x = "Anser lånemulighederne som",
       title = "Det er intet overordnet mønster mellem afkastningsgraden og virksomheders syn på lånemulighederne")



#### --- Likviditet --- ####
ggplot(var_plot_data, aes(x = svar, likviditet, fill = svar)) + 
  stat_summary(fun = mean, geom = "col") +
  theme_minimal() +
  theme(plot.title = element_text(size = 20),
        axis.text.x = element_text(size = 12),
        axis.title.x = element_text(size = 15, vjust = -0.75),
        axis.text.y = element_text(size = 12),
        axis.title.y = element_text(size = 15),
        plot.caption = element_text(size = 10, face = "italic"),
        legend.position = "none") +
  scale_y_continuous(labels = label_number(suffix = " %")) +
  scale_x_discrete(limits = c("Meget gode/gode", "Neutrale", "Meget dårlige/dårlige")) +
  scale_fill_manual(values = c("Meget gode/gode" = "palevioletred3",
                               "Neutrale" = "palevioletred2",
                               "Meget dårlige/dårlige" = "pink")) +
  labs(x = "Anser lånemuligheder som",
       y = "Likviditetsgrad",
       title = "Det er intet overordnet mønster mellem likviditet og virksomheders syn på lånemulighederne",
       caption = "Kilde: Fiktiv data & Egne beregninger")



#### --- Alder --- ####
ggplot(var_plot_data, aes(x = svar, alder, fill = svar)) + 
  stat_summary(fun = mean, geom = "col") +
  theme_minimal() +
  theme(plot.title = element_text(size = 20),
        axis.text.x = element_text(size = 12),
        axis.title.x = element_text(size = 15, vjust = -0.75),
        axis.text.y = element_text(size = 12),
        axis.title.y = element_text(size = 15),
        plot.caption = element_text(size = 10, face = "italic"),
        legend.position = "none") +
  scale_y_continuous(labels = label_number(suffix = " år")) +
  scale_y_continuous(labels = label_number(suffix = " %")) +
  scale_x_discrete(limits = c("Meget gode/gode", "Neutrale", "Meget dårlige/dårlige")) +
  scale_fill_manual(values = c("Meget gode/gode" = "palevioletred3",
                               "Neutrale" = "palevioletred2",
                               "Meget dårlige/dårlige" = "pink")) +
  labs(x = "Anser lånemuligheder som",
       y = "Virksomhedens alder",
       title = "Ældre virksomheder ser mere positivt på lånemulighederne",
       caption = "Kilde: Fiktiv data & Egne beregninger")



#### --- Gearing --- ####
ggplot(var_plot_data, aes(x = svar, gearing, fill = svar)) + 
  stat_summary(fun = mean, geom = "col") +
  theme_minimal() +
  theme(plot.title = element_text(size = 20),
        axis.text.x = element_text(size = 12),
        axis.title.x = element_text(size = 15, vjust = -0.75),
        axis.text.y = element_text(size = 12),
        axis.title.y = element_text(size = 15),
        plot.caption = element_text(size = 10, face = "italic"),
        legend.position = "none") +
  scale_y_continuous(labels = label_number(suffix = " %")) +
  scale_x_discrete(limits = c("Meget gode/gode", "Neutrale", "Meget dårlige/dårlige")) +
  scale_fill_manual(values = c("Meget gode/gode" = "palevioletred3",
                               "Neutrale" = "palevioletred2",
                               "Meget dårlige/dårlige" = "pink")) +
  labs(x = "Anser lånemuligheder som",
       y = "Gearing",
       title = "Generelt kigger virksomheder med lavere gearing mere positivt på deres lånemuligheder",
       caption = "Kilde: Fiktiv data & Egne beregninger")



#### --- Ansatte --- ####
ggplot(var_plot_data, aes(x = svar, ansatte, fill = svar)) + 
  stat_summary(fun = mean, geom = "col") +
  theme_minimal() +
  theme(plot.title = element_text(size = 20),
        axis.text.x = element_text(size = 12),
        axis.title.x = element_text(size = 15, vjust = -0.75),
        axis.text.y = element_text(size = 12),
        axis.title.y = element_text(size = 15),
        plot.caption = element_text(size = 10, face = "italic"),
        legend.position = "none") +
  scale_x_discrete(limits = c("Meget gode/gode", "Neutrale", "Meget dårlige/dårlige")) +
  scale_fill_manual(values = c("Meget gode/gode" = "palevioletred3",
                               "Neutrale" = "palevioletred2",
                               "Meget dårlige/dårlige" = "pink")) +
  labs(x = "Anser lånemuligheder som",
       y = "Antal ansatte",
       title = "Generelt kigger virksomheder med flere ansatte, mere positivt på deres lånemuligheder",
       caption = "Kilde: Fiktiv data & Egne beregninger")
