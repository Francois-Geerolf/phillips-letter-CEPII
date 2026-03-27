library(tidyverse)
library(curl)
library(scales)
load("phillips.RData")

figure1 <- phillips %>%
  select(date, variable, value) %>%
  filter(variable %in% c("GDPDEF", "UNRATE")) %>%
  spread(variable, value) %>%
  filter(date %>% month %% 3 == 1) %>%
  mutate(`Inflation (%)` = round((GDPDEF/lag(GDPDEF, n = 4) - 1), 3),
         `Taux de Chômage (%)` = UNRATE/100) %>%
  filter(date <= as.Date("2020-01-01")) %>%
  mutate(period = case_when(date <= as.Date("1971-08-15") ~ "1948–1971 (Bretton Woods: $35 per ounce of gold)",
                            TRUE ~ "1971–2020 (Flexible exchange rate regime)")) %>%
  select(date, period, `Taux de Chômage (%)`, `Inflation (%)`) %>%
  filter(!is.na(`Taux de Chômage (%)`))
write.csv(figure1, file = "figure1.csv")

figure1 %>%
  ggplot(.) + theme_minimal() + 
  geom_point(aes(x = `Taux de Chômage (%)`, y = `Inflation (%)`, color = period)) + 
  xlab("Unemployment Rate (%)") + ylab("Inflation (%)") +
  scale_x_continuous(breaks = 0.01*seq(-10, 10, 1),
                     labels = scales::percent_format(accuracy = 1)) +
  scale_y_continuous(breaks = 0.01*seq(-20, 20, 1),
                     labels = scales::percent_format(accuracy = 1)) +
  scale_color_viridis_d(option="C", name = "Period", begin = 0.15, end = 0.85)+
  stat_smooth(aes(x = `Taux de Chômage (%)`, y = `Inflation (%)`, color = period), linetype=2, method="lm") + 
  theme(legend.title = element_blank(),
        legend.position = c(0.23, 0.9))


ggsave("figure1.png", width = 1.25*6, height = 1.25*3.375, bg = "white")
ggsave("figure1.pdf", width = 1.25*6, height = 1.25*3.375)
