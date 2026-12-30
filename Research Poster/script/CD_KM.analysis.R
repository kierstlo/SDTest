
#Kaplan-Meier Analysis of Census Division x UNOS from Connecting_Data_GEOID dataset

library(dplyr)
library(readr)
library(ggplot2)
library(survival)
library(survminer)
library(ggfortify)

source("UNOS_WDRD.merge1.R")
source("UNOS_WDRD.merge2.R")

#Creating a column connecting the 9 census divisions to their respective state
UNOSxWood.clean <- UNOSxWood.clean %>%
  mutate(
    Census_Division = as.character(state.division[match(state, state.abb)])
  )

table(UNOSxWood.clean$Census_Division, useNA = "ifany")

## Kaplan Meier Analysis 

### Definition of Status & Time
UNOSxWood.clean$death <- ifelse((UNOSxWood.clean$COMPOSITE_DEATH_DPTX > UNOSxWood.clean$PX_STAT_DPTX) | is.na(UNOSxWood.clean$COMPOSITE_DEATH_DPTX), 0,1)

UNOSxWood.clean$LAST_DPTX <- ifelse(
  !is.na(UNOSxWood.clean$death),
  pmin(UNOSxWood.clean$PX_STAT_DPTX, UNOSxWood.clean$COMPOSITE_DEATH_DPTX, na.rm = TRUE),
  NA)

### UNOS/Census Division KM Analysis & Log-rank Test for 1,6 & 10 years

Censuskm <- survfit(
  Surv(
    time = LAST_DPTX,
    event = death
  ) ~ Census_Division, data = UNOSxWood.clean
)

summary(Censuskm, times = 365.2422*c(1,6,10))

Census_logrank <- survdiff(
  Surv(
    time = LAST_DPTX, 
    event = death
  ) ~ Census_Division, data = UNOSxWood.clean
)

Census_logrank

Census_plot <- fortify(Censuskm) |> 
  ggplot(aes(x = time / 365.2422, y = surv)) +
  geom_step(aes(color = strata)) +
  
  scale_x_continuous(breaks = seq(0, 50, 10)) +
  scale_y_continuous(labels = scales::percent) +
  scale_fill_brewer(
    type = "qual", palette = "Set3",
    aesthetics = c("color", "fill"), name = ""
  ) +
  theme(legend.position = "bottom") +
  labs(x = "Years since transplant", y = "Surviving percent (patients)") 
print(Census_plot)

ggsave("Census-surv-km.pdf",
       plot = Census_plot,
       width = 10,
       height = 8,
       units = "in")
