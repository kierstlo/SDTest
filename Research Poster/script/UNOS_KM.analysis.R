#Kaplan-Meier Analysis of UNOS Divisions from Connecting_Data_GEOID dataset

library(dplyr)
library(readr)
library(ggplot2)
library(survival)
library(survminer)
library(ggfortify)

source("UNOS_WDRD.merge2.R")

## Kaplan Meier Analysis 

### Definition of Status & Time
UNOSxWood.clean$death <- ifelse((UNOSxWood.clean$COMPOSITE_DEATH_DPTX > UNOSxWood.clean$PX_STAT_DPTX) | is.na(UNOSxWood.clean$COMPOSITE_DEATH_DPTX), 0,1)

UNOSxWood.clean$LAST_DPTX <- ifelse(
  !is.na(UNOSxWood.clean$death),
  pmin(UNOSxWood.clean$PX_STAT_DPTX, UNOSxWood.clean$COMPOSITE_DEATH_DPTX, na.rm = TRUE),
  NA)

### UNOS Regionalization KM Analysis & log-rank test for 1,6 & 10 years

Unosregion_km <- survfit(
  Surv(
    time = LAST_DPTX,
    event = death
  ) ~ REGION, data = UNOSxWood.clean
)

summary(Unosregion_km,times = 365.2422*c(1,6,10))

Unosregion_logrank <- survdiff(
  Surv(
    time = LAST_DPTX,
    event = death
  ) ~ REGION, data = UNOSxWood.clean
)

Unosregion_logrank

Unosregion_plot <- fortify(Unosregion_km) |> 
  ggplot(aes(x = time / 365.2422, y = surv)) +
  geom_step(aes(color = strata)) +
  scale_x_continuous(breaks = seq(0, 50, 10)) +
  scale_y_continuous(labels = scales::percent) +
  scale_color_viridis_d(
    option = "viridis",
    name = "",
    end = 0.9
  ) +
  theme(legend.position = "bottom") +
  labs(
    x = "Years since transplant",
    y = "Surviving percent (patients)"
  )

print(Unosregion_plot)

ggsave(
  "Unosregion-surv-km.pdf",
  plot = Unosregion_plot,
  width = 10,
  height = 8,
  units = "in"
)
