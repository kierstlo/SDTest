
#Kaplan-Meier Analysis of WoodardxUNOS from Connecting_Data_GEOID dataset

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



### Woodard Nations KM & Log-Rank Analysis for 1, 6 & 10 years

Woodardkm <- survfit(
  Surv(
    time = LAST_DPTX,
    event = death
  ) ~ WOODARD.NATION.NAME, data = UNOSxWood.clean
)

summary(Woodardkm, times=365.2422*c(1,6,10))

Woodard_logrank <- survdiff(
  Surv(
    time = LAST_DPTX,
    event = death
  ) ~ WOODARD.NATION.NAME, data = UNOSxWood.clean
)

Woodard_logrank

Woodard_plot <- fortify(Woodardkm) |> 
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
print(Woodard_plot)

ggsave(
  "Woodard-surv-km.pdf",
  plot = Woodard_plot,
  width = 10,
  height = 8,
  units = "in"
)
