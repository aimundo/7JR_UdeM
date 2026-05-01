## this script creates the curves for the dORs for TThresh

library(tidyverse)
library(here)
library(data.table)
library(viridis)
library(extrafont)

loadfonts(device = "win")

dat <- read.csv(here("data", "data_curves.csv"), col.names = FALSE)

dat <- dat %>%
  separate_wider_delim(`FALSE.`, delim = ",", names = c("temp", "dOR", "age_group")) %>%
  mutate(temp = as.numeric(temp),
         dOR = as.numeric(dOR),
         age_group = str_replace_all(age_group, "\"", ""),
         age_group = str_replace_all(age_group, "\\?", "≥"),
         age_group = as.factor(age_group),
         age_group = fct_relevel(age_group, "45-54", "55-64", "65-74", "75-84", "≥85")) %>%
  rename("Age group" = age_group)



# first plot
f1 <- dat %>%
  filter(`Age group` == "45-54") %>%
  ggplot(aes(x = temp, y = dOR, color = `Age group`, group = `Age group`)) +
  geom_line(linewidth = 1.2, alpha = 0.6) +
  geom_point(size = 2, alpha = 0.5) +
  theme_bw() +
  scale_x_continuous(breaks = seq(36, 38.6, by = 0.2)) +
  scale_y_continuous(breaks = seq(0, 18, by = 3)) +
  coord_cartesian(xlim = c(37, 38.2),
                  ylim = c(0, 18)) +
  xlab("temperature (°C)") +
  xlab("Temperature, °C (95% CI)") +
  scale_color_viridis_d(option = "D", begin = 0, end = 0.9) +
  theme(
    text = element_text(family = "IBM Plex Sans", size = 14),
    legend.justification.right = "top"
  ) 



# with arrow
f2 <- dat %>%
  filter(`Age group` == "45-54") %>%
  ggplot(aes(x = temp, y = dOR, color = `Age group`, group = `Age group`)) +
  geom_line(linewidth = 1.2, alpha = 0.6) +
  geom_point(size = 2, alpha = 0.5) +
  theme_bw() +
  scale_x_continuous(breaks = seq(36, 38.6, by = 0.2)) +
  scale_y_continuous(breaks = seq(0, 18, by = 3)) +
  coord_cartesian(xlim = c(37, 38.2),
                  ylim = c(0, 18)) +
  xlab("temperature (°C)") +
  annotate(
    geom = "curve", 
    x = 37.7, 
    y = 2, 
    xend = 37.5, 
    yend = 4,
    color = "gray", 
    linewidth = 0.8, 
    alpha = 0.5,
    curvature = -.4, 
    arrow = arrow(length = unit(2, "mm")) 
  ) +
  annotate(geom = "text", x = 37.72, y = 2, label = "Groupe réference", hjust = "bottom",
           size = 4,
           family = 'IBM Plex Sans') +
  xlab("Temperature, °C (95% CI)") +
  scale_color_viridis_d(option = "D", begin = 0, end = 0.9) +
  theme(
    text = element_text(family = "IBM Plex Sans", size = 14),
    legend.justification.right = "top"
  ) 
  
# with the other age groups

f3 <- dat %>%
  ggplot(aes(x = temp, y = dOR, color = `Age group`, group = `Age group`)) +
  geom_line(linewidth = 1.2, alpha = 0.6) +
  geom_point(size = 2, alpha = 0.5) +
  theme_bw() +
  scale_x_continuous(breaks = seq(36, 38.6, by = 0.2)) +
  scale_y_continuous(breaks = seq(0, 18, by = 3)) +
  coord_cartesian(xlim = c(37, 38.2),
                  ylim = c(0, 18)) +
  xlab("temperature (°C)") +
  scale_color_viridis_d(option = "D", begin = 0, end = 0.9) +
  theme(
    text = element_text(family = "IBM Plex Sans", size = 14),
    legend.justification.right = "top"
  )


# add equalization line

d2 <- tibble(x1 = 38, y1 = -1, x2 = 38, y2 = 6 )

d3 <- tibble(x1 = 0, y1 = 6, x2 = 38.0, y2 = 6 )

f4 <- dat %>%
  ggplot(aes(x = temp, y = dOR, color = `Age group`, group = `Age group`)) +
  geom_line(linewidth = 1.2, alpha = 0.6) +
  geom_point(size = 2, alpha = 0.5) +
  theme_bw() +
  scale_x_continuous(breaks = seq(36, 38.6, by = 0.2)) +
  scale_y_continuous(breaks = seq(0, 18, by = 3)) +
  coord_cartesian(xlim = c(37, 38.2),
                  ylim = c(0, 18)) +
  xlab("temperature (°C)") +
  geom_segment(aes(x = x1, y = y1, xend = x2, yend = y2), 
               linetype = "dotted", 
               linewidth = 1.5, 
               color = 'red',
               alpha = 0.5,
               data = d2, inherit.aes = FALSE) +
  scale_color_viridis_d(option = "D", begin = 0, end = 0.9) +
  theme(
    text = element_text(family = "IBM Plex Sans", size = 14),
    legend.justification.right = "top"
  )


## add dOR equ line

f5 <- dat %>%
  ggplot(aes(x = temp, y = dOR, color = `Age group`, group = `Age group`)) +
  geom_line(linewidth = 1.2, alpha = 0.6) +
  geom_point(size = 2, alpha = 0.5) +
  theme_bw() +
  scale_x_continuous(breaks = seq(36, 38.6, by = 0.2)) +
  scale_y_continuous(breaks = seq(0, 18, by = 3)) +
  coord_cartesian(xlim = c(37, 38.2),
                  ylim = c(0, 18)) +
  xlab("temperature (°C)") +
  geom_segment(aes(x = x1, y = y1, xend = x2, yend = y2), 
               linetype = "dotted", 
               linewidth = 1.5, 
               color = 'red',
               alpha = 0.5,
               data = d2, inherit.aes = FALSE) +
  geom_segment(aes(x = x1, y = y1, xend = x2, yend = y2), 
               linetype = "dotted", 
               linewidth = 1.5, 
               color = 'red',
               alpha = 0.5,
               data = d3, inherit.aes = FALSE) +
  scale_color_viridis_d(option = "D", begin = 0, end = 0.9) +
  theme(
    text = element_text(family = "IBM Plex Sans", size = 14),
    legend.justification.right = "top"
  )

f5
