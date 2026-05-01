## create forestplot for TThresh
library(tidyverse)
library(patchwork)
library(gt)
library(extrafont)
library(here)

loadfonts(device = "win")

# create data points

dat <- tibble(age_group = c("dOR", "55-64", "65-74", "75-84", "≥85"),
              mean = c(6.0, 38.2, 37.7, 37.5, 37.3),
              lower = c(5.2, 37.9, 37.5, 37.3, 37.2),
              upper = c(6.8, 38.6, 38.0, 37.6, 37.4)) %>%
  mutate("Moyenne (95% CI)" = case_when(age_group != "dOR" ~ paste(format(round(mean, 1), nsmall = 1), 
                                                                " (", 
                                                                format(round(lower, 1), nsmall = 1), 
                                                                "-", 
                                                                format(round(upper, 1), nsmall = 1), 
                                                                ") °C"),
                                     age_group =="dOR" ~ paste(format(round(mean, 1), nsmall = 1), 
                                                               " (", 
                                                               format(round(lower, 1), nsmall = 1), 
                                                               "-", 
                                                               format(round(upper, 1), nsmall = 1), 
                                                               ")"))) %>%
  rename("Groupe" = age_group) %>%
  add_row(`Groupe` = " ", `Moyenne (95% CI)` = " ", .before = 2)



  
  
  p1 <- dat %>%
    filter(`Groupe` == "dOR") %>%
    mutate("Groupe" = case_when( `Groupe` == "dOR" ~ 1),
           "Groupe" = as.numeric(`Groupe`)) %>%
    ggplot(aes(x = mean, y = `Groupe`)) +
   # geom_vline(xintercept = 38, linetype = "dashed", color = "gray", linewidth = 0.6) +
    geom_linerange(aes(xmin = lower, xmax = upper)) +
    geom_point(shape = 15, size = 4, color = "#147497") +
    scale_x_continuous(breaks = seq(5, 7, by = 1), limits = c(3, 9)) +
    scale_y_continuous( limits = c(0, 2)) +
    theme_classic() +
    xlab("dOR (95% CI)") +
    ylab("") +
    theme(
      axis.text.y = element_blank(),
      axis.ticks.y = element_blank(),
      axis.line.y = element_blank(),
      text = element_text(family = "IBM Plex Sans", size = 12),
      
    )
  
  
p1
  

# first pair

tb1 <- dat %>%
  rename(" " = `Groupe`) %>% 
  select(-c(mean, lower, upper)) %>%
  gt() %>%
  tab_row_group(
    label = "Groupe",
    rows = 2:5
  ) %>% 
tab_row_group(
   label = "",
  rows = 1:2
 ) %>%
  opt_table_font(font = "IBM Plex Sans") %>%
  cols_align(
    columns = "Moyenne (95% CI)", 
    align = "right"
  ) %>%
  tab_style(
    style = list(
      cell_text(weight = "bold")
    ),
    locations = cells_column_labels(columns = everything())
  ) %>%
  tab_style(
    style = list(
      cell_text(style = "italic")
    ),
    locations = cells_row_groups (groups = everything())
  )

tb1

## define data for the reference line segment

df <- tibble(x1 = 38, y1 = 1, yend  = 6)

p2 <- dat %>%
  filter(`Groupe` != "dOR") %>%
  mutate("Groupe" = case_when( `Groupe` == "≥85" ~ 1.3,
                                  `Groupe` == "75-84" ~ 2.6,
                                  `Groupe` == "65-74" ~ 3.8,
                                  `Groupe` == "55-64"~ 5.0),
         "Groupe" = as.numeric(`Groupe`)) %>%
  # 
  # mutate(
  #   age_group = as.factor(age_group),
  #   age_group = fct_relevel(age_group,"≥85",  "75-84", "65-74","55-64" )
  # ) %>%
  ggplot(aes(x = mean, y = `Groupe`)) +
  geom_segment(data = df, aes(x = x1, y = y1, yend = yend), linetype = "dashed", color = 'gray', linewidth = 0.9, inherit.aes = FALSE) +
  geom_linerange(aes(xmin = lower, xmax = upper)) +
#  geom_linerange(aes(ymin = 0, ymax = 5), linetype = "dashed", color = "gray", linewidth = 0.9, inherit) +
  geom_point(shape = 15, size = 4, color = "#147497") +
  scale_x_continuous(breaks = seq(37.0, 39.0, by = 0.2), limits = c(36.8, 39.2)) +
  scale_y_continuous( limits = c(1, 6)) +
  theme_classic() +
  annotate(
    geom = "curve",
    x = 38.3,
    y = 3.3,
    xend = 38.0,
    yend = 3.1,
    color = "gray",
    linewidth = 0.8,
    alpha = 0.5,
    curvature = -.2,
    arrow = arrow(length = unit(2, "mm"))
  ) +
  annotate(geom = "text", x = 38.31, y = 3.0, label = "Seuil de référence\n(45-54 ans)", hjust = "bottom",
           size = 4,
           family = 'IBM Plex Sans') +
  xlab("Température, °C (95% CI)") +
  ylab("") +
  theme(
    axis.text.y = element_blank(),
    axis.ticks.y = element_blank(),
    axis.line.y = element_blank(),
    text = element_text(family = "IBM Plex Sans", size = 14),
    
  )


layout <- "AAAAA
           AAAAA
           BBBBB
           BBBBB
           BBBBB
           BBBBB
           BBBBB
           BBBBB
           BBBBB
           BBBBB
"

p3 <- p1 / p2 + plot_layout(design = layout)


p3


f <- wrap_table(tb1, space = "free_x") + p3 + plot_layout(widths = c(1, 3))

f

ggsave(here("figs", "forestplot.png"), f, device = "png", width = 23, height = 9, units = 'cm', dpi = 600 )

