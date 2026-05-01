## create forestplot for TThresh
library(tidyverse)
library(patchwork)
library(gt)
library(extrafont)

loadfonts(device = "win")

dat <- tibble(age_group = c("dOR", "55-64", "65-74", "75-84", "≥85"),
              mean = c(6.0, 38.2, 37.7, 37.5, 37.3),
              lower = c(5.2, 37.9, 37.5, 37.3, 37.2),
              upper = c(6.8, 38.6, 38.0, 37.6, 37.4)) %>%
  mutate("Mean (95% CI)" = case_when(age_group != "dOR" ~ paste(format(round(mean, 1), nsmall = 1), 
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
  rename("Age group" = age_group) 


# first pair



tb1 <- dat %>%
  filter(`Age group` == "dOR") %>%
  select(-c(mean, lower, upper)) %>%
  rename(" " = `Age group`) %>%
  gt() %>%
  opt_table_font(font = "IBM Plex Sans")
  
  tb1
  
  
  
  p1 <- dat %>%
    filter(`Age group` == "dOR") %>%
    mutate("Age group" = case_when( `Age group` == "dOR" ~ 1),
           "Age group" = as.numeric(`Age group`)) %>%
    ggplot(aes(x = mean, y = `Age group`)) +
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
  
c1 <- wrap_table(tb1, space = "free_x") + p1 +plot_layout(ncol = 2, widths = c(1, 1))

c1
  
  ######## second pair
  
  

  tb2 <- dat %>%
    filter(`Age group` != "dOR") %>%
    select(-c(mean, lower, upper)) %>%
    #rename(" " = `Age group`) %>%
    gt() %>%
    opt_table_font(font = "IBM Plex Sans")
  
  tb2


  wrap_table(tb1, space = 'free_x') / wrap_table(tb2) 
  
p2 <- dat %>%
  filter(`Age group` != "dOR") %>%
  mutate("Age group" = case_when( `Age group` == "≥85" ~ 1,
                                  `Age group` == "75-84" ~ 2,
                                  `Age group` == "65-74" ~ 3,
                                  `Age group` == "55-64"~ 4),
         "Age group" = as.numeric(`Age group`)) %>%
  # 
  # mutate(
  #   age_group = as.factor(age_group),
  #   age_group = fct_relevel(age_group,"≥85",  "75-84", "65-74","55-64" )
  # ) %>%
  ggplot(aes(x = mean, y = `Age group`)) +
  geom_vline(xintercept = 38, linetype = "dashed", color = "gray", linewidth = 0.6) +
  geom_linerange(aes(xmin = lower, xmax = upper)) +
  geom_point(shape = 15, size = 4, color = "#147497") +
  scale_x_continuous(breaks = seq(37.2, 38.6, by = 0.2), limits = c(37, 39.2)) +
scale_y_continuous( limits = c(0, 4)) +
  theme_classic() +
  annotate(
    geom = "curve", 
    x = 38.8, 
    y = 1.35, 
    xend = 38.0, 
    yend = 1.2,
    color = "gray", 
    linewidth = 0.8, 
    alpha = 0.5,
    curvature = -.2, 
    arrow = arrow(length = unit(2, "mm")) 
  ) +
  annotate(geom = "text", x = 38.3, y = 1.6, label = "Reference threshold", hjust = "bottom",
           size = 4,
           family = 'IBM Plex Sans') +
  xlab("Temperature, °C (95% CI)") +
  ylab("") +
  theme(
    axis.text.y = element_blank(),
    axis.ticks.y = element_blank(),
    axis.line.y = element_blank(),
    text = element_text(family = "IBM Plex Sans", size = 10),
    
  )



p2

c2 <- wrap_table(tb2, space = "free_x") + p2 + plot_layout(ncol = 2, widths = c(2, 30))


c1 + c2


######## version where is just one table and 1 forest plot, no forest plot for dORs



dat <- tibble(age_group = c("dOR", "55-64", "65-74", "75-84", "≥85"),
              mean = c(6.0, 38.2, 37.7, 37.5, 37.3),
              lower = c(5.2, 37.9, 37.5, 37.3, 37.2),
              upper = c(6.8, 38.6, 38.0, 37.6, 37.4)) %>%
  mutate("Mean (95% CI)" = case_when(age_group != "dOR" ~ paste(format(round(mean, 1), nsmall = 1), 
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
  rename("Age group" = age_group) %>%
  add_row(`Age group` = " ", `Mean (95% CI)` = " ", .before = 2)


# first pair

tb1 <- dat %>%
  rename(" " = `Age group`) %>% 
  select(-c(mean, lower, upper)) %>%
  gt() %>%
  tab_row_group(
    label = "Age group",
    rows = 2:5
  ) %>% 
tab_row_group(
   label = "",
  rows = 1:2
 ) %>%
  opt_table_font(font = "IBM Plex Sans") %>%
  cols_align(
    columns = "Mean (95% CI)", 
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

df <- tibble(x1 = 38, y1 = 1, yend  = 4.5)

p2 <- dat %>%
  filter(`Age group` != "dOR") %>%
  mutate("Age group" = case_when( `Age group` == "≥85" ~ 1,
                                  `Age group` == "75-84" ~ 1.8,
                                  `Age group` == "65-74" ~ 2.65,
                                  `Age group` == "55-64"~ 3.3),
         "Age group" = as.numeric(`Age group`)) %>%
  # 
  # mutate(
  #   age_group = as.factor(age_group),
  #   age_group = fct_relevel(age_group,"≥85",  "75-84", "65-74","55-64" )
  # ) %>%
  ggplot(aes(x = mean, y = `Age group`)) +
  geom_segment(data = df, aes(x = x1, y = y1, yend = yend), linetype = "dashed", color = 'gray', linewidth = 0.9, inherit.aes = FALSE) +
  geom_linerange(aes(xmin = lower, xmax = upper)) +
#  geom_linerange(aes(ymin = 0, ymax = 5), linetype = "dashed", color = "gray", linewidth = 0.9, inherit) +
  geom_point(shape = 15, size = 4, color = "#147497") +
  scale_x_continuous(breaks = seq(37.0, 39.0, by = 0.2), limits = c(36.8, 39.2)) +
  scale_y_continuous( limits = c(1, 6)) +
  theme_classic() +
  # annotate(
  #   geom = "curve", 
  #   x = 38.8, 
  #   y = 1.35, 
  #   xend = 38.0, 
  #   yend = 1.2,
  #   color = "gray", 
  #   linewidth = 0.8, 
  #   alpha = 0.5,
  #   curvature = -.2, 
  #   arrow = arrow(length = unit(2, "mm")) 
  # ) +
  annotate(geom = "text", x = 37.75, y = 5.0, label = "Reference threshold\n(45-54 years group)", hjust = "bottom",
           size = 4,
           family = 'IBM Plex Sans') +
  xlab("Temperature, °C (95% CI)") +
  ylab("") +
  theme(
    axis.text.y = element_blank(),
    axis.ticks.y = element_blank(),
    axis.line.y = element_blank(),
    text = element_text(family = "IBM Plex Sans", size = 14),
    
  )


p2

wrap_table(tb1, space = "free_x") + p2 + plot_layout(widths = c(1, 4))

