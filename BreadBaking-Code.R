library(tidyr)
library(ggplot2)

rm(list = ls())

# ----------------------------------------------------------------------
ggTheme <- function(set = 0) {
    # ----------------------------------------------------------------------
    
    mytheme <- theme_bw() +
        theme(
            axis.title   = element_text(face = "bold", size = 14),
            legend.text  = element_text(face = "bold", size = 14),
            legend.title = element_text(face = "bold", size = 14),
            legend.position = "bottom",
            plot.title   = element_text(
                face = "bold",
                size = 20,
                hjust = 0.5
            ),
            strip.text   = element_text(face = "bold", size = 14),
            panel.background = element_rect(fill = rgb(0.97, 0.97, 0.97))
        )
    if (set) {
        theme_set(mytheme)
        update_geom_defaults("point", list(size = 5))
    }
}
ggTheme(1)

data_raw <- read.csv("BakingBread-Data.csv")
data <-
    data_raw %>% gather(key = "Recipe", value = "Volume", A, B, C, D)
p1 <-
    data %>% ggplot(aes(
        x = Recipe,
        y = Volume,
        color = factor(Temp),
        size = Day,
        shape = Oven
    )) +
    scale_color_discrete(name = "Temp") + geom_point()
#print(p1)
p2 <-
    data %>% ggplot(aes(x = Temp, y = Volume, color = Recipe)) +
    geom_point(size = 3) +
    geom_smooth(se = FALSE)
#print(p2)
p3 <-
    data %>% ggplot(aes(
        x = Temp,
        y = Volume,
        color = Recipe,
        shape = factor(Oven)
    )) +
    scale_shape_discrete(name = "Oven") +
    geom_point() + geom_smooth(se = FALSE)
#print(p3)
p4 <-
    data %>% ggplot(aes(x = Recipe, y = Volume, color = factor(Temp))) +
    scale_color_discrete(name = "Temp") +
    geom_boxplot()
#print(p4)
p5 <-
    data %>% ggplot(aes(x = Recipe, y = Volume, color = factor(Temp))) +
    scale_color_discrete(name = "Temp") +
    geom_boxplot() + facet_grid(Oven ~ Temp)
#print(p5)
p6 <-
    data %>% ggplot(aes(x = Recipe, y = Volume, color = factor(Temp))) +
    scale_color_discrete(name = "Temp") +
    geom_boxplot() + facet_grid(. ~ Temp + Oven)
#print(p6)
p7 <-
    data %>% ggplot(aes(x = Recipe, y = Volume, color = factor(Temp))) +
    scale_color_discrete(name = "Temp") +
    geom_boxplot() + facet_grid(. ~ Temp + Day + Oven)
#print(p7)