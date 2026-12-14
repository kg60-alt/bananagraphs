
#DSCI Final Project

install.packages("ggimage")
library(ggimage)
library(dplyr)
library(tidyr)
library(ggplot2)
install.packages("maps")
library(maps)
install.packages("sf")
library(sf)
library(scales)

#Graphic 1
B2 <- read.csv("/Users/keguo/Downloads/banana-production.csv")
View(B2)
names(B2)
names(B2)[4] <- "tonnes"   
B2 <- filter(B2, Year == 2024)

B2$Entity <- recode(B2$Entity, "United States" = "USA",
                    "Democratic Republic of Congo" = "Democratic Republic of the Congo",
                    "Congo" = "Republic of Congo", "Cote d'Ivoire" = "Ivory Coast",
                    "Czechia" = "Czech Republic", "Eswatini" = "Swaziland",
                    "East Timor" = "Timor-Leste", "Micronesia (country)" = "Micronesia")
world <- st_as_sf(maps::map("world", plot = FALSE, fill = TRUE))
world_B <- left_join(world, B2, by = c("ID" = "Entity"))

ggplot(world_B) +
  geom_sf(aes(fill = tonnes), color = "white") +
  scale_fill_gradient(low = "#FFF9C4", high = "#E6A800", na.value = "grey",
                      trans = "sqrt", labels = scales::comma) +
  labs(title = "Banana Production by Country, 2024",
       caption = "Grey = No data", fill = "Tonnes") +
  theme_void()

ggsave("/Users/keguo/Downloads/bananaproductionmap.png", bg = "white")

#Graphic 2
B3 <- read.csv("/Users/keguo/Downloads/Crop_recommendation.csv")
B3 <- B3 %>%
  filter(label == "banana")
View(B3)

# Average and spread across all 100 banana rows
panel_names <- c("Nitrogen" = "Nitrogen (N)",
  "phosphorus"= "Phosphorus (P)",
  "potassium" = "Potassium (K)",
  "temperature" = "Temperature (°C)",
  "humidity" = "Humidity (%)",
  "ph" = "Soil pH",
  "rainfall" = "Rainfall (mm)")

B3_sum <- B3 %>%
  filter(label == "banana") %>%
  summarise(across(-label, mean)) %>%
  pivot_longer(everything(), names_to = "variable", values_to = "mean") %>%
  mutate(variable = factor(variable, names(panel_names), panel_names))

g2 <- ggplot(B3_sum, aes(x = 1, y = mean)) +
  geom_col(fill = "#E6A800", width = 0.5) +
  geom_text(aes(label = round(mean, 1)),
            vjust = -0.6, fontface = "bold", size = 5) +
  facet_wrap(~variable, scales = "free_y", nrow = 2) +
  scale_x_continuous(limits = c(0.4, 1.6)) + scale_y_continuous(expand = expansion(mult = c(0, 0.15))) +
  labs(title = "What Bananas Need to Grow", subtitle = "Average of 100 samples", 
       x = NULL, y = NULL) +
  theme_minimal() + theme(plot.title = element_text(face = "bold", hjust = 0.5),
        plot.subtitle = element_text(hjust = 0.5),
        strip.text = element_text(face = "bold"),
        axis.text.x = element_blank(),
        panel.grid.major.x = element_blank(),
        panel.grid.minor = element_blank())

g2
ggsave("/Users/keguo/Downloads/banananeed.png", bg = "white")

#Graphic 3.1 & 3.2 import and export

B12 <- read.csv("/Users/keguo/Downloads/FAOSTAT_data_en_11-28-2026 (3).csv")  # imports
B <- read.csv("/Users/keguo/Downloads/FAOSTAT_data_en_11-28-2026 (4).csv")    # exports

# top 20 countries, with shorter names
get_top20 <- function(data) {
  data %>%
    filter(Area != "China") %>%  #im only keeping China, mainland
    slice_max(Value, n = 20) %>%
    mutate(Area = recode(Area,
                         "United Kingdom of Great Britain and Northern Ireland" = "United Kingdom",
                         "United States of America" = "United States",
                         "Netherlands (Kingdom of the)" = "Netherlands",
                         "Iran (Islamic Republic of)" = "Iran",
                         "China, mainland" = "China",
                         "Republic of Korea" = "South Korea",
                         "Bolivia (Plurinational State of)" = "Bolivia",
                         "Venezuela (Bolivarian Republic of)" = "Venezuela"))}

#im making the graphs interactive!
interactive_yay <- function(data, color, title, xlab) {
  p <- ggplot(data, aes(Value, reorder(Area, Value),
                        text = paste(Area, scales::comma(Value), "tonnes"))) +
    geom_col(fill = color) +
    scale_x_continuous(labels = scales::comma) +
    labs(title = title, x = xlab) +
    theme_minimal()
  ggplotly(p, tooltip = "text")
}

top20 <- get_top20(B12)
top20_exp <- get_top20(B)

imports <- interactive_yay(top20, "#E6A800", "Top 20 Banana Importers, 2024", "Import Quantity (Tonnes)")
exports <- interactive_yay(top20_exp, "#F7D54A", "Top 20 Banana Exporters, 2024", "Export Quantity (Tonnes)")
htmlwidgets::saveWidget(imports, "banana_imports.html")
htmlwidgets::saveWidget(exports, "banana_exports.html")

#I later used github to link these interactive graphs to squarespace

#Graphic 4
B4 <- read.csv("/Users/keguo/Downloads/banana_quality_dataset.csv")
stages <- c("Green", "Turning", "Ripe", "Overripe")
B4 <- B4 %>%
  filter(!is.na(quality_score), ripeness_category %in% stages) %>%
  mutate(ripeness_category = factor(ripeness_category, levels = stages))

# average quality for each ripeness stage
B4 %>%
  group_by(ripeness_category) %>%
  summarise(mean_quality = mean(quality_score), n = n())

ggplot(B4, aes(ripeness_category, quality_score, fill = ripeness_category)) +
  geom_boxplot() +
  stat_summary(fun = mean, geom = "point", size = 3, show.legend = FALSE) +
  scale_fill_manual(name = "Ripeness Category",
                    values = c(Green = "#7CB342", Turning = "#D4E157",
                               Ripe = "#FFC107", Overripe = "#8D5524")) +
  labs(title = "Do Riper Bananas Score Higher?",x = "Ripeness stage", y = "Quality score") +
  theme_minimal(base_size = 13) +   theme(plot.title = element_text(face = "bold", hjust = 0.5),
                                          axis.text.x = element_blank(),panel.grid = element_blank())

ggsave("/Users/keguo/Downloads/ripeness_quality.png", bg = "white")

#Graphic 5
dir <- "/Users/keguo/Downloads"
files <- c("Manzano" = "Manzano", "Fehi" = "Fehi", "Cavendish" = "Cavendish",
           "Red Dacca" = "Red Dacca", "Plantain" = "Plantain", "Burro" = "Burro",
           "Blue Java" = "Bluejava", "Lady Finger" = "Ladyfinger")

d <- B4 |>
  group_by(variety) |>
  summarise(pct = mean(quality_score > 2, na.rm = TRUE)) |>
  mutate(file = recode(as.character(variety),
                       "Blue Java" = "Bluejava",
                       "Lady Finger" = "Ladyfinger"),
         img = paste0("/Users/keguo/Downloads/", file, ".png"))

ggplot(d, aes(pct, reorder(variety, pct))) +
  geom_col(fill = "#E6A800") +
  geom_image(aes(x = pct + 0.06, image = img), size = 0.07) +
  geom_text(aes(x = pct + 0.12, label = scales::percent(pct, 1)), hjust = 0) +
  labs(title = "Which Banana type gets Rated Above 2 Most Often?", 
       subtitle = "Share of quality scores above 2 (out of 5)",
  x = "Percent of Ratings Above 2", y = "Banana Types") +
  theme_minimal() +
  theme(plot.title = element_text(face = "bold", hjust = 0.5),
         axis.text.x = element_blank(),panel.grid = element_blank())

ggsave("banana_above2.png")