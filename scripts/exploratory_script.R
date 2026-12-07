library(summarytools)
library(readr)
library(dplyr)
library(ggplot2)
library(tidyr)
library(patchwork)


# import internal and contextual anabling conditions for MPAs
wiompa_cond<- read_csv("csv/wiompas_fin.csv")
View(wiompa_cond)

# calculate summary statistics

dfSummary(wiompa_cond) %>% stview()


# plot of distribution of levels of protection

wiompa_stage<-ggplot(wiompa_cond, aes(x = COUNTRY, fill = LEVEL)) +
  geom_bar(position = "dodge") +
  labs(
    title = "Distribution of MPA levels of protection in the WIO",
    x = "Country",
    y = "Frequency",
    fill = "Level of protection"
  ) +
  scale_fill_manual(values=c(
    "#000000", 
    "#E69F00", 
    "#56B4E9" ,
    "#009E73"
  ))+
  theme_minimal()

# plot of distribution of stage of establishment

wiompa_level<-ggplot(wiompa_cond, aes(x = COUNTRY, fill = STAGE)) +
  geom_bar(position = "dodge") +
  labs(
    title = "Distribution of MPA stages of establishment in the WIO",
    x = "Country",
    y = "Frequency",
    fill = "Stage of establishment"
  ) +
  scale_fill_manual(values=c(
    "#000000", 
    "#E69F00", 
    "#56B4E9" ,
    "#009E73"
  ))+
  theme_minimal()

# merge stage and level figures
wiompa_stage + wiompa_level

# subset MPAs with unclassified stages and levels

wiompa_stages_levels<-wiompa_cond[,c(2:5)]

wiompa_unclassified <- wiompa_stages_levels %>% 
  filter(
    STAGE == "Unclassified" | 
      LEVEL == "Unclassified"
    )
write_csv(wiompa_unclassified,"wiompa_unclassified.csv")

# Fit one-way ANOVA for country vs population density
wio_mpas_matrix <- read_csv("csv/wio_mpas_matrix.csv")
dfSummary(wio_mpas_matrix) %>% stview()
wio_1way_anova_pop <- aov(pop_dens_mean~COUNTRY, data = wio_mpas_matrix)
summary(wio_1way_anova_pop)

# Post-hoc pairwise comparisons (if p < 0.05)
TukeyHSD(wio_1way_anova_pop)

# Fit one-way ANOVA for country vs relative depravation index
wio_1way_anova_rdi <- aov(rdi_mean~COUNTRY, data = wio_mpas_matrix)
summary(wio_1way_anova_rdi)

# Post-hoc pairwise comparisons (if p < 0.05)
TukeyHSD(wio_1way_anova_rdi)

# Histogram of age and area
wio_mpas_matrix_age_area<-wio_mpas_matrix[,c(5:6)]


# Reshape to long format
df_long <- wio_mpas_matrix_age_area |>
  pivot_longer(
    cols = everything(),              
    names_to = "variable",   
    values_to = "value"     
  )

# Plot faceted histograms
ggplot(df_long, aes(x = value, fill = variable)) +
  geom_histogram(bins = 25, color = "white", show.legend = FALSE) +
  facet_wrap(~ variable, scales = "free") + # 'scales = "free"' lets each plot have its own axis range
  theme_minimal() +
  labs(title = "Histograms of Multiple Variables", x = "Value", y = "Count")

# Histogram of categorical data
wio_mpas_matrix_cat<-wio_mpas_matrix[,c(4,7:8)]


# Reshape to long format
df_long_cat <- wio_mpas_matrix_cat |>
  pivot_longer(
    cols = everything(),              
    names_to = "variable",   
    values_to = "value"     
  )

# Plot faceted histograms
ggplot(df_long_cat, aes(x = value, fill = variable)) +
  geom_histogram(stat="count", color = "white", show.legend = FALSE) +
  facet_wrap(~ variable, scales = "free") + # 'scales = "free"' lets each plot have its own axis range
  theme_minimal() +
  labs(title = "", x = "Value", y = "Count")

# Histogram of ecological data
wio_mpas_matrix_eco<-wio_mpas_matrix[,c(9:22)]


# Reshape to long format
df_long_eco <- wio_mpas_matrix_eco |>
  pivot_longer(
    cols = everything(),              
    names_to = "variable",   
    values_to = "value"     
  )

# Plot faceted histograms
ggplot(df_long_eco, aes(x = value, fill = variable)) +
  geom_histogram(bins = 25, color = "white", show.legend = FALSE) +
  facet_wrap(~ variable, scales = "free") + # 'scales = "free"' lets each plot have its own axis range
  theme_minimal() +
  labs(title = "", x = "Value", y = "Count")
