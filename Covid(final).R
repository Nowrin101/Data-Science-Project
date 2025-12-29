library(ggplot2)

library(reshape2)
library(scales)

library(dplyr)
library(tidyr)
library(leaflet)
library(maps)
library(rnaturalearth)
library(sf)
colSums(is.na(data))
data <- read.csv("G:/Data Science/Data Science/country_wise_latest.csv")
str(data)
names(data)

#heatmap
correlation_matrix <- cor(data[, sapply(data, is.numeric)])
correlation_matrix_melted <- melt(correlation_matrix)

heatmap_correlation <- ggplot(data = correlation_matrix_melted, aes(x = Var1, y = Var2, fill = value, label = round(value, 2))) +
  geom_tile() +
  geom_text(color = "black", size = 3) +
  scale_fill_gradient(low = "lightblue", high = "maroon") +
  labs(title = "Correlation Heatmap", x = "Variable", y = "Variable")

#scatterplot
scatter_plot <- ggplot(data, aes(x = Confirmed, y = Deaths)) +
  geom_point() +
  labs(title = "Relationship between Confirmed Cases and Deaths")

scatter_plot_confirmed_vs_recovered <- ggplot(data, aes(x = Confirmed, y = Recovered)) +
  geom_point() +
  labs(title = "Relationship between Confirmed Cases and Recovered Cases")

scatter_plot_active_vs_deaths <- ggplot(data, aes(x = Active, y = Deaths)) +
  geom_point() +
  labs(title = "Relationship between Active Cases and Deaths")
line_plot_confirmed_over_time <- ggplot(data, aes(x = 1:nrow(data), y = Confirmed, group = 1)) +
  geom_line() +
  labs(title = "Trend of Confirmed Cases Over Time", x = "Observation", y = "Confirmed Cases")

#barplot
bar_plot_who_region <- ggplot(data, aes(x = WHO.Region)) +
  geom_bar(fill = "skyblue") +
  labs(title = "Bar Plot of WHO Regions", x = "WHO Region", y = "Count")


box_plot <- ggplot(data, aes(x = "", y = Confirmed)) +
  geom_boxplot(fill = "skyblue") +
  labs(title = "Box Plot of Confirmed Cases")


#pie chart
pie_chart_who_region <- ggplot(data, aes(x = "", fill = WHO.Region)) +
  geom_bar(width = 1) +
  coord_polar("y", start = 0) +
  labs(title = "Pie Chart of WHO Regions") +
  theme_void()

print(heatmap_correlation)
print(scatter_plot)
print(scatter_plot_confirmed_vs_recovered)
print(scatter_plot_active_vs_deaths)
print(line_plot_confirmed_over_time)
print(bar_plot_who_region)
print(box_plot)
print(pie_chart_who_region)










#Histogram
ggplot(data = data, aes(x = Confirmed)) +
  geom_histogram(fill = "skyblue", color = "black", bins = 5) +
  labs(title = "Histogram of Confirmed Cases",   
       x = "Confirmed Cases",                   
       y = "Frequency") +                       
  scale_x_continuous(labels = comma) +
  theme_minimal()



ggplot(data = data, aes(x = Recovered)) +
  geom_histogram(fill = "skyblue", color = "black", bins = 5) +
  labs(title = "Histogram of Recovered Cases",   
       x = "Recovered Cases",                   
       y = "Frequency") +                       
  scale_x_continuous(labels = comma) +
  theme_minimal()







ggplot(data = data, aes(x = Deaths)) +
  geom_histogram(fill = "skyblue", color = "black", bins = 5) +
  labs(title = "Histogram of Deaths",   
       x = "Deaths",                   
       y = "Frequency") +                       
  theme_minimal()  



#pie chart of confirmed cases by who region
confirmed_by_region <- data %>%
  group_by(WHO.Region) %>%
  summarise(total_confirmed = sum(Confirmed, na.rm = TRUE))



pie_chart_who <- ggplot(data = confirmed_by_region, aes(x = "", y = total_confirmed, fill = WHO.Region)) +
  geom_bar(stat = "identity", width = 1) +
  coord_polar("y", start = 0) +  # Convert the bar plot to a pie chart
  labs(title = "Distribution of Confirmed Cases by WHO Region") +  # Title of the plot
  scale_fill_brewer(palette = "Set3") +  # Color palette for the pie chart
  theme_void()


print(pie_chart_who)
#pie chart of deaths by who region
deaths_recovered_by_region <- data %>%
  group_by(WHO.Region) %>%
  summarise(total_deaths = sum(Deaths, na.rm = TRUE),
            total_recovered = sum(Recovered, na.rm = TRUE))


pie_chart_deaths <- ggplot(data = deaths_recovered_by_region, aes(x = "", y = total_deaths, fill = WHO.Region)) +
  geom_bar(stat = "identity", width = 1) +
  coord_polar("y", start = 0) +  
  labs(title = "Distribution of Deaths by WHO Region") +  
  scale_fill_brewer(palette = "Set3") + 
  theme_void()  

#pie chart of recovered cases by who region
pie_chart_recovered <- ggplot(data = deaths_recovered_by_region, aes(x = "", y = total_recovered, fill = WHO.Region)) +
  geom_bar(stat = "identity", width = 1) +
  coord_polar("y", start = 0) +  
  labs(title = "Distribution of Recovered Cases by WHO Region") + 
  scale_fill_brewer(palette = "Set3") + 
  theme_void()  

print(pie_chart_deaths)
print(pie_chart_recovered)
#pie chart of recovered per hundred  cases by who region
deaths_recovered_by_region_per_hundred <- data %>%
  group_by(WHO.Region) %>%
  summarise(total_deaths_per_hundred = sum(Deaths...100.Cases, na.rm = TRUE),
            total_recovered_per_hundred = sum(Recovered...100.Cases, na.rm = TRUE))



pie_chart_recovered_per_hundred <- ggplot(data = deaths_recovered_by_region_per_hundred, aes(x = "", y =  total_recovered_per_hundred, fill = WHO.Region)) +
  geom_bar(stat = "identity", width = 1) +
  coord_polar("y", start = 0) +  
  labs(title = "Distribution of Recovered Cases per Hundred Cases by WHO Region") + 
  scale_fill_brewer(palette = "Set3") + 
  theme_void()  



#pie chart of recovered death  cases by who region
pie_chart_deaths_per_hundred <- ggplot(data = deaths_recovered_by_region_per_hundred, aes(x = "", y =  total_deaths_per_hundred, fill = WHO.Region)) +
  geom_bar(stat = "identity", width = 1) +
  coord_polar("y", start = 0) +  
  labs(title = "Distribution of Recovered Cases per Hundred Cases by WHO Region") + 
  scale_fill_brewer(palette = "Set3") + 
  theme_void()  
print(pie_chart_recovered_per_hundred)
print(pie_chart_deaths_per_hundred)















#heatmap in who region
agg_data <- data %>%
  group_by(WHO.Region) %>%
  summarise(total_confirmed = sum(Confirmed, na.rm = TRUE))



heatmap <- ggplot(agg_data, aes(x = "", y = WHO.Region, fill = total_confirmed)) +
  geom_tile(color = "white") +  # Add tiles
  scale_fill_gradient(low = "lightblue", high = "darkblue") +  
  labs(title = "Heatmap of Total Confirmed Cases by WHO Region",
       x = "", y = "WHO Region", fill = "Total Confirmed Cases") +  
  theme(axis.text.x = element_blank(),  
        plot.title = element_text(hjust = 0.5))  

print(heatmap)



#bar chart
confirmed_by_country <- data %>%
  group_by(Country.Region) %>%
  summarise(total_confirmed = sum(Confirmed, na.rm = TRUE)) %>%
  ungroup()



confirmed_by_country <- confirmed_by_country %>%
  arrange(desc(total_confirmed))




top_n_countries <- 10 
confirmed_by_country <- head(confirmed_by_country, n = top_n_countries)




bar_chart <- ggplot(data = confirmed_by_country, aes(x = reorder(Country.Region, total_confirmed), y = total_confirmed)) +
  geom_bar(stat = "identity", fill = "skyblue") +
  labs(title = "Top Countries with Highest Number of Confirmed Cases",
       x = "Country", y = "Total Confirmed Cases") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))


print(bar_chart)


#line plot
selected_data <- data %>%
  select(WHO.Region, New.cases,New.deaths,New.recovered)

selected_data_long <- selected_data %>%
  pivot_longer(cols = c(New.cases,New.deaths,New.recovered), names_to = "Attribute", values_to = "Value")







line_plot <- ggplot(data = selected_data_long, aes(x = WHO.Region, y = Value, color = Attribute)) +
  geom_line() +
  labs(title = "Comparison of COVID-19 Attributes Across WHO Regions",
       x = "WHO Region", y = "Value") +
  scale_color_manual(values = c("New.cases" = "blue", "New.deaths" = "red", "New.recovered" = "green")) +  # Adjust color palette
  theme(axis.text.x = element_text(angle = 45, hjust = 1))  # Rotate x-axis labels


print(line_plot)



#World Map
library(ggplot2)
library(rnaturalearth)
library(sf)
install.packages("plotly")
world <- ne_countries(scale = "medium", returnclass = "sf")


map_data <- map_data("world")
data_merged <- merge(map_data, data, by.x = "region", by.y = "Country.Region")
ggplot(data_merged, aes(long, lat, group = group, fill = Confirmed)) +
  geom_polygon(color = "black") +
  scale_fill_gradient(low = "lightcoral", high = "darkred") +
  coord_fixed(1.3) +
  labs(fill = "Confirmed Cases", title = "Confirmed COVID-19 Cases per Country") +
  theme_void()



#3D Visualization

library(plotly)

fig <- plot_ly(data, x = ~Confirmed, y = ~Deaths, z = ~Recovered,
               color = ~WHO.Region, colors = RColorBrewer::brewer.pal(8, "Set1"), 
               type = "scatter3d", mode = "markers")

fig


install.packages("fmsb")
library(fmsb)
install.packages("gridExtra")
library(gridExtra)



mdata <- data.frame(Country_Region = data$Country.Region, Deaths = data$Deaths)

pie_chart <- ggplot(data, aes(x = "", y = Deaths, fill = reorder(Country_Region, -Deaths))) +
  geom_bar(width = 1, stat = "identity") +
  coord_polar("y", start = 0) +
  theme_void() +
  theme(legend.position = "right") +
  labs(title = "Percentage of Deaths by Country/Region")

top_countries <- head(radar_data$Country_Region, 24)
bottom_countries <- tail(radar_data$Country_Region, 24)
vertical_countries <- radar_data$Country_Region[72:113]

radar_chart <- ggplot(radar_data, aes(x = reorder(Country_Region, -Deaths), y = Deaths)) +
  geom_polygon(aes(group = 1), fill = "lightblue", color = "blue", alpha = 0.7) +
  geom_point(color = "red", size = 3) +
  coord_polar() +
  theme_minimal() +
  theme(axis.text.x = element_text(angle = ifelse(radar_data$Country_Region %in% c(top_countries, bottom_countries, vertical_countries), 90, 0), hjust = 1)) +
  labs(title = "Number of Deaths by Country/Region")

grid.arrange(pie_chart, radar_chart, ncol = 2)

pie_chart_radar <- plot_ly(data, labels = ~Country.Region, values = ~Deaths, type = 'pie',
                     textinfo = 'label+percent', insidetextorientation = 'radial')


top_countries <- data %>% 
  arrange(desc(Deaths)) %>% 
  head(5)



radar_chart <- plot_ly(type = 'scatterpolar', fill = 'toself') %>%
  add_trace(
    r = top_countries$Confirmed, theta = top_countries$Country.Region,
    name = 'Confirmed'
  ) %>%
  add_trace(
    r = top_countries$Recovered, theta = top_countries$Country.Region,
    name = 'Recovered'
  ) %>%
  add_trace(
    r = top_countries$Deaths, theta = top_countries$Country.Region,
    name = 'Deaths'
  ) %>%
  layout(
    polar = list(
      radialaxis = list(visible = T, range = c(0, max(top_countries$Confirmed)))
    ),
    title = "COVID-19 Metrics Comparison for Top 5 Countries by Deaths"
  )

print(names(data))
subplot(pie_chart, radar_chart, nrows = 1, margin = 0.05)








pie_chart <- plot_ly(data, labels = ~Country.Region, values = ~Deaths, type = 'pie',
                     textinfo = 'label+percent', insidetextorientation = 'radial')








top_countries <- data %>%
  arrange(desc(Deaths)) %>%
  head(5)


radar_chart <- plot_ly(type = 'scatterpolar', fill = 'toself') %>%
  add_trace(
    r = top_countries$Confirmed, theta = top_countries$Country.Region,
    name = 'Confirmed'
  ) %>%
  add_trace(
    r = top_countries$Recovered, theta = top_countries$Country.Region,
    name = 'Recovered'
  ) %>%
  add_trace(
    r = top_countries$Deaths, theta = top_countries$Country.Region,
    name = 'Deaths'
  ) %>%
  layout(
    polar = list(
      radialaxis = list(visible = T, range = c(0, max(top_countries$Confirmed)))
    ),
    title = "COVID-19 Metrics Comparison for Top 5 Countries by Deaths"
  )


subplot( radar_chart,pie_chart, nrows = 1, margin = 0.05)









