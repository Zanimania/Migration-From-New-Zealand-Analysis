#Enabling packages and installing them if required
if (!require('tidyverse')) {
  install.packages('tidyverse', dependencies = TRUE)
}
if (!require('rChoiceDialogs')) {
  install.packages('rChoiceDialogs', dependencies = TRUE)
}
library('tidyverse')
library('rChoiceDialogs')

#Choose the folder containing the data
data_directory <- rchoose.dir()

#Reading the departure data by age
age_df <- readxl::read_excel(paste0(data_directory,'\\Age.xlsx'), range = 'A5:T301')
#View the age dataframe
view(age_df)
#Check the age dataframe for missing values
print(sum(is.na(age_df)))
#Renaming the column containing the year and month to period
age_df <- rename(age_df, 'Period' = '...1')


#Reading the departure data by region
region_df <- readxl::read_excel(paste0(data_directory,'\\Region.xlsx'), range = 'A6:T142')
#View the region dataframe
view(region_df)
#Removing area outside territorial authority as it contains no useful information
region_df <- region_df %>% select(-'Area Outside Territorial Authority')
#Check the age dataframe for missing values
print(sum(is.na(region_df)))
#Renaming the column containing the year and month to period and the total for all areas to departures
region_df <- rename(region_df, 'Period' = '...1', 'Departures' = 'TOTAL ALL AREAS')


#Reading the departure data by gender
gender_df <- readxl::read_excel(paste0(data_directory,'\\Gender.xlsx'), range = 'A5:C301')
#View the gender dataframe
view(gender_df)
#Check the gender dataframe for missing values
print(sum(is.na(gender_df)))
#Renaming the column containing the year and month to period
gender_df <- rename(gender_df, 'Period' = '...1')


#Reading the population data
population_df <- readxl::read_excel(paste0(data_directory,'\\Population.xlsx'), range = 'A2:D32')
#View the population data
view(population_df)
#Check the population dataframe for missing values
print(sum(is.na(population_df)))
#Renaming the column containing the year to year and the population for the islands
population_df <- rename(population_df, 'Year' = '...1', 'Population' = 'New Zealand', 
                        'SI Population' = 'South Island', 'NI Population' = 'North Island')


#Combining the departure data by age with the departure data by region using the year and month
departure_df <- merge(age_df, region_df, 'Period')
#View the merged data
view(departure_df)


#Combining the departure data by age and region with the departure data by gender using the year and month
departure_df <- merge(departure_df, gender_df, 'Period')
#View the merged data
view(departure_df)


#Separating the period variable into a year and month variable 
departure_df <- separate(departure_df, 'Period', into = c('Year', 'Month'), sep = 'M', remove = FALSE, convert = TRUE)
#View the data after separation
view(departure_df)


#Combining the departure data with the population data using the year variable
departure_df <- merge(departure_df, population_df, 'Year')
#View the merged data
view(departure_df)


#Calculating the departures by island
#North island regions
departure_df <- departure_df %>% mutate('NI Departures' = `Northland Region` + `Auckland Region` + `Waikato Region` +
                                          `Bay of Plenty Region` + `Gisborne Region` + `Hawke's Bay Region` +
                                          `Taranaki Region` + `Manawatu-Wanganui Region` + `Wellington Region`)
#South island regions
departure_df <- departure_df %>% mutate('SI Departures' = `Tasman Region` + `Nelson Region` + `Marlborough Region` + 
                                          `West Coast Region` + `Canterbury Region` + `Otago Region` + `Southland Region`)
#View the data with departures by island
view(departure_df)


#Creating a new variable for South Island departures as a percentage of the South Island population
departure_df <- departure_df %>% mutate('SI Departure %' = ((`SI Departures` / `SI Population`) * 100))
#View the data with the new variable
view(departure_df)


#Creating a new variable for North Island departures as a percentage of the North Island population
departure_df <- departure_df %>% mutate('NI Departure %' = ((`NI Departures` / `NI Population`) * 100))
#View the data with the new variable
view(departure_df)


#Creating a new variable for the season
departure_df <- departure_df %>% mutate('Season' = case_when(Month %in% 9:11 ~ 'Spring', 
                                                             Month %in% 6:8 ~ 'Winter',
                                                             Month %in% 3:5 ~ 'Autumn',
                                                             TRUE ~ 'Summer'))
#View the data with the season variable
view(departure_df)


#Adding a youth departure variable
departure_df <- departure_df %>% mutate('Youth Departures' = `15-19 Years` + `20-24 Years`)
#View the data with the youth departure variable
view(departure_df)


#Creating dataframes for each of the seasons
summer_df <- departure_df %>% filter(Season == 'Summer')
winter_df <- departure_df %>% filter(Season == 'Winter')
autumn_df <- departure_df %>% filter(Season == 'Autumn')
spring_df <- departure_df %>% filter(Season == 'Spring')
#View the summer dataframe
view(summer_df)


#Creating a t test function
t_test <- function(sample1, sample2, significance_level) {
  #Getting the results of the t test
  t_test_result <- t.test(sample1, sample2)
  #If the p value is less than or equal to the significance level then there is a significant difference between the samples
  if (t_test_result$p.value <= significance_level) {
    print(paste('There is a statistically significant difference between the 2 samples at a', 
                significance_level, 'significance level, (p value:', t_test_result$p.value, '<=', significance_level, ')'))
  #Otherwise there is not a statistically significant difference at the selected significance level
  } else {
    print(paste('There is not a statistically significant difference between the 2 samples at a', 
                significance_level, 'significance level, (p value:', t_test_result$p.value, '>', significance_level, ')'))
  }
}




#Analysing departures by season


#Side by side box plot to show the departure distribution by Season
ggplot(departure_df, aes(x = Season, y = Departures, fill = Season)) +
  geom_boxplot() +
  scale_fill_manual(values = c('Autumn' = 'Orange', 'Spring' = 'Light Green', 'Summer' = 'Yellow', 'Winter' = 'Light Blue')) +
  labs(title = 'Departures (12-16 Month Rule) by Season (Jan 2013-Apr 2024) ', x = 'Season', y = 'Departures (12-16 Month Rule)') +
  theme(plot.title = element_text(size = 30, face = 'bold'), axis.text = element_text(size = 20), axis.title = element_text(size = 25), 
        legend.text = element_text(size = 20), legend.title = element_text(size = 25))


#Creating a time series to show monthly departures from January 2013 - April 2024
departure_ts <- departure_df$Departures %>% ts(start = c(2013, 1), end = c(2024,  4), frequency = 12)
#Viewing the time series
view(departure_ts)
#Plotting the monthly departures from January 2013 - April 2024
par(mar = c(5, 5, 5, 1), cex.main = 2.5, cex.lab = 2.25, cex.axis = 1.5)
plot.ts(departure_ts, xlab = 'Time', ylab = 'Departures (12-16 Month Rule)', 
        main = 'Departures (12-16 Month Rule) (Jan 2013 - Apr 2024)', col = 'Red', lwd = 3)



#Viewing the seasons and the order
unique(departure_df$Season)
#Creating a dataframe for average departures by season
season_df <- data.frame(Season = unique(departure_df$Season), 
            'Average Departures' = c(mean(summer_df$Departures), mean(autumn_df$Departures), mean(winter_df$Departures), mean(spring_df$Departures)))
#Making season a factor so the order is preserved for plotting
season_df$Season <- factor(season_df$Season, levels = season_df$Season)


#Plotting average departures by season
ggplot(season_df, aes(x = Season, y = Average.Departures)) + 
  geom_line(linewidth = 1.5, colour = 'Red', group = 1) + 
  geom_point(size = 2) +
  labs(title = 'Average Monthly Departures By Season (Jan 2013-Apr 2024)', x = 'Season', y = 'Average Departures (12-16 Month Rule)') +
  theme(plot.title = element_text(size = 30, face = 'bold'), axis.text = element_text(size = 20), axis.title = element_text(size = 25))

#Performing a t test for departures (summer vs winter) at a 5% significance level
t_test(summer_df$Departures, winter_df$Departures, 0.05)
#Performing a t test for departures (summer vs spring) at a 5% significance level
t_test(summer_df$Departures, spring_df$Departures, 0.05)
#Performing a t test for departures (summer vs autumn) at a 5% significance level
t_test(summer_df$Departures, autumn_df$Departures, 0.05)






#Analysing youth departures

#Creating a time series to show monthly youth departures from January 2013 - April 2024
youth_ts <- departure_df$`Youth Departures` %>% ts(start = c(2013, 1), end = c(2024,  4), frequency = 12)
#Plotting the monthly youth departures from January 2013 - April 2024
par(mar = c(5, 5, 5, 1), cex.main = 2, cex.lab = 1.75, cex.axis = 1.5)
plot.ts(youth_ts, xlab = 'Time', ylab = 'Youth (15-24 Years Old) Departures (12-16 Month Rule)', 
        main = 'Monthly Youth (15-24 Years Old) Departures (12-16 Month Rule) (Jan 2013-Apr 2024)', col = 'Red', lwd = 3)


#Creating a dataframe for average youth departures by season
unique(departure_df$Season)
seasonal_youth_df <- data.frame(Season = unique(departure_df$Season), 
          'Youth Departures' = c(mean(summer_df$`Youth Departures`), mean(autumn_df$`Youth Departures`), mean(winter_df$`Youth Departures`), mean(spring_df$`Youth Departures`)))
#Making season a factor so the order is preserved for plotting
seasonal_youth_df$Season <- factor(seasonal_youth_df$Season, levels = seasonal_youth_df$Season)


#Plotting average youth departures by season
ggplot(seasonal_youth_df, aes(x = Season, y = Youth.Departures)) + 
  geom_line(linewidth = 1.5, colour = 'Red', group = 1) + 
  geom_point(size = 2) +
  labs(title = 'Average Monthly Youth Departures By Season (Jan 2013-Apr 2024)', x = 'Season', y = 'Average Youth Departures (15-24 Years Old)') +
  theme(plot.title = element_text(size = 30, face = 'bold'), axis.text = element_text(size = 20), axis.title = element_text(size = 25))


#Side by side box plot to show the youth departure distribution by season
ggplot(departure_df, aes(x = Season, y = `Youth Departures`, fill = Season)) +
  geom_boxplot() +
  scale_fill_manual(values = c('Autumn' = 'Orange', 'Spring' = 'Light Green', 'Summer' = 'Yellow', 'Winter' = 'Light Blue')) +
  labs(title = 'Youth (15-24 Years Old) Departures (12-16 Month Rule) by Season (Jan 2013-Apr 2024)', 
       x = 'Season', y = 'Youth (15-24 Years Old) Departures (12-16 Month Rule)') +
  theme(plot.title = element_text(size = 25, face = 'bold'), axis.text = element_text(size = 20), axis.title = element_text(size = 25), 
        legend.text = element_text(size = 20), legend.title = element_text(size = 25))

#Performing a t test for youth departures (summer vs winter) at a 5% significance level
t_test(summer_df$`Youth Departures`, winter_df$`Youth Departures`, 0.05)
#Performing a t test for youth departures (summer vs spring) at a 5% significance level
t_test(summer_df$`Youth Departures`, spring_df$`Youth Departures`, 0.05)
#Performing a t test for youth departures (summer vs autumn) at a 5% significance level
t_test(summer_df$`Youth Departures`, autumn_df$`Youth Departures`, 0.05)





#Analysing departures by gender


#Creating a time series to show monthly departures from January 2013 - April 2024 by gender
female_ts <- departure_df$Female %>% ts(start = c(2013, 1), end = c(2024,  4), frequency = 12)
male_ts <- departure_df$Male %>% ts(start = c(2013, 1), end = c(2024,  4), frequency = 12)
par(mar = c(5, 5, 5, 1), cex.main = 2, cex.lab = 1.75, cex.axis = 1.5)
ts.plot(male_ts, female_ts, col = c('light blue', 'light pink'), lwd = 5, 
        gpars = list(xlab = 'Time', ylab = 'Departures (12-16 Month Rule)', main = 'Departures (12-16 Month Rule) by Gender (Jan 2013-Apr 2024)'))
legend('bottomright', title = 'Gender', legend = c('Male', 'Female'), fill = c('light blue', 'light pink'))

#Creating a dataframe for gender in the required format for plotting
gender_df <- data.frame('Gender' = rep(c('Male', 'Female'), each = length(departure_df$Male)),
                        'Departures' = c(departure_df$Male, departure_df$Female))

#Side by side box plot to show the departure distribution by gender
ggplot(gender_df, aes(x = Gender, y = Departures, fill = Gender)) +
  geom_boxplot() +
  scale_fill_manual(values = c('Male' = 'light blue', 'Female' = 'light pink')) +
  labs(title = 'Departures (12-16 Month Rule) by Gender (Jan 2013-Apr 2024)', x = 'Gender', y = 'Departures (12-16 Month Rule)') +
  theme(plot.title = element_text(size = 30, face = 'bold'), axis.text = element_text(size = 20), axis.title = element_text(size = 25), 
        legend.text = element_text(size = 20), legend.title = element_text(size = 25))

#Performing a t test between the genders at a 5% significance level
t_test(departure_df$Male, departure_df$Female, 0.05)






#Analysing departures by island

#Creating a time series to show monthly departures as a percentage of island population from January 2013 - April 2024
par(mar = c(5, 5, 5, 1), cex.main = 2, cex.lab = 1.75, cex.axis = 1.5)
north_island_ts <- departure_df$`NI Departure %` %>% ts(start = c(2013, 1), end = c(2024,  4), frequency = 12)
south_island_ts <- departure_df$`SI Departure %` %>% ts(start = c(2013, 1), end = c(2024,  4), frequency = 12)
ts.plot(north_island_ts, south_island_ts, col = c('blue', 'red'), lwd = 3, 
        gpars = list(xlab = 'Time', ylab = 'Departures % Island Population (12-16 Month Rule)', main = 'Departures % Island Population (12-16 Month Rule) by Island (Jan 2013-Apr 2024)'))
legend('bottomright', title = 'Island', legend = c('North', 'South'), fill = c('blue', 'red'))

#Creating a dataframe for the islands in the required format for plotting
island_df <- data.frame('Island' = rep(c('North', 'South'), each = length(departure_df$`NI Departure %`)),
                        'Departures' = c(departure_df$`NI Departure %`, departure_df$`SI Departure %`))


#Side by side box plot to show the departure as a % of population distribution by island
ggplot(island_df, aes(x = Island, y = Departures, fill = Island)) +
  geom_boxplot() +
  scale_fill_manual(values = c('North' = 'blue', 'South' = 'red')) +
  labs(title = 'Departures % Island Population (12-16 Month Rule) by Island (Jan 2013-Apr 2024)', x = 'Island', y = 'Departures % Island Population (12-16 Month Rule)') +
  theme(plot.title = element_text(size = 25, face = 'bold'), axis.text = element_text(size = 20), axis.title = element_text(size = 25), 
        legend.text = element_text(size = 20), legend.title = element_text(size = 25))


#Performing a t test between the islands at a 5% significance level
t_test(departure_df$`NI Departure %`, departure_df$`SI Departure %`, 0.05)


