library(dplyr)
library(openxlsx)
library(ggplot2)
getwd()
setwd('D:/KT and desktop/knowledge_transfer/Clinical_Practices_R_POC/Week2_R_POC')

1.
#Create data frame "dfCountries", load countries population file in it.
dfCountries <- read.csv('Countries Population.csv')
dfCountries <- dfCountries[,colSums(!is.na(dfCountries)) > 0]

2.
#Sort countries according to their population in ascending and descending order
#using dplyr builtin function ascending order
ascending_order_pop <- dfCountries %>% arrange(`Total.Population.2017`) %>% select(Country.Name,Total.Population.2017)
ascending_order_pop
#using dplyr builtin function descending order
descending_order_pop <- dfCountries %>% arrange(desc(`Total.Population.2017`)) %>% select(Country.Name,Total.Population.2017)
descending_order_pop


## 3.A vector of countries with population more than 10000000
#using dplyr builtin function
vector_of_countries <- as.vector(dfCountries %>% filter(`Total.Population.2017` > 10000000) %>% select(`Country.Name`))
vector_of_countries

## 4.Create a dataframe "dfBigAndSmall" that has countries 
#with population greater than 10M and less than 2M.
dfBigAndSmall <- dfCountries[(dfCountries$Total.Population.2017 > 10000000) | (dfCountries$Total.Population.2017 < 2000000),]
dfBigAndSmall


## 5.Create levels of income group from dataset "Countries region mapping" levels: Low, Lower mid, Upper mid, High
countries_region_data <- read.xlsx('Countries Region Mapping.xlsx')
countries_region_data$IncomeGroup <- factor(countries_region_data$IncomeGroup,levels = c("Low income","Lower middle income","Upper middle income","High income"),labels = c("Low","Lower Mid","Upper Mid","High"))
countries_region_data[,'IncomeGroup']

6.
#Merge the 3 datasets attached into 1 dataframe : "dfCountryMaster"
countries_indicators_data <- read.csv('Countries Indicators.csv')
countries_indicators_data <- countries_indicators_data[,colSums(!is.na(countries_indicators_data))>0]

temp_df = merge(x=dfCountries,y=countries_region_data,by='Country.Code',all = T)
dfCountryMaster = merge(x=temp_df,y=countries_indicators_data,by = 'Country.Code',all=T)
dfCountryMaster


7.
#Summarize dfCountryMaster countries by region.
dfCountryMaster$GDP.per.capita.2017 <- as.numeric(gsub(",", "", dfCountryMaster$GDP.per.capita.2017))
summary_data_by_region = aggregate(x=dfCountryMaster,by=list(dfCountryMaster$Region),FUN=summary)

#cleaning the Class and Mode related data from summary_data_by_region dataframe 
summary_data_by_region$Country.Code <- summary_data_by_region$Country.Code[,'Length']
summary_data_by_region$Country.Name <- summary_data_by_region$Country.Name[,'Length']
summary_data_by_region$Region <- summary_data_by_region$Region[,'Length']

#new_data_frame_for_detailed_information
#function to convert lengths to equal size 
# c(): combine (concatenate) values into a single vector
fun_combine <- function(x)
{
  if (length(x) == 6)
  {
    return(c(x, "NA's" = 0))
  } 
  else 
  {
    return(x)
  }
}
#####################################################################
pop_summary <- summary_data_by_region$Total.Population.2017
pop_summary <- lapply(pop_summary, FUN = fun_combine)
pop_summary <- do.call(rbind, pop_summary)
colnames(pop_summary) <- c('pop_Min',  'pop_1st_Qu','pop_Median','pop_Mean','pop_3rd_Qu','pop_Max','pop_NA_Count')
######################################################################
GDP_summary <- summary_data_by_region$GDP.per.capita.2017
GDP_summary <- lapply(GDP_summary, FUN = fun_combine)
GDP_summary <- do.call(rbind, GDP_summary)
colnames(GDP_summary) <- c('GDP_Min',  'GDP_1st_Qu','GDP_Median','GDP_Mean','GDP_3rd_Qu','GDP_Max','GDP_NA_Count')
######################################################################
Mortality_summary <- summary_data_by_region$Under.5.Mortality.Rate.2017
Mortality_summary <- lapply(Mortality_summary, FUN = fun_combine)
Mortality_summary <- do.call(rbind, Mortality_summary)
colnames(Mortality_summary) <- c('Mortality_Min',  'Mortality_1st_Qu','Mortality_Median','Mortality_Mean','Mortality_3rd_Qu','Mortality_Max','Mortality_NA_Count')
#######################################################################
#new_data_frame_for_detailed_information
Total_Summary <- cbind(summary_data_by_region$Country.Code,pop_summary,GDP_summary,Mortality_summary)
colnames(Total_Summary)[1] <- 'No_Of_Countries'
Total_Summary <- as.data.frame(Total_Summary)
Total_Summary

8.
#Summarize dfCountryMaster countries by region and income group.
summary_data_by_region_and_Income = aggregate(x=dfCountryMaster,by=list(dfCountryMaster$Region,dfCountryMaster$IncomeGroup),FUN=summary)
summary_data_by_region_and_Income


9.
#Summarize dfCountryMaster countries by region. Result to have the following columns in it.
# 1. Number of countries.
# 2. Total population in millions.
# 3. Average of GDP per capita
# 4. Countries with low income.
# 5. Median GDP per capita
# 6. minimum and maximum mortality rate under 5.

#For total population in millions
total_pop_millions = aggregate(dfCountryMaster$Total.Population.2017,by=list(dfCountryMaster$Region),FUN=sum,na.rm=T)
total_pop_millions[2] = total_pop_millions[2]/1000000 
colnames(total_pop_millions) = c('Region','Total_Pop_millions')

#Countries with low income.
low_income <- aggregate(dfCountryMaster$IncomeGroup == "Low",by = list(dfCountryMaster$Region),FUN = sum,na.rm = TRUE)
colnames(low_income)[2] = 'Countries_low_income'

Final_Summary <- cbind(total_pop_millions,low_income[2],Total_Summary[,c('No_Of_Countries','GDP_Mean','GDP_Median','Mortality_Min','Mortality_Max')])
Final_Summary


## 10.Write the above result in csv.
write.csv(Final_Summary,'Output_file.csv')

11.
#Histogram of gdp per capita
hist(x=dfCountryMaster$GDP.per.capita.2017,main = 'Distribution of GDP per Capita (2017)',xlab = 'Average Income per Person',ylab = 'Number of Countries',breaks = 20,col = 'green',border = 'black',labels = T,ylim = c(0, 120))

12.
#Plot of income group by region.
ggplot(dfCountryMaster[!is.na(dfCountryMaster$Region),],aes(x=Region))+geom_bar(aes(fill=factor(IncomeGroup)))+theme(axis.text.x = element_text(angle = 90))+labs(title = "Distribution of Income Groups by Region",x = "Region",y = "Number of Countries in Each Income Group",fill = "Income Group")

13.
#Plot of mortality rate under 5 by region
ggplot(dfCountryMaster[!is.na(dfCountryMaster$Region),],aes(x=Region,y=Under.5.Mortality.Rate.2017)) + geom_boxplot() + theme(axis.text.x = element_text(angle = 90)) + labs(title = 'Under-5 Mortality Rate by Region',y='Under-5 Mortality Rate')

14.
#Scatter plot of mortality rate under 5 against GDP per capita.
plot(x=dfCountryMaster$Under.5.Mortality.Rate.2017,y=dfCountryMaster$GDP.per.capita.2017,main='Relationship Between Child Mortality and GDP per Capita',xlab = "Mortality Rate",ylab = "GDP per Capita")

15.
#Plot of mortality rate under 5 against GDP and region.
ggplot(dfCountryMaster[!is.na(dfCountryMaster$Region),],aes(x=Under.5.Mortality.Rate.2017,y=GDP.per.capita.2017))+geom_point(aes(color=factor(Region)),size =2,alpha = 0.6)

summarise_by_region <- dfCountryMaster %>% group_by(Region) %>% summarise(country_count=n_distinct(Country.Name))
