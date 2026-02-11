#1 Run the following lines and study how they work. Then state what they do and output for us. 
# answer, two codes provided the same outputs.They show states and total sale in each states(Please see full answer in doc)

df1=data.frame(Name=c('James','Paul','Richards','Marico','Samantha','Ravi','Raghu',
                      'Richards','George','Ema','Samantha','Catherine'),
               State=c('Alaska','California','Texas','North Carolina','California','Texas',
                       'Alaska','Texas','North Carolina','Alaska','California','Texas'),
               Sales=c(14,24,31,12,13,7,9,31,18,16,18,14))

install.packages("dplyr")
library(dplyr)

#line 1 and line 2 are below:

aggregate(df1$Sales, by=list(df1$State), FUN=sum)

df1 %>% group_by(State) %>% summarise(sum_sales = sum(Sales))


##_________________________________________________________________________________________________________##


#2. Analysis World Cup matches data

df2 = read.csv("Data/WorldCupMatches.csv")

#(a) Find the size of the data frame. How many rows, how many columns?
# multiple methods were demonstrated below:
rows <- nrow(df2)
cols <- ncol(df2)

dim(df2)
cat("Rows: ", rows, "\nColumns:", cols)


#(b) Use summary function to report the statistical summary of your data.

summary(df2)


#(c) Find how many unique locations World Cup were held at
# answer is 151 cities
location_worldcup_hosted <-length(unique(df2$City))
cat("City hosted count:", location_worldcup_hosted)

# we can sort it to see the top hosts
sort(city_counts, decreasing = TRUE) %>% head(5)


#(d) Find the average attendance.
#answer is 45,165 fans per match 

avg_attendance <- mean(df2$Attendance, na.rm =TRUE)
cat("Average attendance is", avg_attendance)
  
                     
#(e) For each Home Team, what is the total number of goals scored? 
#Check columns names, to know how to write column name.
#Please check answers at the console or doc file
colnames(df2)
hometeam_goals <- aggregate(Home.Team.Goals ~ Home.Team.Name, data = df2, 
                            FUN = function(x) sum(x, na.rm = TRUE))
head(hometeam_goals)

#rank it, use sorted and call top 5
hometeam_goals_sorted <- hometeam_goals[order(-hometeam_goals$Home.Team.Goals), ]
head(hometeam_goals_sorted, 10)

# this is just another way to find answer
hometeam_goals <- df2 %>%
  group_by(Home.Team.Name) %>%
  summarise(Total_Goals = sum(Home.Team.Goals, na.rm = TRUE)) %>%
  arrange(desc(Total_Goals))

head(hometeam_goals, 10)

#(f) What is the average number of attendees for each year? Is there a trend or pattern in the data in that sense?
#answer, attendees are vary each years, like 1930 was 32808, 1974 was 49099 people. 
#From graph, even the number of average attendees per year are varies like up and down, but it show upward trends, please look at the output.
#Step is, find average number of attendees for each year, plot graph, find cor(optional)

yearly_attendance <- df2 %>%
  group_by(Year) %>%
  summarise(avg_attendance = mean(Attendance))
print(yearly_attendance)

# Is this a trend or pattern?


###### Figure: Average Attendance Per Year ######
# Open the file gate (send) to output folder
# We set a specific size 
# Create the plot use type = "b" mean both - creates a line with dots
# Add a trend line 
# Close the file gate

png("output/attendance_trend.png", width = 900, height = 600)

plot(yearly_attendance$Year, yearly_attendance$avg_attendance, 
     type = "b", 
     pch = 19, 
     col = "green",
     main = "Average World Cup Attendance per Year",
     xlab = "Year", 
     ylab = "Average Attendees",
     cex.main = 1.5)

abline(lm(avg_attendance ~ Year, data = yearly_attendance), col = "orange", lwd = 2)

dev.off()

# Compute correlation number using year by year average (clean noise out), no need to do this step (optional), just review
cor_year <- cor(yearly_attendance$Year, yearly_attendance$avg_attendance, use = "complete.obs")
cat("Yearly-average Correlation:", cor_year)


##_________________________________________________________________________________________________________##


#3. Use R to read the metabolites.csv from the DATA folder on Google Drive. Then perform the followings (32 points):

df3 = read.csv("Data/metabolite.csv")

#(a) Find how many Alzheimers patients there are in the data set. 
#Check dimension and columns names first, to know what columms name to 
# answer is 35 patients

dim(df3)
colnames(df3)
head(df3, 5)

# To find Alzheimer patients, many methods will work like sum, filter,aggregate,and count. I demonstate them all
alz_count <- sum(df3$Label == "Alzheimer", na.rm = TRUE)
cat("Number of Alzheimers patients: ", alz_count)

alz_count1 <- df3 %>% filter(Label == "Alzheimer") %>% nrow()
cat("Number of Alzheimers patients using filter method: ", alz_count1)

alz_count2 <- aggregate(df3$Label, by=list(Group = df3$Label), FUN=length)
print(alz_count2)

alz_count3 = df3 %>% count(Label)
alz_count3

#(b) Determine the number of missing values for each column. 
# please review the output or doc file for answer

missing_of_df3 <- colSums(is.na(df3))
print(missing_of_df3)


#(c) Remove the rows which has missing value for the Dopamine column and assign the result to a new data frame.
#step is shown below:
#check total row before cleaning
#create new df3 while removing rows
#count missing values for Dopamine, make sure column is cleaned.
# answer: there are 20 rows have been removed, they have missing value in the Dopamine column, the new data frame called df3_new

nrow(df3)
df3_new<-df3[!is.na(df3$Dopamine), ]
nrow(df3_new)
sum(is.na(df3_new$Dopamine))


#(d) In the new data frame, replace the missing values in the c4-OH-Pro column with the median value of the same
#column. (Hint: there is median( ) function.)
# (Optional) (e) Drop columns which have more than 25% missing values. (Hint: when you slice your data frame, you can use -c(.., ..., ...) where ... represent one column name)

#Step is shown below:
# We selected to perform d and skip the optional (e)
# We use df3_new from (c) that now have 49 rows
# Calculate the median, remove na too to calculate median
# Find NA in the column and replace them with the median value
# Check the result, make sure no na left in c4.OH.Pro column

median_c4ohpro <- median(df3_new$c4.OH.Pro, na.rm = TRUE)

median_c4ohpro
df3_new$c4.OH.Pro[is.na(df3_new$c4.OH.Pro)] <- median_c4ohpro

sum(is.na(df3_new$c4.OH.Pro))
dim(df3_new)

df3_new$c4.OH.Pro