# library
library(ggplot2)

data_LTIP <- read.csv("C:/Users/lawre/OneDrive/Desktop/School Files/data_LTIP.csv")
#View(data_LTIP)
#detach(data_LTIP)

#which(is.na(data_LTIP$Total_Precipitation)) #Check the number of missing observations in the data
data.new<-na.omit(data_LTIP) #REMOve row with missing observations and rename the data
data.new$structure_length<-as.numeric(data.new$Structure_Length.ft.)





County<- c(rep("Hudson County",2), rep("Essex County",2), rep("Union County",2), rep("Middlesex County",2),
           rep("Somerset County",2),rep("Mercer County",2),rep("Atlantic County",2),rep("Bergen County",2),
           rep("Burlington County",2),rep("Camden County",2),rep("Cape May County",2),
           rep("Cumberland County",2), rep("Gloucester County",2),rep("Hunterdon County",2),
           rep("Monmouth County",2),rep("Morris County",2),rep("Ocean County",2),
           rep("Passaic County",2),rep("Salem County",2),rep("Sussex County",2),rep("Warren County",2))
Condition<-rep(c("Fair","Good"),21)

Hudson<-subset(data.new,	County_Name == "Hudson County") 
Essex<-subset(data.new,	County_Name == "Essex County") 
Union<-subset(data.new,	County_Name == "Union County")
Middlesex<-subset(data.new,	County_Name == "Middlesex County")
Somerset<-subset(data.new,	County_Name == "Somerset County")
Mercer<-subset(data.new,	County_Name == "Mercer County") 
Atlantic<-subset(data.new,	County_Name == "Atlantic County") 
Bergen<-subset(data.new,	County_Name == "Bergen County") 
Bergen<-subset(data.new,	County_Name == "Bergen County") 
Burlington<-subset(data.new,	County_Name == "Burlington County") 
Camden<-subset(data.new,	County_Name == "Camden County") 
CapeM<-subset(data.new,	County_Name == "Cape May County") 
Cumberland<-subset(data.new,	County_Name == "Cumberland County")
Gloucester<-subset(data.new,	County_Name == "Gloucester County") 
Hunterdon<-subset(data.new,	County_Name == "Hunterdon County") 
Monmouth<-subset(data.new,	County_Name == "Monmouth County") 
Morris<-subset(data.new,	County_Name == "Morris County") 
Ocean<-subset(data.new,	County_Name == "Ocean County") 
Passaic<-subset(data.new,	County_Name == "Passaic County") 
Salem<-subset(data.new,	County_Name == "Salem County") 
Sussex<-subset(data.new,	County_Name == "Sussex County")
Warren<-subset(data.new,	County_Name == "Warren County") 


table(Hudson$Bridge_Condition)
prop.table(table(Hudson$Bridge_Condition))
#Fair Good    
#123   42
#0.7454545 0.2545455

table(Essex$Bridge_Condition)
prop.table(table(Essex$Bridge_Condition))
#Fair Good 
#407   76 
#0.8426501 0.1573499

table(Union$Bridge_Condition)
prop.table(table(Union$Bridge_Condition))
#Fair Good 
#317   68
#0.8233766 0.1766234

table(Middlesex$Bridge_Condition)
prop.table(table(Middlesex$Bridge_Condition))
#Fair Good 
#396  139
#0.7401869 0.2598131 

table(Somerset$Bridge_Condition)
prop.table(table(Somerset$Bridge_Condition))
#Fair Good 
#228  124 
#0.6477273 0.3522727 

table(Mercer$Bridge_Condition)
prop.table(table(Mercer$Bridge_Condition))
#Fair Good 
#201  172
#0.538874 0.461126 


table(Atlantic$Bridge_Condition)
prop.table(table(Atlantic$Bridge_Condition))
#Fair Good 
#113   61 
#0.6494253 0.3505747 


table(Bergen$Bridge_Condition)
prop.table(table(Bergen$Bridge_Condition))
#Fair Good 
#437  105 
#0.8062731 0.1937269

table(Burlington$Bridge_Condition)
prop.table(table(Burlington$Bridge_Condition))
#Fair Good 
#205   92
#0.6902357 0.3097643 


table(Camden$Bridge_Condition)
prop.table(table(Camden$Bridge_Condition))
#Fair Good 
#182   49
#0.7878788 0.2121212 

table(CapeM$Bridge_Condition)
prop.table(table(CapeM$Bridge_Condition))
#Fair Good 
#45   15
#0.75 0.25 



table(Cumberland$Bridge_Condition)
prop.table(table(Cumberland$Bridge_Condition))
#Fair Good 
#66   30 
#0.6875 0.3125 



table(Gloucester$Bridge_Condition)
prop.table(table(Gloucester$Bridge_Condition))
#Fair Good 
#161   75 
#0.6822034 0.3177966 



table(Hunterdon$Bridge_Condition)
prop.table(table(Hunterdon$Bridge_Condition))
#Fair Good 
#253   93 
#0.7312139 0.2687861 


table(Monmouth$Bridge_Condition)
prop.table(table(Monmouth$Bridge_Condition))
#Fair Good 
#251  142
#0.6386768 0.3613232



table(Morris$Bridge_Condition)
prop.table(table(Morris$Bridge_Condition))
#Fair Good 
#369  103
#0.7817797 0.2182203 


table(Ocean$Bridge_Condition)
prop.table(table(Ocean$Bridge_Condition))
#Fair Good 
#113  112 
#0.5022222 0.4977778 



table(Passaic$Bridge_Condition)
prop.table(table(Passaic$Bridge_Condition))
#Fair Good 
#241   75 
#0.7626582 0.2373418 



table(Salem$Bridge_Condition)
prop.table(table(Salem$Bridge_Condition))
#Fair Good 
#76   33 
#0.6972477 0.3027523 


table(Sussex$Bridge_Condition)
prop.table(table(Sussex$Bridge_Condition))
#Fair Good 
#114   41
#0.7354839 0.2645161 


table(Warren$Bridge_Condition)
prop.table(table(Warren$Bridge_Condition))
#Fair Good 
#195   55
#0.78 0.22 

value<-c(123,42,407,76,317,68,396,139,228,124,201,172,113,61,437,105,205,92,182,49,45,15,66,30,161,75,
         253,93,251,142,369,103,113,112,241,75,76,33,114,41,195,55)

percent<-c(75,25,84,16,82,18,74,26,65,35,54,46,65,35,81,19,69,31,79,21,75,25,69,31,68,32,73,27,64,36,78,22,50.2,49.8,76,24,69.7,30.3,74,26,78,22)





library(plyr)

data<-data.frame(County,Condition,value, percent)
data$label<-paste0(sprintf("%.0f",data$percent), "%")

data<-data.frame(ADT,Condition,value, percent)
data$label<-paste0(sprintf("%.0f",data$percent), "%")

# Load necessary library
library(dplyr)
df <- data.frame (Median_Income = c(83056,74994,98028,102400,135577,95668,77248,114336,100478,81768,84870,60755,98301,
                  148518,118194,131795,81101, 79955,77898, 113640,98867)), (County= c(rep("Hudson County",2), rep("Essex County",2), rep("Union County",2), rep("Middlesex County",2),
rep("Somerset County",2),rep("Mercer County",2),rep("Atlantic County",2),rep("Bergen County",2), rep("Burlington County",2),rep("Camden County",2),rep("Cape May County",2),
                                                                                    rep("Cumberland County",2), rep("Gloucester County",2),rep("Hunterdon County",2),
                                                                                    rep("Monmouth County",2),rep("Morris County",2),rep("Ocean County",2),
                                                                                    rep("Passaic County",2),rep("Salem County",2),rep("Sussex County",2),rep("Warren County",2))
data$Median_income <- Median_Income

df <- data.frame(
  Median_Income = c(83056,74994,98028,102400,135577,95668,77248,114336,100478,81768,84870,60755,98301,
                    148518,118194,131795,81101, 79955,77898, 113640,98867),



# Check column names to verify the required columns are present
colnames(data)


# Specify the multiple regression model
model <- lm(Condition ~ Median_Income + County, data = Median_Income, County)

summary(model)

# Summary of the model for detailed results
summary(model)

# Checking assumptions and residuals
par(mfrow = c(2, 2))
plot(model)



# Grouped
ggplot(data, aes(fill=Condition, y=value, x=County)) + 
  geom_bar(position="dodge", stat="identity")+
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust=1))

ggplot(data, aes(fill=Condition, y=value, x=County)) + 
  geom_bar(width = .7, stat="identity")+
  geom_text(aes(y=value, label=label),size =3)+
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust=1))

#ADTPlot
ggplot(data, aes(fill=ADT, y=Condition, x=County)) + 
  geom_bar(position="dodge", stat="identity")+
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust=1))





# Creating a data frame with three variables: "Name", "Age", and "Score"
df <- data.frame(
  Median_Income = c(83056,74994,98028,102400,135577,95668,77248,114336,100478,81768,84870,60755,98301,
                    148518,118194,131795,81101, 79955,77898, 113640,98867),
  Bad = c(123,407,317,396,228,201,113,437,205,182,45,66,161,253,251,369,113,241,76,114,195)  )
# Assuming your data frame is called df and the variables you want to correlate are x and y
correlation <- cor.test(df$Median_Income, df$Bad, method = "spearman")
print(correlation)
 
cor.test(df$Median_Income, df$Bad, method = "kendall")








#0.75,0.84,0.82, 0.74, 0.64, 0.54, 0.65,0.81, 0.69,0.79,0.75,0.69,0.68,0.73,
#0.64,0.78,0.50,0.76,0.69,0.74,0.78
#Name = c("Hudson County","Essex County","Union County","Middlesex County",
"Somerset County","Mercer County","Atlantic County","Bergen County",
"Burlington County","Camden County","Cape May County",
"Cumberland County","Gloucester County","Hunterdon County",
"Monmouth County","Morris County","Ocean County",
"Passaic County","Salem County","Sussex County","Warren County"),
class(df)
# Print the data frame
print(data)




# Assuming your data frame is called df and the variables you want to correlate are x and y
correlation <- cor(df$x, df$y, method = "spearman")
print(correlation)


