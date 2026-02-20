#create df
names =c("Carrol","Mike","John")
gender = c("Female", "Male", "Male")
height = c(160, 175, 173)
weight = c(49, 89, 77)
age = c(35, 36, 41)
df = data.frame(names,gender,height,weight,age)
View(df)

#display row 1 until 2
df[1:2,]

#difference
df["gender"]
df$gender

#difference
df[1:2]
df[c(1,2)]

#access
df[df$names=="Mike",]
df[df$names=="Fufu",]

#adding new data
print("Before Adding:\n")
print(df)
newDf = rbind(df, data.frame(names = c("Suuria","Malik"),
                             gender = c("Female","Male"),
                             height = c(156,169),
                             weight = c(56,81),
                             age = c(23, 28)))
print("After Added rows:\n")
print(newDf)

#merging dataframe
gender = c("Female", "Male", "Male","Female","Male")
height = c(160, 175, 173,156,169)
weight = c(49, 89, 77,56,81)
age = c(35, 36, 41,23, 28)
names =c("Carrol","Mike","John","Suuria","Malik")
df1 = data.frame(names,gender,height,weight,age)

states = c("Selangor","Perak","Melaka")
names = c("Carrol","John","Malik")
df2 = data.frame(names, states)

dfMerge = merge(df1, df2, by = "names", all= TRUE)


#remove rows
newDf2 = newDf[-2,]

#modify
newDf3 = newDf
newDf3[1, "age"] <- 30
newDf3[4, "height"] <- 152

#importing data frame and handling missing values
getwd()
library(readr)
data_cv <- read.csv("C:/Users/Ameer/Documents/my_covid.csv")
head(data_cv, 5)
summary(data_cv)

#export dataset
#remove seq 10 until 13
newdf<- data_cv[-seq(10, 13), ]
#remove 10,13,7,4
newdf <- data_cv[-c(10, 13, 7, 4), ]
View(newdf)
write.csv (newdf, "C:/Users/Ameer/Documents/my_covid.csv")

#creating a vector of integers having NAs.
a<-c(1:5, rep(NA,3),6:10)
a
#sum vector
sum(a)
#selecting only integer values
b<-a[!is.na(a)]
b
#sum new vector
sum(b)

#replacing NA with 0
a<-c(seq(1,10,3), rep(NA,4), seq(10,2,-2))

a
a[is.na(a)]<-0
a

#replace NA with mean value
a<-c(seq(1,10,3), rep(NA,4), seq(10,2,-2))
m <- mean(a, na.rm = TRUE)
a[is.na(a)]<- m
a

#import dataset having NAs
df <- read.csv("C:/Users/Ameer/Documents/NAexample.csv")
is.na(df)
is.na(df["VarA"])
mean(df$VarA)
mean(na.omit(df$VarA))

df$VarA[is.na(df$VarA)]<-sd(na.omit(df$VarA))
df$VarB[is.na(df$VarB)]<-mean(df$VarB,na.rm=TRUE)
df$VarC[is.na(df$VarC)]<-median(df$VarC,na.rm=TRUE)
View(df)

#removing bad values
library(readr)
df_raw <- read.csv("ex3_raw.csv")
df_cleaned <- df_raw
df_logrm <- data.frame(TagsValue=character(), Definition=character(), Value=character())
rows_to_remove <- c()

for (i in 1:nrow(df_raw))
{
  if (df_raw[i, 2] == "Bad value" && df_raw[i, 3] == "Garbage")
  {
    rows_to_remove <- c(rows_to_remove, i)
    # Log the removed bad values
    df_logrm <- rbind(df_logrm, c(df_raw[i, 1], df_raw[i, 2],df_raw[i, 3]))
    # Save the index for the rows to be removed
  }
}
df_cleaned <- df_cleaned[-rows_to_remove, ]
View(df_cleaned)
View (df_logrm)


#data normalization
data(iris)
head(iris)
str(iris)
iris$Sepal.Length_norm <- (iris$Sepal.Length -
                             min(iris$Sepal.Length)) /
  (max(iris$Sepal.Length) - min(iris$Sepal.Length))
head(iris)

#data standardization
iris$Sepal.Length
mean_value <- mean(iris$Sepal.Length)
mean_value
sd_value <- sd(iris$Sepal.Length)
sd_value
z_manual <- (iris$Sepal.Length - mean_value) / sd_value
z_manual
iris$Sepal.Length_z_manual <- (iris$Sepal.Length - mean_value) / sd_value
head(iris)
iris$Sepal.Length_z <- scale(iris$Sepal.Length)
head(iris)

#convert categorical to numerical
data(iris)
head(iris)
class(iris$Species)
levels(iris$Species)
iris$Species_numeric <- as.numeric(iris$Species)
head(iris)