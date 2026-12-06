#chapter 9. Kmeans
#install.packages("factoextra")
#library(factoextra)

#example finding teen market segments
#step 2 exploring and preparing the data
teens <- read.csv("snsdata.csv", stringsAsFactors = TRUE)
str(teens)

#look at missing data for female variable
table(teens$gender)
table(teens$gender, useNA = "ifany")

#look at missing data for age variable
summary(teens$age)

#eestimate age outliers
teens$age <- ifelse(teens$age >= 13 & teens$age <20, teens$age, NA)
summary(teens$age)

#reassign missing gender values to "unknown"
teens$female <- ifelse(teens$gender =="F" & 
                         !is.na(teens$gender),1,0)
teens$no_gender <- ifelse(is.na(teens$gender),1,0)

#check our recoding worked
table(teens$gender, useNA = 'ifany')
table(teens$female, useNA ='ifany')
table(teens$no_gender, useNA = 'ifany')

#find the ean age by cohort
mean(teens$age)
mean(teens$age, na.rm = TRUE)

#age by cohort
aggregate(data = teens, age ~ gradyear, mean, na.rm = TRUE)

#create a vector with the average age for each gradyear, repeated by person
ave_age <- ave(teens$age, teens$gradyear,
               FUN = function(x) mean(x, na.rm =TRUE))

teens$age <- ifelse(is.na(teens$age), ave_age, teens$age)
summary(teens$age)

interests <- teens[5:40]
interests_z <- as.data.frame(lapply(interests, scale))
summary(interests$basketball)
summary(interests_z$basketball)

set.seed(2345)
teen_clusters <- kmeans(interests_z, 5)

teen_clusters$size
teen_clusters$centers

##STEP 5
teens$cluster <- teen_clusters$cluster

teens[1:5, c("cluster", "gender", "age", "friends")]

aggregate(data =teens, female ~cluster, mean)
aggregate(data =teens, age ~cluster, mean)
aggregate(data =teens, friends ~cluster, mean)
