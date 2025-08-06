#install.packages("tidyverse", dependencies=TRUE)
#install.packages("Hmisc", dependencies=TRUE)
library(tidyverse)
library(Hmisc)

d <- read_csv("https://stats.idre.ucla.edu/stat/data/rdm/patient_pt1_dm.csv")

# row 3 column 2
d[3,2]
# rows 2 and 4 of columns age
d[c(2,4), "age"]
# all columns for row 10
d[10,]
# all rows of column "pain"
d[,"pain"]
# subsetting with $ creates a numeric vector, which itself can be subset
d$age[2:3]

# # Logical Subsetting

# logical comparison results in a logical vector
d$age > 60
# when placed in [] before the comma, rows with TRUE are selected
#  this returns columns age and pain for observations where age > 60
d[d$age>60, c("age", "pain")]

# # Functions

# specifying arguments by name
seq(from=1, to=5, by=1)
# specifying arguments by position
seq(10, 0, -2)

# # Data Cleaning and Missing Values

summary(d)

# detailed summaries of variables
describe(d)

# # Suspicious Variables

describe(d[,c("age", "sex", "test1")])
plot(describe(d))

# # Converting Suspicious Variables to Missing

# change all impossible age values to NA 
#  assume all adults in this dataset
d$age[d$age<18|d$age>120] <- NA
# remember to use quotes for character variables
d$sex[d$sex == "12.2"] <- NA

d[d==-99] <- NA
d[d==-98] <- NA
d[d=="not assessed"] <- NA

# # Complete Cases

# which cases are complete
complete.cases(d)
# number of complete cases
sum(complete.cases(d))
# create a dataset of complete cases
d_comp <- d[complete.cases(d),]

# Color indicated the number of missing values for that variable
plot(describe(d))
plot(describe(d), which="continuous")

# # Data Management with dplyr

# all variables for patients with pain>=9
pain9 <- d[d$pain>=9,]
pain9

# subset to females with pain >= 9
dfhp <- filter(d, sex=="female", pain>=9)
dfhp

# select those not in UCLA, who are either younger than 40 or older than 60
filter(d, hospital!="UCLA", age<40 | age>60)

# select 4 variables
d_small <- select(d, hospid, docid, age, cancerstage)
head(d_small, n=3)

# get hospital variables
dhosp <- select(d, starts_with("hosp"))
names(dhosp)

# get "test1" and "test2" variables using num_range
tests <- select(d, num_range("test", 1:2))
names(tests)

# put the two test vars first while renaming them, 
#   then everything else
tests_first <- select(d, t1=test1, t2=test2, everything())
names(tests_first)

# sort, with males before females, then by age, youngest first
arrange(d, desc(sex), age) 

# # Transforming Variables into New Variables using mutate()

# create age category variable, and highpain binary variable
d <- mutate(d,
            agecat = cut(age, breaks=c(30,40,50,60,70,120)),
            highpain = pain > mean(pain))
table(d$agecat, d$highpain)

# group_by creates a grouped_df (grouped data frame) class structure

by_doc <- group_by(d, docid)
class(by_doc)

# Create summaries of patients by doctor

pat_summ <- summarise(by_doc,
                      n_pat = n(), # number of patients
                      longest_los = max(lengthofstay), # longest length of stay
                      avg_age = mean(age), # average age
                      n_stage_four = sum(cancerstage=="IV") # number of stage IV patients 
)
pat_summ

# # The Pipe Operator 

# a dataset of age and pain for females younger than 40
f40 <- filter(d, sex=="female" & age<40)
f40_small <- select(f40, age, pain)
f40_small

# start with d, then filter rows, then select variables
f40_small <- d %>%   
  filter(sex=="female" & age<40) %>% 
  select(age, pain)
f40_small


# create a plot of average age vs tumor size 
#   by doctors, for doctors with more than 5 patients
g1 <- d %>%     
  group_by(docid) %>%  
  summarise(n_pat=n(),   
            avg_age=mean(age), 
            avg_tumor=mean(tumorsize)) %>%   
  filter(n_pat > 5) %>%  
  ggplot(aes(x=avg_age, y=avg_tumor)) + geom_point() +
  geom_smooth() 
g1

d %>% 
  filter(age < 40) %>% 
  lm(tumorsize ~ age, data=.) # the . is the filtered dataset

# # Appending and Merging

# new data set that contains the same variables as d, except is missing 2 of them
d2 <- read_csv("https://stats.idre.ucla.edu/stat/data/rdm/patient_pt2_dm.csv")
# rows and columns of d2 and d
dim(d2)
dim(d)

# a new variable called source is added to the beginning of the dataset
d3 <- bind_rows(d, d2, .id="source")
# these are the rows where the datasets meet
#  hospital is found in both datasets, agecat and highpain are not
select(d3, source, hospital, agecat, highpain)[118:123,]
# this will work because we restrict d to only variables common to both
drbind <- rbind(d[,1:24], d2)

# # Merging datasets with dplyr joins
d_doc <- read_csv("https://stats.idre.ucla.edu/stat/data/rdm/doctor_dm.csv")

# select one non-matching and one matching doctor from each to demo joins
#   just a few variables from d3
d3.1 <- select(filter(d3, docid == "1-21" | docid == "2-178"),
               docid, sex, age, test1, test2)
d_doc.1 <- filter(d_doc, docid == "3-407" | docid == "2-178")

# first a look at the two datasets to be merged
#  2 rows for docid 2-178 in d3.1
d3.1

d_doc.1

# only matching rows returned
#   2-178 from d_doc.1 matched twice to 2-178 in d3.1
inner_join(d3.1, d_doc.1)

# all rows from d3.1 returned
left_join(d3.1, d_doc.1)

# all rows from both returned
full_join(d3.1, d_doc.1)

# # Tidy Data

# data at multiple levels - patients nested in doctors
d %>% 
  inner_join(pat_summ) %>% 
  select(sex, age, lengthofstay, docid, avg_age, longest_los) %>% 
  head(n=3)

# # Untidy Data

dept <- read_csv("https://stats.idre.ucla.edu/stat/data/rdm/dept1.csv")
dept

# the new column "year" uses the column headings as values,
#  the new column "graduates" will be the collapsed values
#  we do not want to collapse id
dept_by_year <- dept %>% 
  pivot_longer(names_to="year", values_to="grad", -id)

# # Multiple Variables in One Column

worms <- read_csv("https://stats.idre.ucla.edu/stat/data/rdm/worms.csv")
worms


by_worm <- worms %>% 
  pivot_wider(names_from=feature, values_from=measure)

table5 %>% 
  separate(col=rate, into=c("cases", "population"), sep="/") %>% 
  unite(col="year", century, year, sep="")

# # In-class exercise 1

ex1 <- read_csv("https://stats.idre.ucla.edu/stat/data/rdm/exercise_1.csv")
ex1

ex1 %>% 
  pivot_longer(names_to="group", values_to="score", -class)

ex1 %>% 
  pivot_longer(names_to="group", values_to="score", -class) %>% 
  separate(group, into=c("gender", "ses"), sep="_")

ex1 %>% 
  pivot_longer(names_to="group", values_to="score", -class) %>% 
  separate(group, into=c("gender", "ses"), sep="_") %>% 
  filter(gender=="f", ses=="low"|ses=="mid")

ex1 %>% 
  pivot_longer(names_to="group", values_to="score", -class) %>% 
  separate(group, into=c("gender", "ses"), sep="_") %>% 
  filter(gender=="f", ses=="low"|ses=="mid") %>% 
  group_by(ses) %>% 
  summarise(meanscore=mean(score))

# string dates have no numeric value, so this errors
# "2018-03-05" + 1

# # as.Date()

# as.Date only accepts a couple of formats by default
# good
as.Date("2015-02-14")

# bad
# as.Date("02/14/2014")

# specify a format to fix
as.Date("02/14/2014", format="%m/%d/%Y")

a <- as.Date("1971-01-01")
class(a)
# days since 1970-01-01
as.numeric(a)
# date arithmetic
a - as.Date("1970/12/31")
## Time difference of 1 days
a + 2

# # Package Lubridate

library(lubridate)

d <- read_csv("https://stats.idre.ucla.edu/stat/data/rdm/dates.csv")
d

# no format specifications needed
# just ordering y,m, and d
dates <- data.frame(f1=mdy(d$fmt1), f2=mdy(d$fmt2),
                    f3=ymd(d$fmt3), f4=ymd(d$fmt4))
dates

# month day year hour minute second
mdy_hms(d$decision_time)

# POSIXct is a standard way of representing calendar time
class(mdy_hms(d$decision_time))

# we'll use this for our dates variable
dates$decision_time <- mdy_hms(d$decision_time, tz="US/Pacific")
dates$decision_time
# first 20 valid time zones
head(OlsonNames(),  n=20)


# we'll use the first column of our dates dataset
dates$f1
# day of the month
day(dates$f1)
# day of the year
yday(dates$f1)


# weekday as numbers
wday(dates$f1)
# weekday with labels
wday(dates$f1, label=TRUE)
# month of the year
month(dates$f1)


# # Extracting information from POSIXct variables

#break up the time variable decision time
#display as a data.frame with 4 columns
with(dates,  ## with() tells R to look for variables in object "dates"
     data.frame(time=decision_time, h=hour(decision_time),
                m=minute(decision_time), s=second(decision_time)))

#2016 is a leap year
# the intuitive result
ymd("2015-02-14") + years(2) 


# the exact result

ymd("2015-02-14") + dyears(2)

# # Managing Strings

centers <- read_csv("https://stats.idre.ucla.edu/stat/data/rdm/stats_centers.csv")
centers

# # Concatenating strings

# element-by-element concatenation
paste(centers$ROOM, centers$BUILDING)

# separate with comma and space

paste(centers$CITY, centers$STATE, sep=", ")

# separate with comma and space
paste(1:4, centers$UNIVERSITY)
# separate with comma and space

paste(centers$CITY, centers$STATE, c("USA", NA), sep=", ")

# put everything into a single string with collapse
paste(1:4, centers$UNIVERSITY, collapse="; ")

# default is no separating character
str_c(centers$CITY, centers$STATE)

# separate with comma and space
str_c(centers$CITY, centers$STATE, c("USA", "USA", "USA", NA), sep=", ")

# concatenate CITY and STATE as citystate, then remove them
centers <- unite(centers, col="citystate", CITY, STATE, sep=", ")
centers

# start at first, end at third character
substr(centers$BUILDING, 1, 3)

# specifying an end longer than the entirety of the string
#   results in truncation
str_sub(centers$UNIVERSITY, 2, 6)

# start from third to last, end at last
str_sub(centers$UNIVERSITY, -3, -1)


# change the first character of the ROOM variable to "R"
substr(centers$ROOM, 1, 1) <- "R"
centers$ROOM
# change the last 2 characters of citystate to US
str_sub(centers$citystate, -2, -1) <- "US"
centers$citystate

# # Changing Case

# lower case city names
tolower(centers$citystate)
# change variable names to lower case
names(centers) <- tolower(names(centers))
names(centers)

# stat center names
centers$name
# row numbers of names with "STAT"
grep(pattern="STAT", centers$name)
# we can use those indices to subset
centers$name[grep(pattern="STAT", centers$name)]
# or just use value=TRUE to get the words directly
grep(pattern="STAT", centers$name, value=TRUE)

# # Substitution with sub()

# change STAT to STATISTICAL
centers$name <- sub("STAT", "STATISTICAL", centers$name)
centers$name 

# # Regular Expressions

# vector of dates formatted in two different ways
four_dates <- c("09-12-2018", "2015-11-13", 
                "03-24-2016", "2017-05-12")
# the regular expression means,
# 2 numbers, hyphen, 2 numbers, hyphen, 4 numbers
grep("[0-9]{2}-[0-9]{2}-[0-9]{4}", 
     four_dates, value=TRUE)

# the replacement expression \\3-\\1 means:
# put the substring captured in the 3rd set of parentheses first,
#  then a hyphen, then the substring captured in
#  the first set of parenetheses
sub("([0-9]{2}-[0-9]{2})(-)([0-9]{4})", "\\3-\\1",
    four_dates)
# # In-class Exercise 2

ex2 <- read_csv("http://stats.idre.ucla.edu/stat/data/rdm/exercise_2.csv")
ex2

# # # 2.1. First, let’s convert all of the column names to lower case so that they’re easier to work with.
# # # What function do we want to use with names() to do this?

# how to change these to lower case?
names(ex2)

# # # Use tolower()
# how to change these to lower case
names(ex2) <- tolower(names(ex2))
names(ex2)

# # # 2.2. Currently, all the date variables are character. We want them converted to Date (or POSIXct for the time variable). First, there are some data entry issues. We see that the year in “Treat2” that years are in the 2100s rather than the 2000s, so first let’s fix that.
# fix these
ex2$treat2

# # # How can we use sub() to match a pattern and fix the error?
# # # Match the pattern 211 and substitute with replacement 201:

# don't match to "21", you will match dates where day is the 21st
#  (e.g. 07-21-2113)
ex2$treat2 <- sub("211", "201", ex2$treat2)
ex2$treat2

# # # 2.3. Now let’s concatenate deathday and timeofdeath together so we can create a POSIXct date-time variables, but let’s keep the old variables.
# concatenate these together
select(ex2, deathday, timeofdeath)

# # # How can we do that?
# # # Use either paste() or str_c():

# concatenate these together
ex2$deathtime <- paste(ex2$deathday, ex2$timeofdeath)
ex2$deathtime

# # # 2.4. Now let’s change “admit”, “treat1”, “treat2”, and “deathday” to Date and deathtime to POSIXct.

select(ex2, admit, treat1, treat2, deathday, deathtime)

# # # What function(s) do we want to conver to Date? And what to convert to POSIXct?
# # # We want mdy() to convert admit, treat1, treat2, and deathday to Date. We want mdy_hms() to convert deathtime to POSIXct:

ex2 <- ex2 %>% 
  mutate(admit=mdy(admit),
         treat1=mdy(treat1),
         treat2=mdy(treat2),
         deathday=mdy(deathday),
         deathtime=mdy_hms(deathtime))
# now everything has the correct class
str(ex2)

# # # # Complete exercises section 7


# # Efficient Coding with Functions and Looping

## gender and 4 test scores
hsb <- read_csv("https://stats.idre.ucla.edu/stat/data/rdm/hsb_small.csv")
hsb

# first do it for read
hsb$read
# put the min and max in a vector
min_max_read <- c(min(hsb$read), max(hsb$read))
# we don't want the min and max (the ! means not)
!(hsb$read %in% min_max_read)
# take all but the min and mix
trim_read <- hsb$read[!(hsb$read %in% min_max_read)]
trim_read
# mean of trim_read
trmean_read <- mean(trim_read)
trmean_read


# repeat for write
min_max_write <- c(min(hsb$write), max(hsb$write))
trim_write <- hsb$write[!(hsb$write %in% min_max_write)]
trmean_write <- mean(trim_write)
# then repeat for math and science...
# 6 more lines of code

trim_mean <- function(x) {
  min_max <- c(min(x), max(x)) # x is the input numeric vector
  x <- x[! x %in% min_max]
  mean(x) ## last line, so returned as output
}

# now use it!
c(trim_mean(hsb$read), trim_mean(hsb$write),
  trim_mean(hsb$math), trim_mean(hsb$science))

# # Modifying the Function

# you only have to change the function once to reestimate 4 new trimmed means
trim_mean_min <- function(x) {
  x <- x[x != min(x)]  # now just trimming the min
  mean(x) 
}

c(trim_mean_min(hsb$read), trim_mean_min(hsb$write),
  trim_mean_min(hsb$math), trim_mean_min(hsb$science))

# # # Even better, we can add a second argument that allows you to choose whether to trim just the minimum, or both the min and max. Here the second argument is called trim=, and it is set by default to “both”, which causes the function to trim both the min and max. If the user passes “min” to trim= instead, it will trim just the min.

# be default, we will trim both the min and max

trim_mean_both <- function(x, trim="both") {
  min_max <- c(min(x), max(x))
  if (trim == "min") {     # if trim="min", trim just the min
    min_max <- min_max[1]  # subset min_max to its first element, the min
  }
  x <- x[! x %in% min_max]
  mean(x)
}
#defaults to trimming both
trim_mean_both(hsb$read)
# just trim the min
trim_mean_both(hsb$read, trim="min")

# # Looping For Loops

# keyword for, then loop control variable, i, and vector 1:5 inside ()
for (i in 1:5) {  
  print("Hello world!") 
}

# create a vector to hold values first
result <- rep(0, 5)
# i is used as a row number and in the calculation
for (i in 1:5) {
  result[i] <- i*5
}
result

# # Looping over variables

# we want the test score columns
names(hsb)
# loop over columns 2 through 4
for (col in 2:4) {
  print(mean(hsb[[col]])) ## use [[]] when extracting by column number 
}

# we want the test score columns, so drop the first
mycols <- names(hsb)[-1]
mycols
# loop over columns 2 through 4
for (col in mycols) {
  print(mean(hsb[[col]])) ## use [[]] to extract a column vector by name
}

# let's add trim means to the dataset
for (col in mycols) {
  hsb$tm <- trim_mean(hsb[[col]])  # add new trim mean to dataset, call it "tm" temporarily
  newname = paste("tm", col, sep="_") # create new variable name like tm_read
  names(hsb)[ncol(hsb)] <- newname # replace last variable name, currently tm, with newname
}
# the result
hsb

# # In-class exercise 3

## gender and 4 test scores
ex3 <- read_csv("https://stats.idre.ucla.edu/stat/data/rdm/exercise_3.csv")

# notice the missing data codes
ex3

# # # 3.1 First, let’s write a function that accepts a vector and performs 3 operations on that vector:

# make a copy of ex3$q1 to practice
x <- ex3$q1
x
# this returns a logical vector

x == -99
# we can use that to logical vector to find the -99 and convert to NA

x[x == -99] <- NA
x
# use mean() with na.rm=TRUE to take mean, ignoring missing values

meanx <- mean(x, na.rm=TRUE)
meanx

# this expression will assign TRUE to x_bin if x >= meanx, FALSE otherwise, unless x==NA
x_bin <- (x > meanx)
x_bin

# using as.numeric() on a TRUE/FALSE vector will convert it to 1/0
as.numeric(x_bin)

# # # 3.2 Now let’s write a function to perform these 3 operations on any vector.

# function header

dichotomize <- function(x) {
  
}

# # # 3.3 Now let’s fill in the body of the function with the operations. We can use the code we wrote before when practicing on vector x:

# function body filled in
dichotomize <- function(x) {
  x[x == -99] <- NA             # convert -99 to NA
  meanx <- mean(x, na.rm=TRUE)  # take mean, ignoring NA
  x_bin <- (x > meanx)          # convert to TRUE/FALSE
  as.numeric(x_bin)             # return TRUE/FALSE converted to 1/0
}

# check if it works
dichotomize(ex3$q1)

# # # 3.4 Finally, we will write for loop to use this function on the 3 variables in our dataset, adding the 3 new variables to the dataset as new columns.
dichotomize <- function(x) {
  x[x == -99] <- NA             
  meanx <- mean(x, na.rm=TRUE)  
  x_bin <- (x > meanx)
  as.numeric(x_bin)             
}
# for loop, col iterates over q1, q2, q3
for (col in c("q1", "q2", "q3")) {
  newcolname <- paste(col, "_bin", sep="")   # creates a new column name that appends "_bin" to old column name
  ex3$newvar <- dichotomize(ex3[[col]])  # call dichotomize() on current col, store in new variable temporarily named newvar
  names(ex3)[ncol(ex3)] <- newcolname  # rename the last variable (newvar) to newcolname
}
# view the results
ex3

# # # # Complete exercises section 8 and the final integration challenge


