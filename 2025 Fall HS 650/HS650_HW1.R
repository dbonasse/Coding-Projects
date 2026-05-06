# HW 1
# Fall 2025, DSPA (HS650)
# Name: Dominic Bonasse
# SID: ####-8820
# UMich E-mail: dbonasse@umich.edu

# I certify that the following paper represents my own independent work and
# conforms with the guidelines of academic honesty described in the UMich
# student handbook.

# Problem 1.1 ----

library(rvest)
hpiDataURL <- read_html("https://wiki.socr.umich.edu/index.php/SOCR_Data_Dinov_010309_HousingPriceIndex")
hpiData <- html_table(html_nodes(hpiDataURL, "table")[[1]])
hpiData_wide <- reshape(as.data.frame(hpiData), direction="wide", idvar="State", timevar="Year", sep="")
View(hpiData_wide)

# Problem 1.2 ----

schizDataURL <- read_html("https://wiki.socr.umich.edu/index.php/SOCR_Data_Oct2009_ID_NI")
schizData <- as.data.frame(html_table(html_nodes(schizDataURL, "table")[[1]]))

# Extract first 10 subjects
View(head(schizData, n=10))

# Find the cases for which L_caudate < 160
View(schizData[schizData$L_caudate < 160])

# Sort the subjects based on L_caudate values in descending and ascending order
View(schizData[order(schizData$L_caudate, decreasing=TRUE), ])
View(schizData[order(schizData$L_caudate, decreasing=FALSE), ])

# Generate frequency and probability tables for Age, FS_IQ, and Sex
print("Frequency and probability tables for Age:")
table(schizData$Age)
prop.table(schizData$Age)
print("Frequency and probability tables for FS_IQ:")
table(schizData$FS_IQ)
prop.table(schizData$FS_IQ)
print("Frequency and probability tables for Sex:")
table(schizData$Sex)
prop.table(schizData$Sex)

# Compute the mean Age and the correlation between Age and FS_IQ
print("Mean Age:")
mean(schizData$Age)
print("Correlation between Age and FS_IQ:")
cor(schizData$Age, schizData$FS_IQ)

# Plot Histogram and density of R_fusiform_gyrus, and draw scatterplot L_fusiform_gyrus and L_insular_cortex
hist(schizData$R_fusiform_gyrus)
plot(density(schizData$R_fusiform_gyrus))
plot(schizData$L_fusiform_gyrus, schizData$L_insular_cortex)

# Problem 1.3 ----

randNorm <- rnorm(10000)
randStudents <- rt(5000, 5)
qNorm <- quantile(scale(randNorm), probs = seq(from=0.01, to=0.99, by=0.01))
qStudents <- quantile(scale(randStudents), probs = seq(from=0.01, to=0.99, by=0.01))
plot(qNorm, qStudents)
qqnorm(randStudents)

# Problem 1.4 ----

myMode <- function(input){
  # Explanation: frequency table of input is taken,
  # table is turned into data frame to access Freq column,
  # max is used to find highest frequency,
  # which is used to find index of highest frequency,
  # index of highest frequency is used on input to find mode
  if(!is.data.frame(input)){
    return(input[which.max(data.frame(table(input))$Freq)])
  }
  
  # For data frames, convert to vector and then same thing
  else{
    dfUnlisted = data.frame(table(c(unlist(input, use.names=FALSE))))
    return(dfUnlisted$Var1[which.max(dfUnlisted$Freq)])
  }
}

# Unit tests

myMode(1)                              # should be 1
myMode(c(1,"a","a"))                   # should be "a"
myMode(matrix(c(1,1,2,3,2,1), nrow=2)) # should be 1
df <- data.frame(
  Letters = c("a","a","b"),
  Numbers = c(1,2,3)
)
myMode(df)                             # should be "a"
myMode(randNorm)
myMode(randStudents)
