# Data
d <- data.frame(ID=1:5, Age=c(25,30,35,28,40), Score=c(4,5,3,4,5))

# 1. Histogram
hist(d$Age, col="skyblue", main="Customer Age Distribution", xlab="Age", ylab="Frequency")

# 2. Pie Chart
pie(table(d$Score), labels=names(table(d$Score)), main="Satisfaction Scores")

# 3. Stacked Bar Chart
d$Group <- cut(d$Age, c(20,30,40), labels=c("20-30","31-40"))
barplot(table(d$Group,d$Score), col=rainbow(3),
        main="Satisfaction by Age Group",
        xlab="Age Group", ylab="Count", legend=TRUE)

# 4. Word Cloud
install.packages("wordcloud")   # Run once
library(wordcloud)
txt <- c("good service","excellent support","good quality",
         "fast delivery","excellent service")
wordcloud(txt, colors=rainbow(6))


