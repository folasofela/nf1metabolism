# options(repos=c("https://hydromad.github.io",getOption("repos")))
# install.packages("hydromad")
# install.packages("lubridate")
# install.packages("survival")
# install.packages("latticeExtra")
# install.packages("latticeExtra", repos = "http://R-Forge.R-project.org")
# install.packages("dplyr")
# install.packages("R.matlab")
# install.packages("changepoint")

library(survival)
library(hydromad)
library(lubridate)
library(dplyr)
library(R.matlab)
library(changepoint)
# filemat <- R.matlab::readMat("speed11525.mat")

coldcoma <- function(matlabfile, csvname) {
  filemat <- R.matlab::readMat(matlabfile)
  fola <- as.data.frame(filemat)
  myfxn <- function(X) {
    eventseq(X, thresh = 40, mindur = 10, mingap = 5)
  }

  library(lubridate)

  fola$count <- 1:nrow(fola)
  fola$datetime <- as.Date(dseconds(fola$count))

  library(dplyr)
  library(hydromad)
  cool <- zoo(fola, order.by = as.POSIXlt(fola$datetime))


  wow1 <- sapply(cool, myfxn)
  wala <- as.data.frame(wow1)
  wala$datetime <- hms::hms(as.numeric(index(cool)))

  final <- as.data.frame(wala)
  num_cols <- setdiff(names(final), c("datetime", "count"))
  # print(num_cols)

  summary(wala)
  # max value in each column, no TITLE, just the values
  # hi<- apply(wala, 2, max)
  hi <- unname(apply(wala, 2, max))
  csv_output <- paste(hi, collapse = ",")
  print(csv_output)
  #
  mybiglist <- list()
  um <- for (col in num_cols)
  {
    answer <- wala %>%
      filter(final[col] > 50) %>%
      summarize(min(datetime))
    name <- paste(col)
    tmp <- list(answer)
    mybiglist[[col]] <- tmp
  }
  df <- data.frame(matrix(unlist(mybiglist), nrow = length(mybiglist), byrow = TRUE))
  df$Time <- as.numeric(df$matrix.unlist.mybiglist...nrow...length.mybiglist...byrow...TRUE.)
  df$Time <- if_else(df$matrix.unlist.mybiglist...nrow...length.mybiglist...byrow...TRUE. == "Inf", max(df$Time[is.finite(df$Time)]), df$Time)
  df$status <- if_else(df$matrix.unlist.mybiglist...nrow...length.mybiglist...byrow...TRUE. == "Inf", 0, 1)


  plot(survfit(Surv(Time, status) ~ 1, data = df),
    xlab = "Seconds",
    ylab = "Overall survival probability"
  )
  write.csv(df, paste("Survival", csvname, ".csv"))
}

coldcoma("speed11525.mat", "speed11525")
