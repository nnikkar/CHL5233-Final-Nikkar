set.seed(123)
age <- sample(18:80, 100, replace = TRUE)
age[1:4] <- 999
age[5:7] <- -1
age[8:9] <- 777
age[10] <- NA_real_
