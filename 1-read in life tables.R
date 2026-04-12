# This program imports 2019 and 2020 life table data for five racial/ethnic
# populations.


options(scipen = 999)  # remove scientific notation for mx and qx series

# Data are imported directly from the NCHS FTP. They are stored as .xlsx files.
install.packages("curl")
library(curl)
library(readxl)

# LifeIneq package
# This package contains the ineq() function to calculate e-dagger.
# https://rdrr.io/github/alysonvanraalte/LifeIneq/f/vignettes/intro_to_lifeineq.Rmd
remotes::install_github("alysonvanraalte/LifeIneq")
library(LifeIneq)



############################## 2019 life tables ############################## 

# Women, 2019 ----

## Life table for Hispanic women, 2019 ----

url <- "https://ftp.cdc.gov/pub/Health_Statistics/NCHS/Publications/NVSR/70-19/Table06.xlsx"
destfile <- "Table06.xlsx"
curl_download(url, destfile)
F_2019_HIS <- read_excel(destfile, 
                         range = "A4:G104",
                         col_names = c("age","qx","lx","dx","Lx","Tx","ex"))

# Add rates
F_2019_HIS$mx <- F_2019_HIS$dx / F_2019_HIS$Lx

# Remove row for age 100
F_2019_HIS <- F_2019_HIS[0:100, ]

# Create 10 blank rows
F_2019_HIS[nrow(F_2019_HIS) + 1:11, ] <- NA

# Age is a character variable with intervals 0-1, 1-2 ,etc.. I just want the
# starting age, beginning with 0.
F_2019_HIS$x <- 0:110

# Create variables for year, sex, and race/ethnicity
F_2019_HIS$year <- 2019
F_2019_HIS$re <- "HIS"
F_2019_HIS$sex <- "F"

# Reorder the columns so x (age) is first and remove the character age variable.
F_2019_HIS <- F_2019_HIS[, c(10:12, 9, 8, 2:7)]

# Check class of all variables - all life table functions are numeric
sapply(F_2019_HIS, class)

# Kannisto coefficients
F_2019_HIS_85_99 <- F_2019_HIS[F_2019_HIS$x >= 85 & F_2019_HIS$x <=99, ]
coef_F_2019_HIS_85_99 <- glm(F_2019_HIS_85_99$mx ~ F_2019_HIS_85_99$x, 
                             family = binomial)[["coefficients"]]
coef_F_2019_HIS_85_99[1]  # Intercept
coef_F_2019_HIS_85_99[2]  # Slope

# Life table functions at ages 100-110
F_2019_HIS$mx[101:111] <- exp(coef_F_2019_HIS_85_99[1]+coef_F_2019_HIS_85_99[2]*F_2019_HIS$x[101:111])/(1+exp(coef_F_2019_HIS_85_99[1]+coef_F_2019_HIS_85_99[2]*F_2019_HIS$x[101:111]))
rm(F_2019_HIS_85_99)

F_2019_HIS$qx[101:110] <- F_2019_HIS$mx[101:110] / (1 + .5*F_2019_HIS$mx[101:110])
F_2019_HIS$qx[111] <- 1

F_2019_HIS$lx[101:111] <- (F_2019_HIS$lx[100:110]) * (1 - F_2019_HIS$qx[100:110])
for (x in 100:110) {
  F_2019_HIS$lx[101:111] <- (F_2019_HIS$lx[100:110]) * (1 - F_2019_HIS$qx[100:110])
}

F_2019_HIS$dx[101:111] <- F_2019_HIS$lx[101:111] * F_2019_HIS$qx[101:111]

F_2019_HIS$Lx[101:110] <- (F_2019_HIS$lx[101:110] + F_2019_HIS$lx[102:111])/2
F_2019_HIS$Lx[111] <- F_2019_HIS$dx[111] / F_2019_HIS$mx[111]

F_2019_HIS$Tx[111] <- F_2019_HIS$Lx[111]
for (x in 110:101) {
  F_2019_HIS$Tx[110:101] <- F_2019_HIS$Tx[111:102] + F_2019_HIS$Lx[110:101]
}

F_2019_HIS$ex[101:110] <- F_2019_HIS$Tx[101:110] / F_2019_HIS$lx[101:110]
F_2019_HIS$ex[111] <- 1/F_2019_HIS$mx[111]


# The LifeIneq commands require ax values
F_2019_HIS$ax <- NA
F_2019_HIS$ax[F_2019_HIS$x == 0] = 0.14
F_2019_HIS$ax[F_2019_HIS$x >=1 & F_2019_HIS$x <= 109] = 0.5
F_2019_HIS$ax[F_2019_HIS$x == 110] = F_2019_HIS$ex[F_2019_HIS$x == 110]

F_2019_HIS$edag <- ineq(age = F_2019_HIS$x, 
                        dx = F_2019_HIS$dx, 
                        lx = F_2019_HIS$lx, 
                        ex = F_2019_HIS$ex, 
                        ax = F_2019_HIS$ax, 
                        method = 'edag')


# Calculate threshold age

# Hx
F_2019_HIS$Hx[1] <- F_2019_HIS$qx[1]
for (x in 1:110) {
  F_2019_HIS$Hx[2:111] <- F_2019_HIS$qx[2:111] + F_2019_HIS$Hx[1:110]
}

# Threshold age, a-dagger, is the solution to the equation:
  # e-dag(a) = exp(a)(1-H(a))
# where H is the cumulative hazard function.
  # Source Bronnum-Hansen et al. (2021): https://bmjopen.bmj.com/content/11/6/e048192
F_2019_HIS$ex_1_Hx <- F_2019_HIS$ex * (1 - F_2019_HIS$Hx)

plot(F_2019_HIS$x, F_2019_HIS$ex_1_Hx, type = "l", col = "blue")
lines(F_2019_HIS$x, F_2019_HIS$edag, type = "l", col = "red")

# Approximate the point where the two functions intersect
# Source: https://stackoverflow.com/questions/52650467/how-to-estimate-x-value-from-y-value-input-after-approxfun-in-r
## with default value y0 = 0, it finds all roots of the interpolant
RootLinearInterpolant <- function (x, y, y0 = 0) {
  if (is.unsorted(x)) {
    ind <- order(x)
    x <- x[ind]; y <- y[ind]
  }
  z <- y - y0
  ## which piecewise linear segment crosses zero?
  k <- which(z[-1] * z[-length(z)] < 0)
  ## analytically root finding
  xk <- x[k] - z[k] * (x[k + 1] - x[k]) / (z[k + 1] - z[k])
  xk
}

x <- F_2019_HIS$x
y <- F_2019_HIS$edag
y0 <- F_2019_HIS$ex_1_Hx
Thresh_F_2019_HIS <- RootLinearInterpolant(x, y, y0)
Thresh_F_2019_HIS
abline(v = Thresh_F_2019_HIS, lty = 2)



## Life table for non-Hispanic black women, 2019 ----

url <- "https://ftp.cdc.gov/pub/Health_Statistics/NCHS/Publications/NVSR/70-19/Table15.xlsx"
destfile <- "Table15.xlsx"
curl_download(url, destfile)
F_2019_NHB <- read_excel(destfile, 
                         range = "A4:G104",
                         col_names = c("age","qx","lx","dx","Lx","Tx","ex"))

# Add rates
F_2019_NHB$mx <- F_2019_NHB$dx / F_2019_NHB$Lx

# Remove row for age 100
F_2019_NHB <- F_2019_NHB[0:100, ]

# Create 10 blank rows
F_2019_NHB[nrow(F_2019_NHB) + 1:11, ] <- NA

# Age is a character variable with intervals 0-1, 1-2 ,etc.. I just want the
# starting age, beginning with 0.
F_2019_NHB$x <- 0:110

# Create variables for year, sex, and race/ethnicity
F_2019_NHB$year <- 2019
F_2019_NHB$re <- "NHB"
F_2019_NHB$sex <- "F"

# Reorder the columns so x (age) is first and remove the character age variable.
F_2019_NHB <- F_2019_NHB[, c(10:12, 9, 8, 2:7)]

# Check class of all variables - all life table functions are numeric
sapply(F_2019_NHB, class)

# Kannisto coefficients
F_2019_NHB_85_99 <- F_2019_NHB[F_2019_NHB$x >= 85 & F_2019_NHB$x <=99, ]
coef_F_2019_NHB_85_99 <- glm(F_2019_NHB_85_99$mx ~ F_2019_NHB_85_99$x, 
                             family = binomial)[["coefficients"]]
coef_F_2019_NHB_85_99[1]  # Intercept
coef_F_2019_NHB_85_99[2]  # Slope

# Life table functions at ages 100-110
F_2019_NHB$mx[101:111] <- exp(coef_F_2019_NHB_85_99[1]+coef_F_2019_NHB_85_99[2]*F_2019_NHB$x[101:111])/(1+exp(coef_F_2019_NHB_85_99[1]+coef_F_2019_NHB_85_99[2]*F_2019_NHB$x[101:111]))
rm(F_2019_NHB_85_99)

F_2019_NHB$qx[101:110] <- F_2019_NHB$mx[101:110] / (1 + .5*F_2019_NHB$mx[101:110])
F_2019_NHB$qx[111] <- 1

F_2019_NHB$lx[101:111] <- (F_2019_NHB$lx[100:110]) * (1 - F_2019_NHB$qx[100:110])
for (x in 100:110) {
  F_2019_NHB$lx[101:111] <- (F_2019_NHB$lx[100:110]) * (1 - F_2019_NHB$qx[100:110])
}

F_2019_NHB$dx[101:111] <- F_2019_NHB$lx[101:111] * F_2019_NHB$qx[101:111]

F_2019_NHB$Lx[101:110] <- (F_2019_NHB$lx[101:110] + F_2019_NHB$lx[102:111])/2
F_2019_NHB$Lx[111] <- F_2019_NHB$dx[111] / F_2019_NHB$mx[111]

F_2019_NHB$Tx[111] <- F_2019_NHB$Lx[111]
for (x in 110:101) {
  F_2019_NHB$Tx[110:101] <- F_2019_NHB$Tx[111:102] + F_2019_NHB$Lx[110:101]
}

F_2019_NHB$ex[101:110] <- F_2019_NHB$Tx[101:110] / F_2019_NHB$lx[101:110]
F_2019_NHB$ex[111] <- 1/F_2019_NHB$mx[111]

# The LifeIneq commands require ax values
F_2019_NHB$ax <- NA
F_2019_NHB$ax[F_2019_NHB$x == 0] = 0.14
F_2019_NHB$ax[F_2019_NHB$x >=1 & F_2019_NHB$x <= 109] = 0.5
F_2019_NHB$ax[F_2019_NHB$x == 110] = F_2019_NHB$ex[F_2019_NHB$x == 110]

F_2019_NHB$edag <- ineq(age = F_2019_NHB$x, 
                        dx = F_2019_NHB$dx, 
                        lx = F_2019_NHB$lx, 
                        ex = F_2019_NHB$ex, 
                        ax = F_2019_NHB$ax, 
                        method = 'edag')


# Calculate threshold age

# Hx
F_2019_NHB$Hx[1] <- F_2019_NHB$qx[1]
for (x in 1:110) {
  F_2019_NHB$Hx[2:111] <- F_2019_NHB$qx[2:111] + F_2019_NHB$Hx[1:110]
}

# Threshold age, a-dagger, is the solution to the equation:
# e-dag(a) = exp(a)(1-H(a))
# where H is the cumulative hazard function.
# Source Bronnum-Hansen et al. (2021): https://bmjopen.bmj.com/content/11/6/e048192
F_2019_NHB$ex_1_Hx <- F_2019_NHB$ex * (1 - F_2019_NHB$Hx)

plot(F_2019_NHB$x, F_2019_NHB$ex_1_Hx, type = "l", col = "blue")
lines(F_2019_NHB$x, F_2019_NHB$edag, type = "l", col = "red")

# Approximate the point where the two functions intersect
# Source: https://stackoverflow.com/questions/52650467/how-to-estimate-x-value-from-y-value-input-after-approxfun-in-r
## with default value y0 = 0, it finds all roots of the interpolant
RootLinearInterpolant <- function (x, y, y0 = 0) {
  if (is.unsorted(x)) {
    ind <- order(x)
    x <- x[ind]; y <- y[ind]
  }
  z <- y - y0
  ## which piecewise linear segment crosses zero?
  k <- which(z[-1] * z[-length(z)] < 0)
  ## analytically root finding
  xk <- x[k] - z[k] * (x[k + 1] - x[k]) / (z[k + 1] - z[k])
  xk
}

x <- F_2019_NHB$x
y <- F_2019_NHB$edag
y0 <- F_2019_NHB$ex_1_Hx
Thresh_F_2019_NHB <- RootLinearInterpolant(x, y, y0)
Thresh_F_2019_NHB
abline(v = Thresh_F_2019_NHB, lty = 2)


## Life table for American Indian women, 2019 ----
url <- "https://ftp.cdc.gov/pub/Health_Statistics/NCHS/Publications/NVSR/70-19/Table09.xlsx"
destfile <- "Table09.xlsx"
curl_download(url, destfile)
F_2019_IND <- read_excel(destfile, 
                         range = "A4:G104",
                         col_names = c("age","qx","lx","dx","Lx","Tx","ex"))

# Add rates
F_2019_IND$mx <- F_2019_IND$dx / F_2019_IND$Lx

# Remove row for age 100
F_2019_IND <- F_2019_IND[0:100, ]

# Create 10 blank rows
F_2019_IND[nrow(F_2019_IND) + 1:11, ] <- NA

# Age is a character variable with intervals 0-1, 1-2 ,etc.. I just want the
# starting age, beginning with 0.
F_2019_IND$x <- 0:110

# Create variables for year, sex, and race/ethnicity
F_2019_IND$year <- 2019
F_2019_IND$re <- "IND"
F_2019_IND$sex <- "F"

# Reorder the columns so x (age) is first and remove the character age variable.
F_2019_IND <- F_2019_IND[, c(10:12, 9, 8, 2:7)]

# Check class of all variables - all life table functions are numeric
sapply(F_2019_IND, class)

# Kannisto coefficients
F_2019_IND_85_99 <- F_2019_IND[F_2019_IND$x >= 85 & F_2019_IND$x <=99, ]
coef_F_2019_IND_85_99 <- glm(F_2019_IND_85_99$mx ~ F_2019_IND_85_99$x, 
                             family = binomial)[["coefficients"]]
coef_F_2019_IND_85_99[1]  # Intercept
coef_F_2019_IND_85_99[2]  # Slope

# Life table functions at ages 100-110
F_2019_IND$mx[101:111] <- exp(coef_F_2019_IND_85_99[1]+coef_F_2019_IND_85_99[2]*F_2019_IND$x[101:111])/(1+exp(coef_F_2019_IND_85_99[1]+coef_F_2019_IND_85_99[2]*F_2019_IND$x[101:111]))
rm(F_2019_IND_85_99)

F_2019_IND$qx[101:110] <- F_2019_IND$mx[101:110] / (1 + .5*F_2019_IND$mx[101:110])
F_2019_IND$qx[111] <- 1

F_2019_IND$lx[101:111] <- (F_2019_IND$lx[100:110]) * (1 - F_2019_IND$qx[100:110])
for (x in 100:110) {
  F_2019_IND$lx[101:111] <- (F_2019_IND$lx[100:110]) * (1 - F_2019_IND$qx[100:110])
}

F_2019_IND$dx[101:111] <- F_2019_IND$lx[101:111] * F_2019_IND$qx[101:111]

F_2019_IND$Lx[101:110] <- (F_2019_IND$lx[101:110] + F_2019_IND$lx[102:111]) / 2
F_2019_IND$Lx[111] <- F_2019_IND$dx[111] / F_2019_IND$mx[111]

F_2019_IND$Tx[111] <- F_2019_IND$Lx[111]
for (x in 110:101) {
  F_2019_IND$Tx[110:101] <- F_2019_IND$Tx[111:102] + F_2019_IND$Lx[110:101]
}

F_2019_IND$ex[101:110] <- F_2019_IND$Tx[101:110] / F_2019_IND$lx[101:110]
F_2019_IND$ex[111] <- 1/F_2019_IND$mx[111]

# The LifeIneq commands require ax values
F_2019_IND$ax <- NA
F_2019_IND$ax[F_2019_IND$x == 0] = 0.14
F_2019_IND$ax[F_2019_IND$x >=1 & F_2019_IND$x <= 109] = 0.5
F_2019_IND$ax[F_2019_IND$x == 110] = F_2019_IND$ex[F_2019_IND$x == 110]

F_2019_IND$edag <- ineq(age = F_2019_IND$x, 
                        dx = F_2019_IND$dx, 
                        lx = F_2019_IND$lx, 
                        ex = F_2019_IND$ex, 
                        ax = F_2019_IND$ax, 
                        method = 'edag')


# Calculate threshold age

# Hx
F_2019_IND$Hx[1] <- F_2019_IND$qx[1]
for (x in 1:110) {
  F_2019_IND$Hx[2:111] <- F_2019_IND$qx[2:111] + F_2019_IND$Hx[1:110]
}

# Threshold age, a-dagger, is the solution to the equation:
# e-dag(a) = exp(a)(1-H(a))
# where H is the cumulative hazard function.
# Source Bronnum-Hansen et al. (2021): https://bmjopen.bmj.com/content/11/6/e048192
F_2019_IND$ex_1_Hx <- F_2019_IND$ex * (1 - F_2019_IND$Hx)

plot(F_2019_IND$x, F_2019_IND$ex_1_Hx, type = "l", col = "blue")
lines(F_2019_IND$x, F_2019_IND$edag, type = "l", col = "red")

# Approximate the point where the two functions intersect
# Source: https://stackoverflow.com/questions/52650467/how-to-estimate-x-value-from-y-value-input-after-approxfun-in-r
## with default value y0 = 0, it finds all roots of the interpolant
RootLinearInterpolant <- function (x, y, y0 = 0) {
  if (is.unsorted(x)) {
    ind <- order(x)
    x <- x[ind]; y <- y[ind]
  }
  z <- y - y0
  ## which piecewise linear segment crosses zero?
  k <- which(z[-1] * z[-length(z)] < 0)
  ## analytically root finding
  xk <- x[k] - z[k] * (x[k + 1] - x[k]) / (z[k + 1] - z[k])
  xk
}

x <- F_2019_IND$x
y <- F_2019_IND$edag
y0 <- F_2019_IND$ex_1_Hx
Thresh_F_2019_IND <- RootLinearInterpolant(x, y, y0)
Thresh_F_2019_IND
abline(v = Thresh_F_2019_IND, lty = 2)


## Life table for Asian American/Pacific Islander women, 2019 ----
url <- "https://ftp.cdc.gov/pub/Health_Statistics/NCHS/Publications/NVSR/70-19/Table12.xlsx"
destfile <- "Table12.xlsx"
curl_download(url, destfile)
F_2019_API <- read_excel(destfile, 
                         range = "A4:G104",
                         col_names = c("age","qx","lx","dx","Lx","Tx","ex"))

# Add rates
F_2019_API$mx <- F_2019_API$dx / F_2019_API$Lx

# Remove row for age 100
F_2019_API <- F_2019_API[0:100, ]

# Create 10 blank rows
F_2019_API[nrow(F_2019_API) + 1:11, ] <- NA

# Age is a character variable with intervals 0-1, 1-2 ,etc.. I just want the
# starting age, beginning with 0.
F_2019_API$x <- 0:110

# Create variables for year, sex, and race/ethnicity
F_2019_API$year <- 2019
F_2019_API$re <- "API"
F_2019_API$sex <- "F"

# Reorder the columns so x (age) is first and remove the character age variable.
F_2019_API <- F_2019_API[, c(10:12, 9, 8, 2:7)]

# Check class of all variables - all life table functions are numeric
sapply(F_2019_API, class)

# Kannisto coefficients
F_2019_API_85_99 <- F_2019_API[F_2019_API$x >= 85 & F_2019_API$x <=99, ]
coef_F_2019_API_85_99 <- glm(F_2019_API_85_99$mx ~ F_2019_API_85_99$x, 
                             family = binomial)[["coefficients"]]
coef_F_2019_API_85_99[1]  # Intercept
coef_F_2019_API_85_99[2]  # Slope

# Life table functions at ages 100-110
F_2019_API$mx[101:111] <- exp(coef_F_2019_API_85_99[1]+coef_F_2019_API_85_99[2]*F_2019_API$x[101:111])/(1+exp(coef_F_2019_API_85_99[1]+coef_F_2019_API_85_99[2]*F_2019_API$x[101:111]))
rm(F_2019_API_85_99)

F_2019_API$qx[101:110] <- F_2019_API$mx[101:110] / (1 + .5*F_2019_API$mx[101:110])
F_2019_API$qx[111] <- 1

F_2019_API$lx[101:111] <- (F_2019_API$lx[100:110]) * (1 - F_2019_API$qx[100:110])
for (x in 100:110) {
  F_2019_API$lx[101:111] <- (F_2019_API$lx[100:110]) * (1 - F_2019_API$qx[100:110])
}

F_2019_API$dx[101:111] <- F_2019_API$lx[101:111] * F_2019_API$qx[101:111]

F_2019_API$Lx[101:110] <- (F_2019_API$lx[101:110] + F_2019_API$lx[102:111]) / 2
F_2019_API$Lx[111] <- F_2019_API$dx[111] / F_2019_API$mx[111]

F_2019_API$Tx[111] <- F_2019_API$Lx[111]
for (x in 110:101) {
  F_2019_API$Tx[110:101] <- F_2019_API$Tx[111:102] + F_2019_API$Lx[110:101]
}

F_2019_API$ex[101:110] <- F_2019_API$Tx[101:110] / F_2019_API$lx[101:110]
F_2019_API$ex[111] <- 1/F_2019_API$mx[111]

# The LifeIneq commands require ax values
F_2019_API$ax <- NA
F_2019_API$ax[F_2019_API$x == 0] = 0.14
F_2019_API$ax[F_2019_API$x >=1 & F_2019_API$x <= 109] = 0.5
F_2019_API$ax[F_2019_API$x == 110] = F_2019_API$ex[F_2019_API$x == 110]

F_2019_API$edag <- ineq(age = F_2019_API$x, 
                        dx = F_2019_API$dx, 
                        lx = F_2019_API$lx, 
                        ex = F_2019_API$ex, 
                        ax = F_2019_API$ax, 
                        method = 'edag')


# Calculate threshold age

# Hx
F_2019_API$Hx[1] <- F_2019_API$qx[1]
for (x in 1:110) {
  F_2019_API$Hx[2:111] <- F_2019_API$qx[2:111] + F_2019_API$Hx[1:110]
}

# Threshold age, a-dagger, is the solution to the equation:
# e-dag(a) = exp(a)(1-H(a))
# where H is the cumulative hazard function.
# Source Bronnum-Hansen et al. (2021): https://bmjopen.bmj.com/content/11/6/e048192
F_2019_API$ex_1_Hx <- F_2019_API$ex * (1 - F_2019_API$Hx)

plot(F_2019_API$x, F_2019_API$ex_1_Hx, type = "l", col = "blue")
lines(F_2019_API$x, F_2019_API$edag, type = "l", col = "red")

# Approximate the point where the two functions intersect
# Source: https://stackoverflow.com/questions/52650467/how-to-estimate-x-value-from-y-value-input-after-approxfun-in-r
## with default value y0 = 0, it finds all roots of the interpolant
RootLinearInterpolant <- function (x, y, y0 = 0) {
  if (is.unsorted(x)) {
    ind <- order(x)
    x <- x[ind]; y <- y[ind]
  }
  z <- y - y0
  ## which piecewise linear segment crosses zero?
  k <- which(z[-1] * z[-length(z)] < 0)
  ## analytically root finding
  xk <- x[k] - z[k] * (x[k + 1] - x[k]) / (z[k + 1] - z[k])
  xk
}

x <- F_2019_API$x
y <- F_2019_API$edag
y0 <- F_2019_API$ex_1_Hx
Thresh_F_2019_API <- RootLinearInterpolant(x, y, y0)
Thresh_F_2019_API
abline(v = Thresh_F_2019_API, lty = 2)



## Life table for Non-Hispanic white women, 2019 ----
url <- "https://ftp.cdc.gov/pub/Health_Statistics/NCHS/Publications/NVSR/70-19/Table18.xlsx"
destfile <- "Table18.xlsx"
curl_download(url, destfile)
F_2019_NHW <- read_excel(destfile, 
                         range = "A4:G104",
                         col_names = c("age","qx","lx","dx","Lx","Tx","ex"))

# Add rates
F_2019_NHW$mx <- F_2019_NHW$dx/F_2019_NHW$Lx

# Remove row for age 100
F_2019_NHW <- F_2019_NHW[0:100, ]

# Create 10 blank rows
F_2019_NHW[nrow(F_2019_NHW) + 1:11, ] <- NA

# Age is a character variable with intervals 0-1, 1-2 ,etc.. I just want the
# starting age, beginning with 0.
F_2019_NHW$x <- 0:110

# Create variables for year, sex, and race/ethnicity
F_2019_NHW$year <- 2019
F_2019_NHW$re <- "NHW"
F_2019_NHW$sex <- "F"

# Reorder the columns so x (age) is first and remove the character age variable.
F_2019_NHW <- F_2019_NHW[, c(10:12, 9, 8, 2:7)]

# Check class of all variables - all life table functions are numeric
sapply(F_2019_NHW, class)

# Kannisto coefficients
F_2019_NHW_85_99 <- F_2019_NHW[F_2019_NHW$x >= 85 & F_2019_NHW$x <=99, ]
coef_F_2019_NHW_85_99 <- glm(F_2019_NHW_85_99$mx ~ F_2019_NHW_85_99$x, 
                             family = binomial)[["coefficients"]]
coef_F_2019_NHW_85_99[1]  # Intercept
coef_F_2019_NHW_85_99[2]  # Slope

# Life table functions at ages 100-110
F_2019_NHW$mx[101:111] <- exp(coef_F_2019_NHW_85_99[1]+coef_F_2019_NHW_85_99[2]*F_2019_NHW$x[101:111])/(1+exp(coef_F_2019_NHW_85_99[1]+coef_F_2019_NHW_85_99[2]*F_2019_NHW$x[101:111]))
rm(F_2019_NHW_85_99)

F_2019_NHW$qx[101:110] <- F_2019_NHW$mx[101:110]/(1 + .5*F_2019_NHW$mx[101:110])
F_2019_NHW$qx[111] <- 1

F_2019_NHW$lx[101:111] <- (F_2019_NHW$lx[100:110]) * (1 - F_2019_NHW$qx[100:110])
for (x in 100:110) {
  F_2019_NHW$lx[101:111] <- (F_2019_NHW$lx[100:110]) * (1 - F_2019_NHW$qx[100:110])
}

F_2019_NHW$dx[101:111] <- F_2019_NHW$lx[101:111] * F_2019_NHW$qx[101:111]

F_2019_NHW$Lx[101:110] <- (F_2019_NHW$lx[101:110] + F_2019_NHW$lx[102:111])/2
F_2019_NHW$Lx[111] <- F_2019_NHW$dx[111]/F_2019_NHW$mx[111]

F_2019_NHW$Tx[111] <- F_2019_NHW$Lx[111]
for (x in 110:101) {
  F_2019_NHW$Tx[110:101] <- F_2019_NHW$Tx[111:102] + F_2019_NHW$Lx[110:101]
}

F_2019_NHW$ex[101:110] <- F_2019_NHW$Tx[101:110] / F_2019_NHW$lx[101:110]
F_2019_NHW$ex[111] <- 1/F_2019_NHW$mx[111]

# The LifeIneq commands require ax values
F_2019_NHW$ax <- NA
F_2019_NHW$ax[F_2019_NHW$x == 0] = 0.14
F_2019_NHW$ax[F_2019_NHW$x >=1 & F_2019_NHW$x <= 109] = 0.5
F_2019_NHW$ax[F_2019_NHW$x == 110] = F_2019_NHW$ex[F_2019_NHW$x == 110]

F_2019_NHW$edag <- ineq(age = F_2019_NHW$x, 
                        dx = F_2019_NHW$dx, 
                        lx = F_2019_NHW$lx, 
                        ex = F_2019_NHW$ex, 
                        ax = F_2019_NHW$ax, 
                        method = 'edag')


# Calculate threshold age

# Hx
F_2019_NHW$Hx[1] <- F_2019_NHW$qx[1]
for (x in 1:110) {
  F_2019_NHW$Hx[2:111] <- F_2019_NHW$qx[2:111] + F_2019_NHW$Hx[1:110]
}

# Threshold age, a-dagger, is the solution to the equation:
# e-dag(a) = exp(a)(1-H(a))
# where H is the cumulative hazard function.
# Source Bronnum-Hansen et al. (2021): https://bmjopen.bmj.com/content/11/6/e048192
F_2019_NHW$ex_1_Hx <- F_2019_NHW$ex * (1 - F_2019_NHW$Hx)

plot(F_2019_NHW$x, F_2019_NHW$ex_1_Hx, type = "l", col = "blue")
lines(F_2019_NHW$x, F_2019_NHW$edag, type = "l", col = "red")

# Approximate the point where the two functions intersect
# Source: https://stackoverflow.com/questions/52650467/how-to-estimate-x-value-from-y-value-input-after-approxfun-in-r
## with default value y0 = 0, it finds all roots of the interpolant
RootLinearInterpolant <- function (x, y, y0 = 0) {
  if (is.unsorted(x)) {
    NHW <- order(x)
    x <- x[NHW]; y <- y[NHW]
  }
  z <- y - y0
  ## which piecewise linear segment crosses zero?
  k <- which(z[-1] * z[-length(z)] < 0)
  ## analytically root finding
  xk <- x[k] - z[k] * (x[k + 1] - x[k]) / (z[k + 1] - z[k])
  xk
}

x <- F_2019_NHW$x
y <- F_2019_NHW$edag
y0 <- F_2019_NHW$ex_1_Hx
Thresh_F_2019_NHW <- RootLinearInterpolant(x, y, y0)
Thresh_F_2019_NHW
abline(v = Thresh_F_2019_NHW, lty = 2)



# Men, 2019 ----

## Life table for Hispanic men, 2019 ----

url <- "https://ftp.cdc.gov/pub/Health_Statistics/NCHS/Publications/NVSR/70-19/Table05.xlsx"
destfile <- "Table05.xlsx"
curl_download(url, destfile)
M_2019_HIS <- read_excel(destfile, 
                         range = "A4:G104",
                         col_names = c("age","qx","lx","dx","Lx","Tx","ex"))

# Add rates
M_2019_HIS$mx <- M_2019_HIS$dx / M_2019_HIS$Lx

# Remove row for age 100
M_2019_HIS <- M_2019_HIS[0:100, ]

# Create 10 blank rows
M_2019_HIS[nrow(M_2019_HIS) + 1:11, ] <- NA

# Age is a character variable with intervals 0-1, 1-2 ,etc.. I just want the
# starting age, beginning with 0.
M_2019_HIS$x <- 0:110

# Create variables for year, sex, and race/ethnicity
M_2019_HIS$year <- 2019
M_2019_HIS$re <- "HIS"
M_2019_HIS$sex <- "M"

# Reorder the columns so x (age) is first and remove the character age variable.
M_2019_HIS <- M_2019_HIS[, c(10:12, 9, 8, 2:7)]

# Check class of all variables - all life table functions are numeric
sapply(M_2019_HIS, class)

# Kannisto coefficients
M_2019_HIS_85_99 <- M_2019_HIS[M_2019_HIS$x >= 85 & M_2019_HIS$x <=99, ]
coef_M_2019_HIS_85_99 <- glm(M_2019_HIS_85_99$mx ~ M_2019_HIS_85_99$x, 
                             family = binomial)[["coefficients"]]
coef_M_2019_HIS_85_99[1]  # Intercept
coef_M_2019_HIS_85_99[2]  # Slope

# Life table functions at ages 100-110
M_2019_HIS$mx[101:111] <- exp(coef_M_2019_HIS_85_99[1]+coef_M_2019_HIS_85_99[2]*M_2019_HIS$x[101:111])/(1+exp(coef_M_2019_HIS_85_99[1]+coef_M_2019_HIS_85_99[2]*M_2019_HIS$x[101:111]))
rm(M_2019_HIS_85_99)

M_2019_HIS$qx[101:110] <- M_2019_HIS$mx[101:110] / (1 + .5*M_2019_HIS$mx[101:110])
M_2019_HIS$qx[111] <- 1

M_2019_HIS$lx[101:111] <- (M_2019_HIS$lx[100:110]) * (1 - M_2019_HIS$qx[100:110])
for (x in 100:110) {
  M_2019_HIS$lx[101:111] <- (M_2019_HIS$lx[100:110]) * (1 - M_2019_HIS$qx[100:110])
}

M_2019_HIS$dx[101:111] <- M_2019_HIS$lx[101:111] * M_2019_HIS$qx[101:111]

M_2019_HIS$Lx[101:110] <- (M_2019_HIS$lx[101:110] + M_2019_HIS$lx[102:111]) / 2
M_2019_HIS$Lx[111] <- M_2019_HIS$dx[111] / M_2019_HIS$mx[111]

M_2019_HIS$Tx[111] <- M_2019_HIS$Lx[111]
for (x in 110:101) {
  M_2019_HIS$Tx[110:101] <- M_2019_HIS$Tx[111:102] + M_2019_HIS$Lx[110:101]
}

M_2019_HIS$ex[101:110] <- M_2019_HIS$Tx[101:110] / M_2019_HIS$lx[101:110]
M_2019_HIS$ex[111] <- 1/M_2019_HIS$mx[111]


# The LifeIneq commands require ax values
M_2019_HIS$ax <- NA
M_2019_HIS$ax[M_2019_HIS$x == 0] = 0.14
M_2019_HIS$ax[M_2019_HIS$x >=1 & M_2019_HIS$x <= 109] = 0.5
M_2019_HIS$ax[M_2019_HIS$x == 110] = M_2019_HIS$ex[M_2019_HIS$x == 110]

M_2019_HIS$edag <- ineq(age = M_2019_HIS$x, 
                        dx = M_2019_HIS$dx, 
                        lx = M_2019_HIS$lx, 
                        ex = M_2019_HIS$ex, 
                        ax = M_2019_HIS$ax, 
                        method = 'edag')


# Calculate threshold age

# Hx
M_2019_HIS$Hx[1] <- M_2019_HIS$qx[1]
for (x in 1:110) {
  M_2019_HIS$Hx[2:111] <- M_2019_HIS$qx[2:111] + M_2019_HIS$Hx[1:110]
}

# Threshold age, a-dagger, is the solution to the equation:
# e-dag(a) = exp(a)(1-H(a))
# where H is the cumulative hazard function.
# Source Bronnum-Hansen et al. (2021): https://bmjopen.bmj.com/content/11/6/e048192
M_2019_HIS$ex_1_Hx <- M_2019_HIS$ex * (1 - M_2019_HIS$Hx)

plot(M_2019_HIS$x, M_2019_HIS$ex_1_Hx, type = "l", col = "blue")
lines(M_2019_HIS$x, M_2019_HIS$edag, type = "l", col = "red")

# Approximate the point where the two functions intersect
# Source: https://stackoverflow.com/questions/52650467/how-to-estimate-x-value-from-y-value-input-after-approxfun-in-r
## with default value y0 = 0, it finds all roots of the interpolant
RootLinearInterpolant <- function (x, y, y0 = 0) {
  if (is.unsorted(x)) {
    ind <- order(x)
    x <- x[ind]; y <- y[ind]
  }
  z <- y - y0
  ## which piecewise linear segment crosses zero?
  k <- which(z[-1] * z[-length(z)] < 0)
  ## analytically root finding
  xk <- x[k] - z[k] * (x[k + 1] - x[k]) / (z[k + 1] - z[k])
  xk
}

x <- M_2019_HIS$x
y <- M_2019_HIS$edag
y0 <- M_2019_HIS$ex_1_Hx
Thresh_M_2019_HIS <- RootLinearInterpolant(x, y, y0)
Thresh_M_2019_HIS
abline(v = Thresh_M_2019_HIS, lty = 2)


## Life table for non-Hispanic black men, 2019 ----

url <- "https://ftp.cdc.gov/pub/Health_Statistics/NCHS/Publications/NVSR/70-19/Table14.xlsx"
destfile <- "Table14.xlsx"
curl_download(url, destfile)
M_2019_NHB <- read_excel(destfile, 
                         range = "A4:G104",
                         col_names = c("age","qx","lx","dx","Lx","Tx","ex"))

# Add rates
M_2019_NHB$mx <- M_2019_NHB$dx / M_2019_NHB$Lx

# Remove row for age 100
M_2019_NHB <- M_2019_NHB[0:100, ]

# Create 10 blank rows
M_2019_NHB[nrow(M_2019_NHB) + 1:11, ] <- NA

# Age is a character variable with intervals 0-1, 1-2 ,etc.. I just want the
# starting age, beginning with 0.
M_2019_NHB$x <- 0:110

# Create variables for year, sex, and race/ethnicity
M_2019_NHB$year <- 2019
M_2019_NHB$re <- "NHB"
M_2019_NHB$sex <- "M"

# Reorder the columns so x (age) is first and remove the character age variable.
M_2019_NHB <- M_2019_NHB[, c(10:12, 9, 8, 2:7)]

# Check class of all variables - all life table functions are numeric
sapply(M_2019_NHB, class)

# Kannisto coefficients
M_2019_NHB_85_99 <- M_2019_NHB[M_2019_NHB$x >= 85 & M_2019_NHB$x <=99, ]
coef_M_2019_NHB_85_99 <- glm(M_2019_NHB_85_99$mx ~ M_2019_NHB_85_99$x, 
                             family = binomial)[["coefficients"]]
coef_M_2019_NHB_85_99[1]  # Intercept
coef_M_2019_NHB_85_99[2]  # Slope

# Life table functions at ages 100-110
M_2019_NHB$mx[101:111] <- exp(coef_M_2019_NHB_85_99[1]+coef_M_2019_NHB_85_99[2]*M_2019_NHB$x[101:111])/(1+exp(coef_M_2019_NHB_85_99[1]+coef_M_2019_NHB_85_99[2]*M_2019_NHB$x[101:111]))
rm(M_2019_NHB_85_99)

M_2019_NHB$qx[101:110] <- M_2019_NHB$mx[101:110] / (1 + .5*M_2019_NHB$mx[101:110])
M_2019_NHB$qx[111] <- 1

M_2019_NHB$lx[101:111] <- (M_2019_NHB$lx[100:110]) * (1 - M_2019_NHB$qx[100:110])
for (x in 100:110) {
  M_2019_NHB$lx[101:111] <- (M_2019_NHB$lx[100:110]) * (1 - M_2019_NHB$qx[100:110])
}

M_2019_NHB$dx[101:111] <- M_2019_NHB$lx[101:111] * M_2019_NHB$qx[101:111]

M_2019_NHB$Lx[101:110] <- (M_2019_NHB$lx[101:110] + M_2019_NHB$lx[102:111]) / 2
M_2019_NHB$Lx[111] <- M_2019_NHB$dx[111] / M_2019_NHB$mx[111]

M_2019_NHB$Tx[111] <- M_2019_NHB$Lx[111]
for (x in 110:101) {
  M_2019_NHB$Tx[110:101] <- M_2019_NHB$Tx[111:102] + M_2019_NHB$Lx[110:101]
}

M_2019_NHB$ex[101:110] <- M_2019_NHB$Tx[101:110] / M_2019_NHB$lx[101:110]
M_2019_NHB$ex[111] <- 1/M_2019_NHB$mx[111]


# The LifeIneq commands require ax values
M_2019_NHB$ax <- NA
M_2019_NHB$ax[M_2019_NHB$x == 0] = 0.14
M_2019_NHB$ax[M_2019_NHB$x >=1 & M_2019_NHB$x <= 109] = 0.5
M_2019_NHB$ax[M_2019_NHB$x == 110] = M_2019_NHB$ex[M_2019_NHB$x == 110]

M_2019_NHB$edag <- ineq(age = M_2019_NHB$x, 
                        dx = M_2019_NHB$dx, 
                        lx = M_2019_NHB$lx, 
                        ex = M_2019_NHB$ex, 
                        ax = M_2019_NHB$ax, 
                        method = 'edag')


# Calculate threshold age

# Hx
M_2019_NHB$Hx[1] <- M_2019_NHB$qx[1]
for (x in 1:110) {
  M_2019_NHB$Hx[2:111] <- M_2019_NHB$qx[2:111] + M_2019_NHB$Hx[1:110]
}

# Threshold age, a-dagger, is the solution to the equation:
# e-dag(a) = exp(a)(1-H(a))
# where H is the cumulative hazard function.
# Source Bronnum-Hansen et al. (2021): https://bmjopen.bmj.com/content/11/6/e048192
M_2019_NHB$ex_1_Hx <- M_2019_NHB$ex * (1 - M_2019_NHB$Hx)

plot(M_2019_NHB$x, M_2019_NHB$ex_1_Hx, type = "l", col = "blue")
lines(M_2019_NHB$x, M_2019_NHB$edag, type = "l", col = "red")

# Approximate the point where the two functions intersect
# Source: https://stackoverflow.com/questions/52650467/how-to-estimate-x-value-from-y-value-input-after-approxfun-in-r
## with default value y0 = 0, it finds all roots of the interpolant
RootLinearInterpolant <- function (x, y, y0 = 0) {
  if (is.unsorted(x)) {
    ind <- order(x)
    x <- x[ind]; y <- y[ind]
  }
  z <- y - y0
  ## which piecewise linear segment crosses zero?
  k <- which(z[-1] * z[-length(z)] < 0)
  ## analytically root finding
  xk <- x[k] - z[k] * (x[k + 1] - x[k]) / (z[k + 1] - z[k])
  xk
}

x <- M_2019_NHB$x
y <- M_2019_NHB$edag
y0 <- M_2019_NHB$ex_1_Hx
Thresh_M_2019_NHB <- RootLinearInterpolant(x, y, y0)
Thresh_M_2019_NHB
abline(v = Thresh_M_2019_NHB, lty = 2)



## Life table for American Indian men, 2019 ----

url <- "https://ftp.cdc.gov/pub/Health_Statistics/NCHS/Publications/NVSR/70-19/Table08.xlsx"
destfile <- "Table08.xlsx"
curl_download(url, destfile)
M_2019_IND <- read_excel(destfile, 
                         range = "A4:G104",
                         col_names = c("age","qx","lx","dx","Lx","Tx","ex"))

# Add rates
M_2019_IND$mx <- M_2019_IND$dx / M_2019_IND$Lx

# Remove row for age 100
M_2019_IND <- M_2019_IND[0:100, ]

# Create 10 blank rows
M_2019_IND[nrow(M_2019_IND) + 1:11, ] <- NA

# Age is a character variable with intervals 0-1, 1-2 ,etc.. I just want the
# starting age, beginning with 0.
M_2019_IND$x <- 0:110

# Create variables for year, sex, and race/ethnicity
M_2019_IND$year <- 2019
M_2019_IND$re <- "IND"
M_2019_IND$sex <- "M"

# Reorder the columns so x (age) is first and remove the character age variable.
M_2019_IND <- M_2019_IND[, c(10:12, 9, 8, 2:7)]

# Check class of all variables - all life table functions are numeric
sapply(M_2019_IND, class)

# Kannisto coefficients
M_2019_IND_85_99 <- M_2019_IND[M_2019_IND$x >= 85 & M_2019_IND$x <=99, ]
coef_M_2019_IND_85_99 <- glm(M_2019_IND_85_99$mx ~ M_2019_IND_85_99$x, 
                             family = binomial)[["coefficients"]]
coef_M_2019_IND_85_99[1]  # Intercept
coef_M_2019_IND_85_99[2]  # Slope

# Life table functions at ages 100-110
M_2019_IND$mx[101:111] <- exp(coef_M_2019_IND_85_99[1]+coef_M_2019_IND_85_99[2]*M_2019_IND$x[101:111])/(1+exp(coef_M_2019_IND_85_99[1]+coef_M_2019_IND_85_99[2]*M_2019_IND$x[101:111]))
rm(M_2019_IND_85_99)

M_2019_IND$qx[101:110] <- M_2019_IND$mx[101:110] / (1 + .5*M_2019_IND$mx[101:110])
M_2019_IND$qx[111] <- 1

M_2019_IND$lx[101:111] <- (M_2019_IND$lx[100:110]) * (1 - M_2019_IND$qx[100:110])
for (x in 100:110) {
  M_2019_IND$lx[101:111] <- (M_2019_IND$lx[100:110]) * (1 - M_2019_IND$qx[100:110])
}

M_2019_IND$dx[101:111] <- M_2019_IND$lx[101:111] * M_2019_IND$qx[101:111]

M_2019_IND$Lx[101:110] <- (M_2019_IND$lx[101:110] + M_2019_IND$lx[102:111]) / 2
M_2019_IND$Lx[111] <- M_2019_IND$dx[111] / M_2019_IND$mx[111]

M_2019_IND$Tx[111] <- M_2019_IND$Lx[111]
for (x in 110:101) {
  M_2019_IND$Tx[110:101] <- M_2019_IND$Tx[111:102] + M_2019_IND$Lx[110:101]
}

M_2019_IND$ex[101:110] <- M_2019_IND$Tx[101:110] / M_2019_IND$lx[101:110]
M_2019_IND$ex[111] <- 1/M_2019_IND$mx[111]


# The LifeIneq commands require ax values
M_2019_IND$ax <- NA
M_2019_IND$ax[M_2019_IND$x == 0] = 0.14
M_2019_IND$ax[M_2019_IND$x >=1 & M_2019_IND$x <= 109] = 0.5
M_2019_IND$ax[M_2019_IND$x == 110] = M_2019_IND$ex[M_2019_IND$x == 110]

M_2019_IND$edag <- ineq(age = M_2019_IND$x, 
                        dx = M_2019_IND$dx, 
                        lx = M_2019_IND$lx, 
                        ex = M_2019_IND$ex, 
                        ax = M_2019_IND$ax, 
                        method = 'edag')


# Calculate threshold age

# Hx
M_2019_IND$Hx[1] <- M_2019_IND$qx[1]
for (x in 1:110) {
  M_2019_IND$Hx[2:111] <- M_2019_IND$qx[2:111] + M_2019_IND$Hx[1:110]
}

# Threshold age, a-dagger, is the solution to the equation:
# e-dag(a) = exp(a)(1-H(a))
# where H is the cumulative hazard function.
# Source Bronnum-Hansen et al. (2021): https://bmjopen.bmj.com/content/11/6/e048192
M_2019_IND$ex_1_Hx <- M_2019_IND$ex * (1 - M_2019_IND$Hx)

plot(M_2019_IND$x, M_2019_IND$ex_1_Hx, type = "l", col = "blue")
lines(M_2019_IND$x, M_2019_IND$edag, type = "l", col = "red")

# Approximate the point where the two functions intersect
# Source: https://stackoverflow.com/questions/52650467/how-to-estimate-x-value-from-y-value-input-after-approxfun-in-r
## with default value y0 = 0, it finds all roots of the interpolant
RootLinearInterpolant <- function (x, y, y0 = 0) {
  if (is.unsorted(x)) {
    ind <- order(x)
    x <- x[ind]; y <- y[ind]
  }
  z <- y - y0
  ## which piecewise linear segment crosses zero?
  k <- which(z[-1] * z[-length(z)] < 0)
  ## analytically root finding
  xk <- x[k] - z[k] * (x[k + 1] - x[k]) / (z[k + 1] - z[k])
  xk
}

x <- M_2019_IND$x
y <- M_2019_IND$edag
y0 <- M_2019_IND$ex_1_Hx
Thresh_M_2019_IND <- RootLinearInterpolant(x, y, y0)
Thresh_M_2019_IND
abline(v = Thresh_M_2019_IND, lty = 2)



## Life table for Asian/Pacific Islander men, 2019 ----

url <- "https://ftp.cdc.gov/pub/Health_Statistics/NCHS/Publications/NVSR/70-19/Table11.xlsx"
destfile <- "Table11.xlsx"
curl_download(url, destfile)
M_2019_API <- read_excel(destfile, 
                         range = "A4:G104",
                         col_names = c("age","qx","lx","dx","Lx","Tx","ex"))

# Add rates
M_2019_API$mx <- M_2019_API$dx / M_2019_API$Lx

# Remove row for age 100
M_2019_API <- M_2019_API[0:100, ]

# Create 10 blank rows
M_2019_API[nrow(M_2019_API) + 1:11, ] <- NA

# Age is a character variable with intervals 0-1, 1-2 ,etc.. I just want the
# starting age, beginning with 0.
M_2019_API$x <- 0:110

# Create variables for year, sex, and race/ethnicity
M_2019_API$year <- 2019
M_2019_API$re <- "API"
M_2019_API$sex <- "M"

# Reorder the columns so x (age) is first and remove the character age variable.
M_2019_API <- M_2019_API[, c(10:12, 9, 8, 2:7)]

# Check class of all variables - all life table functions are numeric
sapply(M_2019_API, class)

# Kannisto coefficients
M_2019_API_85_99 <- M_2019_API[M_2019_API$x >= 85 & M_2019_API$x <=99, ]
coef_M_2019_API_85_99 <- glm(M_2019_API_85_99$mx ~ M_2019_API_85_99$x, 
                             family = binomial)[["coefficients"]]
coef_M_2019_API_85_99[1]  # Intercept
coef_M_2019_API_85_99[2]  # Slope

# Life table functions at ages 100-110
M_2019_API$mx[101:111] <- exp(coef_M_2019_API_85_99[1]+coef_M_2019_API_85_99[2]*M_2019_API$x[101:111])/(1+exp(coef_M_2019_API_85_99[1]+coef_M_2019_API_85_99[2]*M_2019_API$x[101:111]))
rm(M_2019_API_85_99)

M_2019_API$qx[101:110] <- M_2019_API$mx[101:110] / (1 + .5*M_2019_API$mx[101:110])
M_2019_API$qx[111] <- 1

M_2019_API$lx[101:111] <- (M_2019_API$lx[100:110]) * (1 - M_2019_API$qx[100:110])
for (x in 100:110) {
  M_2019_API$lx[101:111] <- (M_2019_API$lx[100:110]) * (1 - M_2019_API$qx[100:110])
}

M_2019_API$dx[101:111] <- M_2019_API$lx[101:111] * M_2019_API$qx[101:111]

M_2019_API$Lx[101:110] <- (M_2019_API$lx[101:110] + M_2019_API$lx[102:111]) / 2
M_2019_API$Lx[111] <- M_2019_API$dx[111] / M_2019_API$mx[111]

M_2019_API$Tx[111] <- M_2019_API$Lx[111]
for (x in 110:101) {
  M_2019_API$Tx[110:101] <- M_2019_API$Tx[111:102] + M_2019_API$Lx[110:101]
}

M_2019_API$ex[101:110] <- M_2019_API$Tx[101:110] / M_2019_API$lx[101:110]
M_2019_API$ex[111] <- 1/M_2019_API$mx[111]


# The LifeIneq commands require ax values
M_2019_API$ax <- NA
M_2019_API$ax[M_2019_API$x == 0] = 0.14
M_2019_API$ax[M_2019_API$x >=1 & M_2019_API$x <= 109] = 0.5
M_2019_API$ax[M_2019_API$x == 110] = M_2019_API$ex[M_2019_API$x == 110]

M_2019_API$edag <- ineq(age = M_2019_API$x, 
                        dx = M_2019_API$dx, 
                        lx = M_2019_API$lx, 
                        ex = M_2019_API$ex, 
                        ax = M_2019_API$ax, 
                        method = 'edag')


# Calculate threshold age

# Hx
M_2019_API$Hx[1] <- M_2019_API$qx[1]
for (x in 1:110) {
  M_2019_API$Hx[2:111] <- M_2019_API$qx[2:111] + M_2019_API$Hx[1:110]
}

# Threshold age, a-dagger, is the solution to the equation:
# e-dag(a) = exp(a)(1-H(a))
# where H is the cumulative hazard function.
# Source Bronnum-Hansen et al. (2021): https://bmjopen.bmj.com/content/11/6/e048192
M_2019_API$ex_1_Hx <- M_2019_API$ex * (1 - M_2019_API$Hx)

plot(M_2019_API$x, M_2019_API$ex_1_Hx, type = "l", col = "blue")
lines(M_2019_API$x, M_2019_API$edag, type = "l", col = "red")

# Approximate the point where the two functions intersect
# Source: https://stackoverflow.com/questions/52650467/how-to-estimate-x-value-from-y-value-input-after-approxfun-in-r
## with default value y0 = 0, it finds all roots of the interpolant
RootLinearInterpolant <- function (x, y, y0 = 0) {
  if (is.unsorted(x)) {
    ind <- order(x)
    x <- x[ind]; y <- y[ind]
  }
  z <- y - y0
  ## which piecewise linear segment crosses zero?
  k <- which(z[-1] * z[-length(z)] < 0)
  ## analytically root finding
  xk <- x[k] - z[k] * (x[k + 1] - x[k]) / (z[k + 1] - z[k])
  xk
}

x <- M_2019_API$x
y <- M_2019_API$edag
y0 <- M_2019_API$ex_1_Hx
Thresh_M_2019_API <- RootLinearInterpolant(x, y, y0)
Thresh_M_2019_API
abline(v = Thresh_M_2019_API, lty = 2)



## Life table for Non-Hispanic white men, 2019 ----

url <- "https://ftp.cdc.gov/pub/Health_Statistics/NCHS/Publications/NVSR/70-19/Table17.xlsx"
destfile <- "Table17.xlsx"
curl_download(url, destfile)
M_2019_NHW <- read_excel(destfile, 
                         range = "A4:G104",
                         col_names = c("age","qx","lx","dx","Lx","Tx","ex"))

# Add rates
M_2019_NHW$mx <- M_2019_NHW$dx / M_2019_NHW$Lx

# Remove row for age 100
M_2019_NHW <- M_2019_NHW[0:100, ]

# Create 10 blank rows
M_2019_NHW[nrow(M_2019_NHW) + 1:11, ] <- NA

# Age is a character variable with intervals 0-1, 1-2 ,etc.. I just want the
# starting age, beginning with 0.
M_2019_NHW$x <- 0:110

# Create variables for year, sex, and race/ethnicity
M_2019_NHW$year <- 2019
M_2019_NHW$re <- "NHW"
M_2019_NHW$sex <- "M"

# Reorder the columns so x (age) is first and remove the character age variable.
M_2019_NHW <- M_2019_NHW[, c(10:12, 9, 8, 2:7)]

# Check class of all variables - all life table functions are numeric
sapply(M_2019_NHW, class)

# Kannisto coefficients
M_2019_NHW_85_99 <- M_2019_NHW[M_2019_NHW$x >= 85 & M_2019_NHW$x <=99, ]
coef_M_2019_NHW_85_99 <- glm(M_2019_NHW_85_99$mx ~ M_2019_NHW_85_99$x, 
                             family = binomial)[["coefficients"]]
coef_M_2019_NHW_85_99[1]  # Intercept
coef_M_2019_NHW_85_99[2]  # Slope

# Life table functions at ages 100-110
M_2019_NHW$mx[101:111] <- exp(coef_M_2019_NHW_85_99[1]+coef_M_2019_NHW_85_99[2]*M_2019_NHW$x[101:111])/(1+exp(coef_M_2019_NHW_85_99[1]+coef_M_2019_NHW_85_99[2]*M_2019_NHW$x[101:111]))
rm(M_2019_NHW_85_99)

M_2019_NHW$qx[101:110] <- M_2019_NHW$mx[101:110] / (1 + .5*M_2019_NHW$mx[101:110])
M_2019_NHW$qx[111] <- 1

M_2019_NHW$lx[101:111] <- (M_2019_NHW$lx[100:110]) * (1 - M_2019_NHW$qx[100:110])
for (x in 100:110) {
  M_2019_NHW$lx[101:111] <- (M_2019_NHW$lx[100:110]) * (1 - M_2019_NHW$qx[100:110])
}

M_2019_NHW$dx[101:111] <- M_2019_NHW$lx[101:111] * M_2019_NHW$qx[101:111]

M_2019_NHW$Lx[101:110] <- (M_2019_NHW$lx[101:110] + M_2019_NHW$lx[102:111]) / 2
M_2019_NHW$Lx[111] <- M_2019_NHW$dx[111] / M_2019_NHW$mx[111]

M_2019_NHW$Tx[111] <- M_2019_NHW$Lx[111]
for (x in 110:101) {
  M_2019_NHW$Tx[110:101] <- M_2019_NHW$Tx[111:102] + M_2019_NHW$Lx[110:101]
}

M_2019_NHW$ex[101:110] <- M_2019_NHW$Tx[101:110] / M_2019_NHW$lx[101:110]
M_2019_NHW$ex[111] <- 1/M_2019_NHW$mx[111]


# The LifeIneq commands require ax values
M_2019_NHW$ax <- NA
M_2019_NHW$ax[M_2019_NHW$x == 0] = 0.14
M_2019_NHW$ax[M_2019_NHW$x >=1 & M_2019_NHW$x <= 109] = 0.5
M_2019_NHW$ax[M_2019_NHW$x == 110] = M_2019_NHW$ex[M_2019_NHW$x == 110]

M_2019_NHW$edag <- ineq(age = M_2019_NHW$x, 
                        dx = M_2019_NHW$dx, 
                        lx = M_2019_NHW$lx, 
                        ex = M_2019_NHW$ex, 
                        ax = M_2019_NHW$ax, 
                        method = 'edag')


# Calculate threshold age

# Hx
M_2019_NHW$Hx[1] <- M_2019_NHW$qx[1]
for (x in 1:110) {
  M_2019_NHW$Hx[2:111] <- M_2019_NHW$qx[2:111] + M_2019_NHW$Hx[1:110]
}

# Threshold age, a-dagger, is the solution to the equation:
# e-dag(a) = exp(a)(1-H(a))
# where H is the cumulative hazard function.
# Source Bronnum-Hansen et al. (2021): https://bmjopen.bmj.com/content/11/6/e048192
M_2019_NHW$ex_1_Hx <- M_2019_NHW$ex * (1 - M_2019_NHW$Hx)

plot(M_2019_NHW$x, M_2019_NHW$ex_1_Hx, type = "l", col = "blue")
lines(M_2019_NHW$x, M_2019_NHW$edag, type = "l", col = "red")

# Approximate the point where the two functions intersect
# Source: https://stackoverflow.com/questions/52650467/how-to-estimate-x-value-from-y-value-input-after-approxfun-in-r
## with default value y0 = 0, it finds all roots of the interpolant
RootLinearInterpolant <- function (x, y, y0 = 0) {
  if (is.unsorted(x)) {
    ind <- order(x)
    x <- x[ind]; y <- y[ind]
  }
  z <- y - y0
  ## which piecewise linear segment crosses zero?
  k <- which(z[-1] * z[-length(z)] < 0)
  ## analytically root finding
  xk <- x[k] - z[k] * (x[k + 1] - x[k]) / (z[k + 1] - z[k])
  xk
}

x <- M_2019_NHW$x
y <- M_2019_NHW$edag
y0 <- M_2019_NHW$ex_1_Hx
Thresh_M_2019_NHW <- RootLinearInterpolant(x, y, y0)
Thresh_M_2019_NHW
abline(v = Thresh_M_2019_NHW, lty = 2)



# Plots ----

plot(F_2019_API$x, F_2019_API$dx, type = "l", main = "Women")
lines(F_2019_IND$x, F_2019_IND$dx, type = "l", col = "red")
lines(F_2019_HIS$x, F_2019_HIS$dx, type = "l", col = "blue")
lines(F_2019_NHB$x, F_2019_NHB$dx, type = "l", col = "green")
lines(F_2019_NHW$x, F_2019_NHW$dx, type = "l", col = "orange")

plot(M_2019_API$x, M_2019_API$dx, type = "l", main = "Men")
lines(M_2019_IND$x, M_2019_IND$dx, type = "l", col = "red")
lines(M_2019_HIS$x, M_2019_HIS$dx, type = "l", col = "blue")
lines(M_2019_NHB$x, M_2019_NHB$dx, type = "l", col = "green")
lines(M_2019_NHW$x, M_2019_NHW$dx, type = "l", col = "orange")



############################## 2020 life tables ############################## 

# Women, 2020 ----

## Life table for Hispanic women, 2020 ----

url <- "https://ftp.cdc.gov/pub/Health_Statistics/NCHS/Publications/NVSR/71-01/Table06.xlsx"
destfile <- "Table06.xlsx"
curl_download(url, destfile)
F_2020_HIS <- read_excel(destfile, 
                         range = "A4:G104",
                         col_names = c("age","qx","lx","dx","Lx","Tx","ex"))

# Add rates
F_2020_HIS$mx <- F_2020_HIS$dx / F_2020_HIS$Lx

# Remove row for age 100
F_2020_HIS <- F_2020_HIS[0:100, ]

# Create 10 blank rows
F_2020_HIS[nrow(F_2020_HIS) + 1:11, ] <- NA

# Age is a character variable with intervals 0-1, 1-2 ,etc.. I just want the
# starting age, beginning with 0.
F_2020_HIS$x <- 0:110

# Create variables for year, sex, and race/ethnicity
F_2020_HIS$year <- 2020
F_2020_HIS$re <- "HIS"
F_2020_HIS$sex <- "F"

# Reorder the columns so x (age) is first and remove the character age variable.
F_2020_HIS <- F_2020_HIS[, c(10:12, 9, 8, 2:7)]

# Check class of all variables - all life table functions are numeric
sapply(F_2020_HIS, class)

# Kannisto coefficients
F_2020_HIS_85_99 <- F_2020_HIS[F_2020_HIS$x >= 85 & F_2020_HIS$x <=99, ]
coef_F_2020_HIS_85_99 <- glm(F_2020_HIS_85_99$mx ~ F_2020_HIS_85_99$x, 
                             family = binomial)[["coefficients"]]
coef_F_2020_HIS_85_99[1]  # Intercept
coef_F_2020_HIS_85_99[2]  # Slope

# Life table functions at ages 100-110
F_2020_HIS$mx[101:111] <- exp(coef_F_2020_HIS_85_99[1]+coef_F_2020_HIS_85_99[2]*F_2020_HIS$x[101:111])/(1+exp(coef_F_2020_HIS_85_99[1]+coef_F_2020_HIS_85_99[2]*F_2020_HIS$x[101:111]))
rm(F_2020_HIS_85_99)

F_2020_HIS$qx[101:110] <- F_2020_HIS$mx[101:110] / (1 + .5*F_2020_HIS$mx[101:110])
F_2020_HIS$qx[111] <- 1

F_2020_HIS$lx[101:111] <- (F_2020_HIS$lx[100:110]) * (1 - F_2020_HIS$qx[100:110])
for (x in 100:110) {
  F_2020_HIS$lx[101:111] <- (F_2020_HIS$lx[100:110]) * (1 - F_2020_HIS$qx[100:110])
}

F_2020_HIS$dx[101:111] <- F_2020_HIS$lx[101:111] * F_2020_HIS$qx[101:111]

F_2020_HIS$Lx[101:110] <- (F_2020_HIS$lx[101:110] + F_2020_HIS$lx[102:111])/2
F_2020_HIS$Lx[111] <- F_2020_HIS$dx[111] / F_2020_HIS$mx[111]

F_2020_HIS$Tx[111] <- F_2020_HIS$Lx[111]
for (x in 110:101) {
  F_2020_HIS$Tx[110:101] <- F_2020_HIS$Tx[111:102] + F_2020_HIS$Lx[110:101]
}

F_2020_HIS$ex[101:110] <- F_2020_HIS$Tx[101:110] / F_2020_HIS$lx[101:110]
F_2020_HIS$ex[111] <- 1/F_2020_HIS$mx[111]


# The LifeIneq commands require ax values
F_2020_HIS$ax <- NA
F_2020_HIS$ax[F_2020_HIS$x == 0] = 0.14
F_2020_HIS$ax[F_2020_HIS$x >=1 & F_2020_HIS$x <= 109] = 0.5
F_2020_HIS$ax[F_2020_HIS$x == 110] = F_2020_HIS$ex[F_2020_HIS$x == 110]

F_2020_HIS$edag <- ineq(age = F_2020_HIS$x, 
                        dx = F_2020_HIS$dx, 
                        lx = F_2020_HIS$lx, 
                        ex = F_2020_HIS$ex, 
                        ax = F_2020_HIS$ax, 
                        method = 'edag')


# Calculate threshold age

# Hx
F_2020_HIS$Hx[1] <- F_2020_HIS$qx[1]
for (x in 1:110) {
  F_2020_HIS$Hx[2:111] <- F_2020_HIS$qx[2:111] + F_2020_HIS$Hx[1:110]
}

# Threshold age, a-dagger, is the solution to the equation:
# e-dag(a) = exp(a)(1-H(a))
# where H is the cumulative hazard function.
# Source Bronnum-Hansen et al. (2021): https://bmjopen.bmj.com/content/11/6/e048192
F_2020_HIS$ex_1_Hx <- F_2020_HIS$ex * (1 - F_2020_HIS$Hx)

plot(F_2020_HIS$x, F_2020_HIS$ex_1_Hx, type = "l", col = "blue")
lines(F_2020_HIS$x, F_2020_HIS$edag, type = "l", col = "red")

# Approximate the point where the two functions intersect
# Source: https://stackoverflow.com/questions/52650467/how-to-estimate-x-value-from-y-value-input-after-approxfun-in-r
## with default value y0 = 0, it finds all roots of the interpolant
RootLinearInterpolant <- function (x, y, y0 = 0) {
  if (is.unsorted(x)) {
    ind <- order(x)
    x <- x[ind]; y <- y[ind]
  }
  z <- y - y0
  ## which piecewise linear segment crosses zero?
  k <- which(z[-1] * z[-length(z)] < 0)
  ## analytically root finding
  xk <- x[k] - z[k] * (x[k + 1] - x[k]) / (z[k + 1] - z[k])
  xk
}

x <- F_2020_HIS$x
y <- F_2020_HIS$edag
y0 <- F_2020_HIS$ex_1_Hx
Thresh_F_2020_HIS <- RootLinearInterpolant(x, y, y0)
Thresh_F_2020_HIS
abline(v = Thresh_F_2020_HIS, lty = 2)



## Life table for non-Hispanic black women, 2020 ----

url <- "https://ftp.cdc.gov/pub/Health_Statistics/NCHS/Publications/NVSR/71-01/Table15.xlsx"
destfile <- "Table15.xlsx"
curl_download(url, destfile)
F_2020_NHB <- read_excel(destfile, 
                         range = "A4:G104",
                         col_names = c("age","qx","lx","dx","Lx","Tx","ex"))

# Add rates
F_2020_NHB$mx <- F_2020_NHB$dx / F_2020_NHB$Lx

# Remove row for age 100
F_2020_NHB <- F_2020_NHB[0:100, ]

# Create 10 blank rows
F_2020_NHB[nrow(F_2020_NHB) + 1:11, ] <- NA

# Age is a character variable with intervals 0-1, 1-2 ,etc.. I just want the
# starting age, beginning with 0.
F_2020_NHB$x <- 0:110

# Create variables for year, sex, and race/ethnicity
F_2020_NHB$year <- 2020
F_2020_NHB$re <- "NHB"
F_2020_NHB$sex <- "F"

# Reorder the columns so x (age) is first and remove the character age variable.
F_2020_NHB <- F_2020_NHB[, c(10:12, 9, 8, 2:7)]

# Check class of all variables - all life table functions are numeric
sapply(F_2020_NHB, class)

# Kannisto coefficients
F_2020_NHB_85_99 <- F_2020_NHB[F_2020_NHB$x >= 85 & F_2020_NHB$x <=99, ]
coef_F_2020_NHB_85_99 <- glm(F_2020_NHB_85_99$mx ~ F_2020_NHB_85_99$x, 
                             family = binomial)[["coefficients"]]
coef_F_2020_NHB_85_99[1]  # Intercept
coef_F_2020_NHB_85_99[2]  # Slope

# Life table functions at ages 100-110
F_2020_NHB$mx[101:111] <- exp(coef_F_2020_NHB_85_99[1]+coef_F_2020_NHB_85_99[2]*F_2020_NHB$x[101:111])/(1+exp(coef_F_2020_NHB_85_99[1]+coef_F_2020_NHB_85_99[2]*F_2020_NHB$x[101:111]))
rm(F_2020_NHB_85_99)

F_2020_NHB$qx[101:110] <- F_2020_NHB$mx[101:110] / (1 + .5*F_2020_NHB$mx[101:110])
F_2020_NHB$qx[111] <- 1

F_2020_NHB$lx[101:111] <- (F_2020_NHB$lx[100:110]) * (1 - F_2020_NHB$qx[100:110])
for (x in 100:110) {
  F_2020_NHB$lx[101:111] <- (F_2020_NHB$lx[100:110]) * (1 - F_2020_NHB$qx[100:110])
}

F_2020_NHB$dx[101:111] <- F_2020_NHB$lx[101:111] * F_2020_NHB$qx[101:111]

F_2020_NHB$Lx[101:110] <- (F_2020_NHB$lx[101:110] + F_2020_NHB$lx[102:111])/2
F_2020_NHB$Lx[111] <- F_2020_NHB$dx[111] / F_2020_NHB$mx[111]

F_2020_NHB$Tx[111] <- F_2020_NHB$Lx[111]
for (x in 110:101) {
  F_2020_NHB$Tx[110:101] <- F_2020_NHB$Tx[111:102] + F_2020_NHB$Lx[110:101]
}

F_2020_NHB$ex[101:110] <- F_2020_NHB$Tx[101:110] / F_2020_NHB$lx[101:110]
F_2020_NHB$ex[111] <- 1/F_2020_NHB$mx[111]

# The LifeIneq commands require ax values
F_2020_NHB$ax <- NA
F_2020_NHB$ax[F_2020_NHB$x == 0] = 0.14
F_2020_NHB$ax[F_2020_NHB$x >=1 & F_2020_NHB$x <= 109] = 0.5
F_2020_NHB$ax[F_2020_NHB$x == 110] = F_2020_NHB$ex[F_2020_NHB$x == 110]

F_2020_NHB$edag <- ineq(age = F_2020_NHB$x, 
                        dx = F_2020_NHB$dx, 
                        lx = F_2020_NHB$lx, 
                        ex = F_2020_NHB$ex, 
                        ax = F_2020_NHB$ax, 
                        method = 'edag')


# Calculate threshold age

# Hx
F_2020_NHB$Hx[1] <- F_2020_NHB$qx[1]
for (x in 1:110) {
  F_2020_NHB$Hx[2:111] <- F_2020_NHB$qx[2:111] + F_2020_NHB$Hx[1:110]
}

# Threshold age, a-dagger, is the solution to the equation:
# e-dag(a) = exp(a)(1-H(a))
# where H is the cumulative hazard function.
# Source Bronnum-Hansen et al. (2021): https://bmjopen.bmj.com/content/11/6/e048192
F_2020_NHB$ex_1_Hx <- F_2020_NHB$ex * (1 - F_2020_NHB$Hx)

plot(F_2020_NHB$x, F_2020_NHB$ex_1_Hx, type = "l", col = "blue")
lines(F_2020_NHB$x, F_2020_NHB$edag, type = "l", col = "red")

# Approximate the point where the two functions intersect
# Source: https://stackoverflow.com/questions/52650467/how-to-estimate-x-value-from-y-value-input-after-approxfun-in-r
## with default value y0 = 0, it finds all roots of the interpolant
RootLinearInterpolant <- function (x, y, y0 = 0) {
  if (is.unsorted(x)) {
    ind <- order(x)
    x <- x[ind]; y <- y[ind]
  }
  z <- y - y0
  ## which piecewise linear segment crosses zero?
  k <- which(z[-1] * z[-length(z)] < 0)
  ## analytically root finding
  xk <- x[k] - z[k] * (x[k + 1] - x[k]) / (z[k + 1] - z[k])
  xk
}

x <- F_2020_NHB$x
y <- F_2020_NHB$edag
y0 <- F_2020_NHB$ex_1_Hx
Thresh_F_2020_NHB <- RootLinearInterpolant(x, y, y0)
Thresh_F_2020_NHB
abline(v = Thresh_F_2020_NHB, lty = 2)


## Life table for American Indian women, 2020 ----
url <- "https://ftp.cdc.gov/pub/Health_Statistics/NCHS/Publications/NVSR/71-01/Table09.xlsx"
destfile <- "Table09.xlsx"
curl_download(url, destfile)
F_2020_IND <- read_excel(destfile, 
                         range = "A4:G104",
                         col_names = c("age","qx","lx","dx","Lx","Tx","ex"))

# Add rates
F_2020_IND$mx <- F_2020_IND$dx / F_2020_IND$Lx

# Remove row for age 100
F_2020_IND <- F_2020_IND[0:100, ]

# Create 10 blank rows
F_2020_IND[nrow(F_2020_IND) + 1:11, ] <- NA

# Age is a character variable with intervals 0-1, 1-2 ,etc.. I just want the
# starting age, beginning with 0.
F_2020_IND$x <- 0:110

# Create variables for year, sex, and race/ethnicity
F_2020_IND$year <- 2020
F_2020_IND$re <- "IND"
F_2020_IND$sex <- "F"

# Reorder the columns so x (age) is first and remove the character age variable.
F_2020_IND <- F_2020_IND[, c(10:12, 9, 8, 2:7)]

# Check class of all variables - all life table functions are numeric
sapply(F_2020_IND, class)

# Kannisto coefficients
F_2020_IND_85_99 <- F_2020_IND[F_2020_IND$x >= 85 & F_2020_IND$x <=99, ]
coef_F_2020_IND_85_99 <- glm(F_2020_IND_85_99$mx ~ F_2020_IND_85_99$x, 
                             family = binomial)[["coefficients"]]
coef_F_2020_IND_85_99[1]  # Intercept
coef_F_2020_IND_85_99[2]  # Slope

# Life table functions at ages 100-110
F_2020_IND$mx[101:111] <- exp(coef_F_2020_IND_85_99[1]+coef_F_2020_IND_85_99[2]*F_2020_IND$x[101:111])/(1+exp(coef_F_2020_IND_85_99[1]+coef_F_2020_IND_85_99[2]*F_2020_IND$x[101:111]))
rm(F_2020_IND_85_99)

F_2020_IND$qx[101:110] <- F_2020_IND$mx[101:110] / (1 + .5*F_2020_IND$mx[101:110])
F_2020_IND$qx[111] <- 1

F_2020_IND$lx[101:111] <- (F_2020_IND$lx[100:110]) * (1 - F_2020_IND$qx[100:110])
for (x in 100:110) {
  F_2020_IND$lx[101:111] <- (F_2020_IND$lx[100:110]) * (1 - F_2020_IND$qx[100:110])
}

F_2020_IND$dx[101:111] <- F_2020_IND$lx[101:111] * F_2020_IND$qx[101:111]

F_2020_IND$Lx[101:110] <- (F_2020_IND$lx[101:110] + F_2020_IND$lx[102:111]) / 2
F_2020_IND$Lx[111] <- F_2020_IND$dx[111] / F_2020_IND$mx[111]

F_2020_IND$Tx[111] <- F_2020_IND$Lx[111]
for (x in 110:101) {
  F_2020_IND$Tx[110:101] <- F_2020_IND$Tx[111:102] + F_2020_IND$Lx[110:101]
}

F_2020_IND$ex[101:110] <- F_2020_IND$Tx[101:110] / F_2020_IND$lx[101:110]
F_2020_IND$ex[111] <- 1/F_2020_IND$mx[111]

# The LifeIneq commands require ax values
F_2020_IND$ax <- NA
F_2020_IND$ax[F_2020_IND$x == 0] = 0.14
F_2020_IND$ax[F_2020_IND$x >=1 & F_2020_IND$x <= 109] = 0.5
F_2020_IND$ax[F_2020_IND$x == 110] = F_2020_IND$ex[F_2020_IND$x == 110]

F_2020_IND$edag <- ineq(age = F_2020_IND$x, 
                        dx = F_2020_IND$dx, 
                        lx = F_2020_IND$lx, 
                        ex = F_2020_IND$ex, 
                        ax = F_2020_IND$ax, 
                        method = 'edag')


# Calculate threshold age

# Hx
F_2020_IND$Hx[1] <- F_2020_IND$qx[1]
for (x in 1:110) {
  F_2020_IND$Hx[2:111] <- F_2020_IND$qx[2:111] + F_2020_IND$Hx[1:110]
}

# Threshold age, a-dagger, is the solution to the equation:
# e-dag(a) = exp(a)(1-H(a))
# where H is the cumulative hazard function.
# Source Bronnum-Hansen et al. (2021): https://bmjopen.bmj.com/content/11/6/e048192
F_2020_IND$ex_1_Hx <- F_2020_IND$ex * (1 - F_2020_IND$Hx)

plot(F_2020_IND$x, F_2020_IND$ex_1_Hx, type = "l", col = "blue")
lines(F_2020_IND$x, F_2020_IND$edag, type = "l", col = "red")

# Approximate the point where the two functions intersect
# Source: https://stackoverflow.com/questions/52650467/how-to-estimate-x-value-from-y-value-input-after-approxfun-in-r
## with default value y0 = 0, it finds all roots of the interpolant
RootLinearInterpolant <- function (x, y, y0 = 0) {
  if (is.unsorted(x)) {
    ind <- order(x)
    x <- x[ind]; y <- y[ind]
  }
  z <- y - y0
  ## which piecewise linear segment crosses zero?
  k <- which(z[-1] * z[-length(z)] < 0)
  ## analytically root finding
  xk <- x[k] - z[k] * (x[k + 1] - x[k]) / (z[k + 1] - z[k])
  xk
}

x <- F_2020_IND$x
y <- F_2020_IND$edag
y0 <- F_2020_IND$ex_1_Hx
Thresh_F_2020_IND <- RootLinearInterpolant(x, y, y0)
Thresh_F_2020_IND
abline(v = Thresh_F_2020_IND, lty = 2)


## Life table for Asian American/Pacific Islander women, 2020 ----
url <- "https://ftp.cdc.gov/pub/Health_Statistics/NCHS/Publications/NVSR/71-01/Table12.xlsx"
destfile <- "Table12.xlsx"
curl_download(url, destfile)
F_2020_API <- read_excel(destfile, 
                         range = "A4:G104",
                         col_names = c("age","qx","lx","dx","Lx","Tx","ex"))

# Add rates
F_2020_API$mx <- F_2020_API$dx / F_2020_API$Lx

# Remove row for age 100
F_2020_API <- F_2020_API[0:100, ]

# Create 10 blank rows
F_2020_API[nrow(F_2020_API) + 1:11, ] <- NA

# Age is a character variable with intervals 0-1, 1-2 ,etc.. I just want the
# starting age, beginning with 0.
F_2020_API$x <- 0:110

# Create variables for year, sex, and race/ethnicity
F_2020_API$year <- 2020
F_2020_API$re <- "API"
F_2020_API$sex <- "F"

# Reorder the columns so x (age) is first and remove the character age variable.
F_2020_API <- F_2020_API[, c(10:12, 9, 8, 2:7)]

# Check class of all variables - all life table functions are numeric
sapply(F_2020_API, class)

# Kannisto coefficients
F_2020_API_85_99 <- F_2020_API[F_2020_API$x >= 85 & F_2020_API$x <=99, ]
coef_F_2020_API_85_99 <- glm(F_2020_API_85_99$mx ~ F_2020_API_85_99$x, 
                             family = binomial)[["coefficients"]]
coef_F_2020_API_85_99[1]  # Intercept
coef_F_2020_API_85_99[2]  # Slope

# Life table functions at ages 100-110
F_2020_API$mx[101:111] <- exp(coef_F_2020_API_85_99[1]+coef_F_2020_API_85_99[2]*F_2020_API$x[101:111])/(1+exp(coef_F_2020_API_85_99[1]+coef_F_2020_API_85_99[2]*F_2020_API$x[101:111]))
rm(F_2020_API_85_99)

F_2020_API$qx[101:110] <- F_2020_API$mx[101:110] / (1 + .5*F_2020_API$mx[101:110])
F_2020_API$qx[111] <- 1

F_2020_API$lx[101:111] <- (F_2020_API$lx[100:110]) * (1 - F_2020_API$qx[100:110])
for (x in 100:110) {
  F_2020_API$lx[101:111] <- (F_2020_API$lx[100:110]) * (1 - F_2020_API$qx[100:110])
}

F_2020_API$dx[101:111] <- F_2020_API$lx[101:111] * F_2020_API$qx[101:111]

F_2020_API$Lx[101:110] <- (F_2020_API$lx[101:110] + F_2020_API$lx[102:111]) / 2
F_2020_API$Lx[111] <- F_2020_API$dx[111] / F_2020_API$mx[111]

F_2020_API$Tx[111] <- F_2020_API$Lx[111]
for (x in 110:101) {
  F_2020_API$Tx[110:101] <- F_2020_API$Tx[111:102] + F_2020_API$Lx[110:101]
}

F_2020_API$ex[101:110] <- F_2020_API$Tx[101:110] / F_2020_API$lx[101:110]
F_2020_API$ex[111] <- 1/F_2020_API$mx[111]

# The LifeIneq commands require ax values
F_2020_API$ax <- NA
F_2020_API$ax[F_2020_API$x == 0] = 0.14
F_2020_API$ax[F_2020_API$x >=1 & F_2020_API$x <= 109] = 0.5
F_2020_API$ax[F_2020_API$x == 110] = F_2020_API$ex[F_2020_API$x == 110]

F_2020_API$edag <- ineq(age = F_2020_API$x, 
                        dx = F_2020_API$dx, 
                        lx = F_2020_API$lx, 
                        ex = F_2020_API$ex, 
                        ax = F_2020_API$ax, 
                        method = 'edag')


# Calculate threshold age

# Hx
F_2020_API$Hx[1] <- F_2020_API$qx[1]
for (x in 1:110) {
  F_2020_API$Hx[2:111] <- F_2020_API$qx[2:111] + F_2020_API$Hx[1:110]
}

# Threshold age, a-dagger, is the solution to the equation:
# e-dag(a) = exp(a)(1-H(a))
# where H is the cumulative hazard function.
# Source Bronnum-Hansen et al. (2021): https://bmjopen.bmj.com/content/11/6/e048192
F_2020_API$ex_1_Hx <- F_2020_API$ex * (1 - F_2020_API$Hx)

plot(F_2020_API$x, F_2020_API$ex_1_Hx, type = "l", col = "blue")
lines(F_2020_API$x, F_2020_API$edag, type = "l", col = "red")

# Approximate the point where the two functions intersect
# Source: https://stackoverflow.com/questions/52650467/how-to-estimate-x-value-from-y-value-input-after-approxfun-in-r
## with default value y0 = 0, it finds all roots of the interpolant
RootLinearInterpolant <- function (x, y, y0 = 0) {
  if (is.unsorted(x)) {
    ind <- order(x)
    x <- x[ind]; y <- y[ind]
  }
  z <- y - y0
  ## which piecewise linear segment crosses zero?
  k <- which(z[-1] * z[-length(z)] < 0)
  ## analytically root finding
  xk <- x[k] - z[k] * (x[k + 1] - x[k]) / (z[k + 1] - z[k])
  xk
}

x <- F_2020_API$x
y <- F_2020_API$edag
y0 <- F_2020_API$ex_1_Hx
Thresh_F_2020_API <- RootLinearInterpolant(x, y, y0)
Thresh_F_2020_API
abline(v = Thresh_F_2020_API, lty = 2)



## Life table for Non-Hispanic white women, 2020 ----
url <- "https://ftp.cdc.gov/pub/Health_Statistics/NCHS/Publications/NVSR/71-01/Table18.xlsx"
destfile <- "Table18.xlsx"
curl_download(url, destfile)
F_2020_NHW <- read_excel(destfile, 
                         range = "A4:G104",
                         col_names = c("age","qx","lx","dx","Lx","Tx","ex"))

# Add rates
F_2020_NHW$mx <- F_2020_NHW$dx/F_2020_NHW$Lx

# Remove row for age 100
F_2020_NHW <- F_2020_NHW[0:100, ]

# Create 10 blank rows
F_2020_NHW[nrow(F_2020_NHW) + 1:11, ] <- NA

# Age is a character variable with intervals 0-1, 1-2 ,etc.. I just want the
# starting age, beginning with 0.
F_2020_NHW$x <- 0:110

# Create variables for year, sex, and race/ethnicity
F_2020_NHW$year <- 2020
F_2020_NHW$re <- "NHW"
F_2020_NHW$sex <- "F"

# Reorder the columns so x (age) is first and remove the character age variable.
F_2020_NHW <- F_2020_NHW[, c(10:12, 9, 8, 2:7)]

# Check class of all variables - all life table functions are numeric
sapply(F_2020_NHW, class)

# Kannisto coefficients
F_2020_NHW_85_99 <- F_2020_NHW[F_2020_NHW$x >= 85 & F_2020_NHW$x <=99, ]
coef_F_2020_NHW_85_99 <- glm(F_2020_NHW_85_99$mx ~ F_2020_NHW_85_99$x, 
                             family = binomial)[["coefficients"]]
coef_F_2020_NHW_85_99[1]  # Intercept
coef_F_2020_NHW_85_99[2]  # Slope

# Life table functions at ages 100-110
F_2020_NHW$mx[101:111] <- exp(coef_F_2020_NHW_85_99[1]+coef_F_2020_NHW_85_99[2]*F_2020_NHW$x[101:111])/(1+exp(coef_F_2020_NHW_85_99[1]+coef_F_2020_NHW_85_99[2]*F_2020_NHW$x[101:111]))
rm(F_2020_NHW_85_99)

F_2020_NHW$qx[101:110] <- F_2020_NHW$mx[101:110]/(1 + .5*F_2020_NHW$mx[101:110])
F_2020_NHW$qx[111] <- 1

F_2020_NHW$lx[101:111] <- (F_2020_NHW$lx[100:110]) * (1 - F_2020_NHW$qx[100:110])
for (x in 100:110) {
  F_2020_NHW$lx[101:111] <- (F_2020_NHW$lx[100:110]) * (1 - F_2020_NHW$qx[100:110])
}

F_2020_NHW$dx[101:111] <- F_2020_NHW$lx[101:111] * F_2020_NHW$qx[101:111]

F_2020_NHW$Lx[101:110] <- (F_2020_NHW$lx[101:110] + F_2020_NHW$lx[102:111])/2
F_2020_NHW$Lx[111] <- F_2020_NHW$dx[111]/F_2020_NHW$mx[111]

F_2020_NHW$Tx[111] <- F_2020_NHW$Lx[111]
for (x in 110:101) {
  F_2020_NHW$Tx[110:101] <- F_2020_NHW$Tx[111:102] + F_2020_NHW$Lx[110:101]
}

F_2020_NHW$ex[101:110] <- F_2020_NHW$Tx[101:110] / F_2020_NHW$lx[101:110]
F_2020_NHW$ex[111] <- 1/F_2020_NHW$mx[111]

# The LifeIneq commands require ax values
F_2020_NHW$ax <- NA
F_2020_NHW$ax[F_2020_NHW$x == 0] = 0.14
F_2020_NHW$ax[F_2020_NHW$x >=1 & F_2020_NHW$x <= 109] = 0.5
F_2020_NHW$ax[F_2020_NHW$x == 110] = F_2020_NHW$ex[F_2020_NHW$x == 110]

F_2020_NHW$edag <- ineq(age = F_2020_NHW$x, 
                        dx = F_2020_NHW$dx, 
                        lx = F_2020_NHW$lx, 
                        ex = F_2020_NHW$ex, 
                        ax = F_2020_NHW$ax, 
                        method = 'edag')


# Calculate threshold age

# Hx
F_2020_NHW$Hx[1] <- F_2020_NHW$qx[1]
for (x in 1:110) {
  F_2020_NHW$Hx[2:111] <- F_2020_NHW$qx[2:111] + F_2020_NHW$Hx[1:110]
}

# Threshold age, a-dagger, is the solution to the equation:
# e-dag(a) = exp(a)(1-H(a))
# where H is the cumulative hazard function.
# Source Bronnum-Hansen et al. (2021): https://bmjopen.bmj.com/content/11/6/e048192
F_2020_NHW$ex_1_Hx <- F_2020_NHW$ex * (1 - F_2020_NHW$Hx)

plot(F_2020_NHW$x, F_2020_NHW$ex_1_Hx, type = "l", col = "blue")
lines(F_2020_NHW$x, F_2020_NHW$edag, type = "l", col = "red")

# Approximate the point where the two functions intersect
# Source: https://stackoverflow.com/questions/52650467/how-to-estimate-x-value-from-y-value-input-after-approxfun-in-r
## with default value y0 = 0, it finds all roots of the interpolant
RootLinearInterpolant <- function (x, y, y0 = 0) {
  if (is.unsorted(x)) {
    NHW <- order(x)
    x <- x[NHW]; y <- y[NHW]
  }
  z <- y - y0
  ## which piecewise linear segment crosses zero?
  k <- which(z[-1] * z[-length(z)] < 0)
  ## analytically root finding
  xk <- x[k] - z[k] * (x[k + 1] - x[k]) / (z[k + 1] - z[k])
  xk
}

x <- F_2020_NHW$x
y <- F_2020_NHW$edag
y0 <- F_2020_NHW$ex_1_Hx
Thresh_F_2020_NHW <- RootLinearInterpolant(x, y, y0)
Thresh_F_2020_NHW
abline(v = Thresh_F_2020_NHW, lty = 2)



# Men, 2020 ----

## Life table for Hispanic men, 2020 ----

url <- "https://ftp.cdc.gov/pub/Health_Statistics/NCHS/Publications/NVSR/71-01/Table05.xlsx"
destfile <- "Table05.xlsx"
curl_download(url, destfile)
M_2020_HIS <- read_excel(destfile, 
                         range = "A4:G104",
                         col_names = c("age","qx","lx","dx","Lx","Tx","ex"))

# Add rates
M_2020_HIS$mx <- M_2020_HIS$dx / M_2020_HIS$Lx

# Remove row for age 100
M_2020_HIS <- M_2020_HIS[0:100, ]

# Create 10 blank rows
M_2020_HIS[nrow(M_2020_HIS) + 1:11, ] <- NA

# Age is a character variable with intervals 0-1, 1-2 ,etc.. I just want the
# starting age, beginning with 0.
M_2020_HIS$x <- 0:110

# Create variables for year, sex, and race/ethnicity
M_2020_HIS$year <- 2020
M_2020_HIS$re <- "HIS"
M_2020_HIS$sex <- "M"

# Reorder the columns so x (age) is first and remove the character age variable.
M_2020_HIS <- M_2020_HIS[, c(10:12, 9, 8, 2:7)]

# Check class of all variables - all life table functions are numeric
sapply(M_2020_HIS, class)

# Kannisto coefficients
M_2020_HIS_85_99 <- M_2020_HIS[M_2020_HIS$x >= 85 & M_2020_HIS$x <=99, ]
coef_M_2020_HIS_85_99 <- glm(M_2020_HIS_85_99$mx ~ M_2020_HIS_85_99$x, 
                             family = binomial)[["coefficients"]]
coef_M_2020_HIS_85_99[1]  # Intercept
coef_M_2020_HIS_85_99[2]  # Slope

# Life table functions at ages 100-110
M_2020_HIS$mx[101:111] <- exp(coef_M_2020_HIS_85_99[1]+coef_M_2020_HIS_85_99[2]*M_2020_HIS$x[101:111])/(1+exp(coef_M_2020_HIS_85_99[1]+coef_M_2020_HIS_85_99[2]*M_2020_HIS$x[101:111]))
rm(M_2020_HIS_85_99)

M_2020_HIS$qx[101:110] <- M_2020_HIS$mx[101:110] / (1 + .5*M_2020_HIS$mx[101:110])
M_2020_HIS$qx[111] <- 1

M_2020_HIS$lx[101:111] <- (M_2020_HIS$lx[100:110]) * (1 - M_2020_HIS$qx[100:110])
for (x in 100:110) {
  M_2020_HIS$lx[101:111] <- (M_2020_HIS$lx[100:110]) * (1 - M_2020_HIS$qx[100:110])
}

M_2020_HIS$dx[101:111] <- M_2020_HIS$lx[101:111] * M_2020_HIS$qx[101:111]

M_2020_HIS$Lx[101:110] <- (M_2020_HIS$lx[101:110] + M_2020_HIS$lx[102:111]) / 2
M_2020_HIS$Lx[111] <- M_2020_HIS$dx[111] / M_2020_HIS$mx[111]

M_2020_HIS$Tx[111] <- M_2020_HIS$Lx[111]
for (x in 110:101) {
  M_2020_HIS$Tx[110:101] <- M_2020_HIS$Tx[111:102] + M_2020_HIS$Lx[110:101]
}

M_2020_HIS$ex[101:110] <- M_2020_HIS$Tx[101:110] / M_2020_HIS$lx[101:110]
M_2020_HIS$ex[111] <- 1/M_2020_HIS$mx[111]


# The LifeIneq commands require ax values
M_2020_HIS$ax <- NA
M_2020_HIS$ax[M_2020_HIS$x == 0] = 0.14
M_2020_HIS$ax[M_2020_HIS$x >=1 & M_2020_HIS$x <= 109] = 0.5
M_2020_HIS$ax[M_2020_HIS$x == 110] = M_2020_HIS$ex[M_2020_HIS$x == 110]

M_2020_HIS$edag <- ineq(age = M_2020_HIS$x, 
                        dx = M_2020_HIS$dx, 
                        lx = M_2020_HIS$lx, 
                        ex = M_2020_HIS$ex, 
                        ax = M_2020_HIS$ax, 
                        method = 'edag')


# Calculate threshold age

# Hx
M_2020_HIS$Hx[1] <- M_2020_HIS$qx[1]
for (x in 1:110) {
  M_2020_HIS$Hx[2:111] <- M_2020_HIS$qx[2:111] + M_2020_HIS$Hx[1:110]
}

# Threshold age, a-dagger, is the solution to the equation:
# e-dag(a) = exp(a)(1-H(a))
# where H is the cumulative hazard function.
# Source Bronnum-Hansen et al. (2021): https://bmjopen.bmj.com/content/11/6/e048192
M_2020_HIS$ex_1_Hx <- M_2020_HIS$ex * (1 - M_2020_HIS$Hx)

plot(M_2020_HIS$x, M_2020_HIS$ex_1_Hx, type = "l", col = "blue")
lines(M_2020_HIS$x, M_2020_HIS$edag, type = "l", col = "red")

# Approximate the point where the two functions intersect
# Source: https://stackoverflow.com/questions/52650467/how-to-estimate-x-value-from-y-value-input-after-approxfun-in-r
## with default value y0 = 0, it finds all roots of the interpolant
RootLinearInterpolant <- function (x, y, y0 = 0) {
  if (is.unsorted(x)) {
    ind <- order(x)
    x <- x[ind]; y <- y[ind]
  }
  z <- y - y0
  ## which piecewise linear segment crosses zero?
  k <- which(z[-1] * z[-length(z)] < 0)
  ## analytically root finding
  xk <- x[k] - z[k] * (x[k + 1] - x[k]) / (z[k + 1] - z[k])
  xk
}

x <- M_2020_HIS$x
y <- M_2020_HIS$edag
y0 <- M_2020_HIS$ex_1_Hx
Thresh_M_2020_HIS <- RootLinearInterpolant(x, y, y0)
Thresh_M_2020_HIS
abline(v = Thresh_M_2020_HIS, lty = 2)


## Life table for non-Hispanic black men, 2020 ----

url <- "https://ftp.cdc.gov/pub/Health_Statistics/NCHS/Publications/NVSR/71-01/Table14.xlsx"
destfile <- "Table14.xlsx"
curl_download(url, destfile)
M_2020_NHB <- read_excel(destfile, 
                         range = "A4:G104",
                         col_names = c("age","qx","lx","dx","Lx","Tx","ex"))

# Add rates
M_2020_NHB$mx <- M_2020_NHB$dx / M_2020_NHB$Lx

# Remove row for age 100
M_2020_NHB <- M_2020_NHB[0:100, ]

# Create 10 blank rows
M_2020_NHB[nrow(M_2020_NHB) + 1:11, ] <- NA

# Age is a character variable with intervals 0-1, 1-2 ,etc.. I just want the
# starting age, beginning with 0.
M_2020_NHB$x <- 0:110

# Create variables for year, sex, and race/ethnicity
M_2020_NHB$year <- 2020
M_2020_NHB$re <- "NHB"
M_2020_NHB$sex <- "M"

# Reorder the columns so x (age) is first and remove the character age variable.
M_2020_NHB <- M_2020_NHB[, c(10:12, 9, 8, 2:7)]

# Check class of all variables - all life table functions are numeric
sapply(M_2020_NHB, class)

# Kannisto coefficients
M_2020_NHB_85_99 <- M_2020_NHB[M_2020_NHB$x >= 85 & M_2020_NHB$x <=99, ]
coef_M_2020_NHB_85_99 <- glm(M_2020_NHB_85_99$mx ~ M_2020_NHB_85_99$x, 
                             family = binomial)[["coefficients"]]
coef_M_2020_NHB_85_99[1]  # Intercept
coef_M_2020_NHB_85_99[2]  # Slope

# Life table functions at ages 100-110
M_2020_NHB$mx[101:111] <- exp(coef_M_2020_NHB_85_99[1]+coef_M_2020_NHB_85_99[2]*M_2020_NHB$x[101:111])/(1+exp(coef_M_2020_NHB_85_99[1]+coef_M_2020_NHB_85_99[2]*M_2020_NHB$x[101:111]))
rm(M_2020_NHB_85_99)

M_2020_NHB$qx[101:110] <- M_2020_NHB$mx[101:110] / (1 + .5*M_2020_NHB$mx[101:110])
M_2020_NHB$qx[111] <- 1

M_2020_NHB$lx[101:111] <- (M_2020_NHB$lx[100:110]) * (1 - M_2020_NHB$qx[100:110])
for (x in 100:110) {
  M_2020_NHB$lx[101:111] <- (M_2020_NHB$lx[100:110]) * (1 - M_2020_NHB$qx[100:110])
}

M_2020_NHB$dx[101:111] <- M_2020_NHB$lx[101:111] * M_2020_NHB$qx[101:111]

M_2020_NHB$Lx[101:110] <- (M_2020_NHB$lx[101:110] + M_2020_NHB$lx[102:111]) / 2
M_2020_NHB$Lx[111] <- M_2020_NHB$dx[111] / M_2020_NHB$mx[111]

M_2020_NHB$Tx[111] <- M_2020_NHB$Lx[111]
for (x in 110:101) {
  M_2020_NHB$Tx[110:101] <- M_2020_NHB$Tx[111:102] + M_2020_NHB$Lx[110:101]
}

M_2020_NHB$ex[101:110] <- M_2020_NHB$Tx[101:110] / M_2020_NHB$lx[101:110]
M_2020_NHB$ex[111] <- 1/M_2020_NHB$mx[111]


# The LifeIneq commands require ax values
M_2020_NHB$ax <- NA
M_2020_NHB$ax[M_2020_NHB$x == 0] = 0.14
M_2020_NHB$ax[M_2020_NHB$x >=1 & M_2020_NHB$x <= 109] = 0.5
M_2020_NHB$ax[M_2020_NHB$x == 110] = M_2020_NHB$ex[M_2020_NHB$x == 110]

M_2020_NHB$edag <- ineq(age = M_2020_NHB$x, 
                        dx = M_2020_NHB$dx, 
                        lx = M_2020_NHB$lx, 
                        ex = M_2020_NHB$ex, 
                        ax = M_2020_NHB$ax, 
                        method = 'edag')


# Calculate threshold age

# Hx
M_2020_NHB$Hx[1] <- M_2020_NHB$qx[1]
for (x in 1:110) {
  M_2020_NHB$Hx[2:111] <- M_2020_NHB$qx[2:111] + M_2020_NHB$Hx[1:110]
}

# Threshold age, a-dagger, is the solution to the equation:
# e-dag(a) = exp(a)(1-H(a))
# where H is the cumulative hazard function.
# Source Bronnum-Hansen et al. (2021): https://bmjopen.bmj.com/content/11/6/e048192
M_2020_NHB$ex_1_Hx <- M_2020_NHB$ex * (1 - M_2020_NHB$Hx)

plot(M_2020_NHB$x, M_2020_NHB$ex_1_Hx, type = "l", col = "blue")
lines(M_2020_NHB$x, M_2020_NHB$edag, type = "l", col = "red")

# Approximate the point where the two functions intersect
# Source: https://stackoverflow.com/questions/52650467/how-to-estimate-x-value-from-y-value-input-after-approxfun-in-r
## with default value y0 = 0, it finds all roots of the interpolant
RootLinearInterpolant <- function (x, y, y0 = 0) {
  if (is.unsorted(x)) {
    ind <- order(x)
    x <- x[ind]; y <- y[ind]
  }
  z <- y - y0
  ## which piecewise linear segment crosses zero?
  k <- which(z[-1] * z[-length(z)] < 0)
  ## analytically root finding
  xk <- x[k] - z[k] * (x[k + 1] - x[k]) / (z[k + 1] - z[k])
  xk
}

x <- M_2020_NHB$x
y <- M_2020_NHB$edag
y0 <- M_2020_NHB$ex_1_Hx
Thresh_M_2020_NHB <- RootLinearInterpolant(x, y, y0)
Thresh_M_2020_NHB
abline(v = Thresh_M_2020_NHB, lty = 2)





## Life table for American Indian men, 2020 ----

url <- "https://ftp.cdc.gov/pub/Health_Statistics/NCHS/Publications/NVSR/70-19/Table08.xlsx"
destfile <- "Table08.xlsx"
curl_download(url, destfile)
M_2020_IND <- read_excel(destfile, 
                         range = "A4:G104",
                         col_names = c("age","qx","lx","dx","Lx","Tx","ex"))

# Add rates
M_2020_IND$mx <- M_2020_IND$dx / M_2020_IND$Lx

# Remove row for age 100
M_2020_IND <- M_2020_IND[0:100, ]

# Create 10 blank rows
M_2020_IND[nrow(M_2020_IND) + 1:11, ] <- NA

# Age is a character variable with intervals 0-1, 1-2 ,etc.. I just want the
# starting age, beginning with 0.
M_2020_IND$x <- 0:110

# Create variables for year, sex, and race/ethnicity
M_2020_IND$year <- 2020
M_2020_IND$re <- "IND"
M_2020_IND$sex <- "M"

# Reorder the columns so x (age) is first and remove the character age variable.
M_2020_IND <- M_2020_IND[, c(10:12, 9, 8, 2:7)]

# Check class of all variables - all life table functions are numeric
sapply(M_2020_IND, class)

# Kannisto coefficients
M_2020_IND_85_99 <- M_2020_IND[M_2020_IND$x >= 85 & M_2020_IND$x <=99, ]
coef_M_2020_IND_85_99 <- glm(M_2020_IND_85_99$mx ~ M_2020_IND_85_99$x, 
                             family = binomial)[["coefficients"]]
coef_M_2020_IND_85_99[1]  # Intercept
coef_M_2020_IND_85_99[2]  # Slope

# Life table functions at ages 100-110
M_2020_IND$mx[101:111] <- exp(coef_M_2020_IND_85_99[1]+coef_M_2020_IND_85_99[2]*M_2020_IND$x[101:111])/(1+exp(coef_M_2020_IND_85_99[1]+coef_M_2020_IND_85_99[2]*M_2020_IND$x[101:111]))
rm(M_2020_IND_85_99)

M_2020_IND$qx[101:110] <- M_2020_IND$mx[101:110] / (1 + .5*M_2020_IND$mx[101:110])
M_2020_IND$qx[111] <- 1

M_2020_IND$lx[101:111] <- (M_2020_IND$lx[100:110]) * (1 - M_2020_IND$qx[100:110])
for (x in 100:110) {
  M_2020_IND$lx[101:111] <- (M_2020_IND$lx[100:110]) * (1 - M_2020_IND$qx[100:110])
}

M_2020_IND$dx[101:111] <- M_2020_IND$lx[101:111] * M_2020_IND$qx[101:111]

M_2020_IND$Lx[101:110] <- (M_2020_IND$lx[101:110] + M_2020_IND$lx[102:111]) / 2
M_2020_IND$Lx[111] <- M_2020_IND$dx[111] / M_2020_IND$mx[111]

M_2020_IND$Tx[111] <- M_2020_IND$Lx[111]
for (x in 110:101) {
  M_2020_IND$Tx[110:101] <- M_2020_IND$Tx[111:102] + M_2020_IND$Lx[110:101]
}

M_2020_IND$ex[101:110] <- M_2020_IND$Tx[101:110] / M_2020_IND$lx[101:110]
M_2020_IND$ex[111] <- 1/M_2020_IND$mx[111]


# The LifeIneq commands require ax values
M_2020_IND$ax <- NA
M_2020_IND$ax[M_2020_IND$x == 0] = 0.14
M_2020_IND$ax[M_2020_IND$x >=1 & M_2020_IND$x <= 109] = 0.5
M_2020_IND$ax[M_2020_IND$x == 110] = M_2020_IND$ex[M_2020_IND$x == 110]

M_2020_IND$edag <- ineq(age = M_2020_IND$x, 
                        dx = M_2020_IND$dx, 
                        lx = M_2020_IND$lx, 
                        ex = M_2020_IND$ex, 
                        ax = M_2020_IND$ax, 
                        method = 'edag')


# Calculate threshold age

# Hx
M_2020_IND$Hx[1] <- M_2020_IND$qx[1]
for (x in 1:110) {
  M_2020_IND$Hx[2:111] <- M_2020_IND$qx[2:111] + M_2020_IND$Hx[1:110]
}

# Threshold age, a-dagger, is the solution to the equation:
# e-dag(a) = exp(a)(1-H(a))
# where H is the cumulative hazard function.
# Source Bronnum-Hansen et al. (2021): https://bmjopen.bmj.com/content/11/6/e048192
M_2020_IND$ex_1_Hx <- M_2020_IND$ex * (1 - M_2020_IND$Hx)

plot(M_2020_IND$x, M_2020_IND$ex_1_Hx, type = "l", col = "blue")
lines(M_2020_IND$x, M_2020_IND$edag, type = "l", col = "red")

# Approximate the point where the two functions intersect
# Source: https://stackoverflow.com/questions/52650467/how-to-estimate-x-value-from-y-value-input-after-approxfun-in-r
## with default value y0 = 0, it finds all roots of the interpolant
RootLinearInterpolant <- function (x, y, y0 = 0) {
  if (is.unsorted(x)) {
    ind <- order(x)
    x <- x[ind]; y <- y[ind]
  }
  z <- y - y0
  ## which piecewise linear segment crosses zero?
  k <- which(z[-1] * z[-length(z)] < 0)
  ## analytically root finding
  xk <- x[k] - z[k] * (x[k + 1] - x[k]) / (z[k + 1] - z[k])
  xk
}

x <- M_2020_IND$x
y <- M_2020_IND$edag
y0 <- M_2020_IND$ex_1_Hx
Thresh_M_2020_IND <- RootLinearInterpolant(x, y, y0)
Thresh_M_2020_IND
abline(v = Thresh_M_2020_IND, lty = 2)



## Life table for Asian/Pacific Islander men, 2020 ----

url <- "https://ftp.cdc.gov/pub/Health_Statistics/NCHS/Publications/NVSR/71-01/Table11.xlsx"
destfile <- "Table11.xlsx"
curl_download(url, destfile)
M_2020_API <- read_excel(destfile, 
                         range = "A4:G104",
                         col_names = c("age","qx","lx","dx","Lx","Tx","ex"))

# Add rates
M_2020_API$mx <- M_2020_API$dx / M_2020_API$Lx

# Remove row for age 100
M_2020_API <- M_2020_API[0:100, ]

# Create 10 blank rows
M_2020_API[nrow(M_2020_API) + 1:11, ] <- NA

# Age is a character variable with intervals 0-1, 1-2 ,etc.. I just want the
# starting age, beginning with 0.
M_2020_API$x <- 0:110

# Create variables for year, sex, and race/ethnicity
M_2020_API$year <- 2020
M_2020_API$re <- "API"
M_2020_API$sex <- "M"

# Reorder the columns so x (age) is first and remove the character age variable.
M_2020_API <- M_2020_API[, c(10:12, 9, 8, 2:7)]

# Check class of all variables - all life table functions are numeric
sapply(M_2020_API, class)

# Kannisto coefficients
M_2020_API_85_99 <- M_2020_API[M_2020_API$x >= 85 & M_2020_API$x <=99, ]
coef_M_2020_API_85_99 <- glm(M_2020_API_85_99$mx ~ M_2020_API_85_99$x, 
                             family = binomial)[["coefficients"]]
coef_M_2020_API_85_99[1]  # Intercept
coef_M_2020_API_85_99[2]  # Slope

# Life table functions at ages 100-110
M_2020_API$mx[101:111] <- exp(coef_M_2020_API_85_99[1]+coef_M_2020_API_85_99[2]*M_2020_API$x[101:111])/(1+exp(coef_M_2020_API_85_99[1]+coef_M_2020_API_85_99[2]*M_2020_API$x[101:111]))
rm(M_2020_API_85_99)

M_2020_API$qx[101:110] <- M_2020_API$mx[101:110] / (1 + .5*M_2020_API$mx[101:110])
M_2020_API$qx[111] <- 1

M_2020_API$lx[101:111] <- (M_2020_API$lx[100:110]) * (1 - M_2020_API$qx[100:110])
for (x in 100:110) {
  M_2020_API$lx[101:111] <- (M_2020_API$lx[100:110]) * (1 - M_2020_API$qx[100:110])
}

M_2020_API$dx[101:111] <- M_2020_API$lx[101:111] * M_2020_API$qx[101:111]

M_2020_API$Lx[101:110] <- (M_2020_API$lx[101:110] + M_2020_API$lx[102:111]) / 2
M_2020_API$Lx[111] <- M_2020_API$dx[111] / M_2020_API$mx[111]

M_2020_API$Tx[111] <- M_2020_API$Lx[111]
for (x in 110:101) {
  M_2020_API$Tx[110:101] <- M_2020_API$Tx[111:102] + M_2020_API$Lx[110:101]
}

M_2020_API$ex[101:110] <- M_2020_API$Tx[101:110] / M_2020_API$lx[101:110]
M_2020_API$ex[111] <- 1/M_2020_API$mx[111]


# The LifeIneq commands require ax values
M_2020_API$ax <- NA
M_2020_API$ax[M_2020_API$x == 0] = 0.14
M_2020_API$ax[M_2020_API$x >=1 & M_2020_API$x <= 109] = 0.5
M_2020_API$ax[M_2020_API$x == 110] = M_2020_API$ex[M_2020_API$x == 110]

M_2020_API$edag <- ineq(age = M_2020_API$x, 
                        dx = M_2020_API$dx, 
                        lx = M_2020_API$lx, 
                        ex = M_2020_API$ex, 
                        ax = M_2020_API$ax, 
                        method = 'edag')


# Calculate threshold age

# Hx
M_2020_API$Hx[1] <- M_2020_API$qx[1]
for (x in 1:110) {
  M_2020_API$Hx[2:111] <- M_2020_API$qx[2:111] + M_2020_API$Hx[1:110]
}

# Threshold age, a-dagger, is the solution to the equation:
# e-dag(a) = exp(a)(1-H(a))
# where H is the cumulative hazard function.
# Source Bronnum-Hansen et al. (2021): https://bmjopen.bmj.com/content/11/6/e048192
M_2020_API$ex_1_Hx <- M_2020_API$ex * (1 - M_2020_API$Hx)

plot(M_2020_API$x, M_2020_API$ex_1_Hx, type = "l", col = "blue")
lines(M_2020_API$x, M_2020_API$edag, type = "l", col = "red")

# Approximate the point where the two functions intersect
# Source: https://stackoverflow.com/questions/52650467/how-to-estimate-x-value-from-y-value-input-after-approxfun-in-r
## with default value y0 = 0, it finds all roots of the interpolant
RootLinearInterpolant <- function (x, y, y0 = 0) {
  if (is.unsorted(x)) {
    ind <- order(x)
    x <- x[ind]; y <- y[ind]
  }
  z <- y - y0
  ## which piecewise linear segment crosses zero?
  k <- which(z[-1] * z[-length(z)] < 0)
  ## analytically root finding
  xk <- x[k] - z[k] * (x[k + 1] - x[k]) / (z[k + 1] - z[k])
  xk
}

x <- M_2020_API$x
y <- M_2020_API$edag
y0 <- M_2020_API$ex_1_Hx
Thresh_M_2020_API <- RootLinearInterpolant(x, y, y0)
Thresh_M_2020_API
abline(v = Thresh_M_2020_API, lty = 2)


## Life table for Non-Hispanic white men, 2020 ----

url <- "https://ftp.cdc.gov/pub/Health_Statistics/NCHS/Publications/NVSR/71-01/Table17.xlsx"
destfile <- "Table17.xlsx"
curl_download(url, destfile)
M_2020_NHW <- read_excel(destfile, 
                         range = "A4:G104",
                         col_names = c("age","qx","lx","dx","Lx","Tx","ex"))

# Add rates
M_2020_NHW$mx <- M_2020_NHW$dx / M_2020_NHW$Lx

# Remove row for age 100
M_2020_NHW <- M_2020_NHW[0:100, ]

# Create 10 blank rows
M_2020_NHW[nrow(M_2020_NHW) + 1:11, ] <- NA

# Age is a character variable with intervals 0-1, 1-2 ,etc.. I just want the
# starting age, beginning with 0.
M_2020_NHW$x <- 0:110

# Create variables for year, sex, and race/ethnicity
M_2020_NHW$year <- 2020
M_2020_NHW$re <- "NHW"
M_2020_NHW$sex <- "M"

# Reorder the columns so x (age) is first and remove the character age variable.
M_2020_NHW <- M_2020_NHW[, c(10:12, 9, 8, 2:7)]

# Check class of all variables - all life table functions are numeric
sapply(M_2020_NHW, class)

# Kannisto coefficients
M_2020_NHW_85_99 <- M_2020_NHW[M_2020_NHW$x >= 85 & M_2020_NHW$x <=99, ]
coef_M_2020_NHW_85_99 <- glm(M_2020_NHW_85_99$mx ~ M_2020_NHW_85_99$x, 
                             family = binomial)[["coefficients"]]
coef_M_2020_NHW_85_99[1]  # Intercept
coef_M_2020_NHW_85_99[2]  # Slope

# Life table functions at ages 100-110
M_2020_NHW$mx[101:111] <- exp(coef_M_2020_NHW_85_99[1]+coef_M_2020_NHW_85_99[2]*M_2020_NHW$x[101:111])/(1+exp(coef_M_2020_NHW_85_99[1]+coef_M_2020_NHW_85_99[2]*M_2020_NHW$x[101:111]))
rm(M_2020_NHW_85_99)

M_2020_NHW$qx[101:110] <- M_2020_NHW$mx[101:110] / (1 + .5*M_2020_NHW$mx[101:110])
M_2020_NHW$qx[111] <- 1

M_2020_NHW$lx[101:111] <- (M_2020_NHW$lx[100:110]) * (1 - M_2020_NHW$qx[100:110])
for (x in 100:110) {
  M_2020_NHW$lx[101:111] <- (M_2020_NHW$lx[100:110]) * (1 - M_2020_NHW$qx[100:110])
}

M_2020_NHW$dx[101:111] <- M_2020_NHW$lx[101:111] * M_2020_NHW$qx[101:111]

M_2020_NHW$Lx[101:110] <- (M_2020_NHW$lx[101:110] + M_2020_NHW$lx[102:111]) / 2
M_2020_NHW$Lx[111] <- M_2020_NHW$dx[111] / M_2020_NHW$mx[111]

M_2020_NHW$Tx[111] <- M_2020_NHW$Lx[111]
for (x in 110:101) {
  M_2020_NHW$Tx[110:101] <- M_2020_NHW$Tx[111:102] + M_2020_NHW$Lx[110:101]
}

M_2020_NHW$ex[101:110] <- M_2020_NHW$Tx[101:110] / M_2020_NHW$lx[101:110]
M_2020_NHW$ex[111] <- 1/M_2020_NHW$mx[111]


# The LifeIneq commands require ax values
M_2020_NHW$ax <- NA
M_2020_NHW$ax[M_2020_NHW$x == 0] = 0.14
M_2020_NHW$ax[M_2020_NHW$x >=1 & M_2020_NHW$x <= 109] = 0.5
M_2020_NHW$ax[M_2020_NHW$x == 110] = M_2020_NHW$ex[M_2020_NHW$x == 110]

M_2020_NHW$edag <- ineq(age = M_2020_NHW$x, 
                        dx = M_2020_NHW$dx, 
                        lx = M_2020_NHW$lx, 
                        ex = M_2020_NHW$ex, 
                        ax = M_2020_NHW$ax, 
                        method = 'edag')


# Calculate threshold age

# Hx
M_2020_NHW$Hx[1] <- M_2020_NHW$qx[1]
for (x in 1:110) {
  M_2020_NHW$Hx[2:111] <- M_2020_NHW$qx[2:111] + M_2020_NHW$Hx[1:110]
}

# Threshold age, a-dagger, is the solution to the equation:
# e-dag(a) = exp(a)(1-H(a))
# where H is the cumulative hazard function.
# Source Bronnum-Hansen et al. (2021): https://bmjopen.bmj.com/content/11/6/e048192
M_2020_NHW$ex_1_Hx <- M_2020_NHW$ex * (1 - M_2020_NHW$Hx)

plot(M_2020_NHW$x, M_2020_NHW$ex_1_Hx, type = "l", col = "blue")
lines(M_2020_NHW$x, M_2020_NHW$edag, type = "l", col = "red")

# Approximate the point where the two functions intersect
# Source: https://stackoverflow.com/questions/52650467/how-to-estimate-x-value-from-y-value-input-after-approxfun-in-r
## with default value y0 = 0, it finds all roots of the interpolant
RootLinearInterpolant <- function (x, y, y0 = 0) {
  if (is.unsorted(x)) {
    ind <- order(x)
    x <- x[ind]; y <- y[ind]
  }
  z <- y - y0
  ## which piecewise linear segment crosses zero?
  k <- which(z[-1] * z[-length(z)] < 0)
  ## analytically root finding
  xk <- x[k] - z[k] * (x[k + 1] - x[k]) / (z[k + 1] - z[k])
  xk
}

x <- M_2020_NHW$x
y <- M_2020_NHW$edag
y0 <- M_2020_NHW$ex_1_Hx
Thresh_M_2020_NHW <- RootLinearInterpolant(x, y, y0)
Thresh_M_2020_NHW
abline(v = Thresh_M_2020_NHW, lty = 2)