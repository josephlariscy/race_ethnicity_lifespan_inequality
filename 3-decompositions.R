# Decomposition analysese


# Decomposition analyses

# I used the Andreev and Shkolnikov Excel spreadsheet to decompose differences
# in lifespan variability. I use the DemoDecomp() package in R.

# The input for the first decomposition will be mx columns, by sex and year.
# They must be in vector form.

mx_F_2019_API <- F_2019_API$mx
mx_F_2019_HIS <- F_2019_HIS$mx
mx_F_2019_IND <- F_2019_IND$mx
mx_F_2019_NHB <- F_2019_NHB$mx
mx_F_2019_NHW <- F_2019_NHW$mx

mx_M_2019_API <- M_2019_API$mx
mx_M_2019_HIS <- M_2019_HIS$mx
mx_M_2019_IND <- M_2019_IND$mx
mx_M_2019_NHB <- M_2019_NHB$mx
mx_M_2019_NHW <- M_2019_NHW$mx

mx_F_2020_API <- F_2020_API$mx
mx_F_2020_HIS <- F_2020_HIS$mx
mx_F_2020_IND <- F_2020_IND$mx
mx_F_2020_NHB <- F_2020_NHB$mx
mx_F_2020_NHW <- F_2020_NHW$mx

mx_M_2020_API <- M_2020_API$mx
mx_M_2020_HIS <- M_2020_HIS$mx
mx_M_2020_IND <- M_2020_IND$mx
mx_M_2020_NHB <- M_2020_NHB$mx
mx_M_2020_NHW <- M_2020_NHW$mx


install.packages("DemoDecomp")
library(DemoDecomp)
remotes::install_github("timriffe/DemoTools")
# DemoTools isn't on CRAN, I have to download from Tim Riffe's GitHub
library(DemoTools)

dims <- dim(mx_F_2019_NHW)

# Define function
#edag.fun <- function(mx) {
#  lt <- lt_single_mx(nMx = mx, age = 0:110)

#  edag <- ineq(age = lt$Age,
#               dx = lt$dx,
#               lx = lt$lx,
#               ex = lt$ex,
#               method = 'edag')
#  }

#edag.fun(mx_F_2019_NHW)

#contrib_F_NHB_NHW <- stepwise_replacement(func = edag.fun,
#                                pars1 = mx_F_2019_NHB,
#                                pars2 = mx_F_2019_NHW,
#                                symmetrical = TRUE,
#                                direction = "up")


# First step is to create a life table function that uses mortality rates as
# the input. I tried using the lt_single_mx() command, but it produced errors
# when I tried to enter that function into the stepwise_replacement() command.
# I copied code from a EDSD workshop on decomposition.

# Source: https://github.com/thiagocalm/EDSD_things/tree/93f0b6e884f46b4664fc9e75711c58a4276512a7/courses/decomposition/day4

edagger.frommx <- function(mx = mx, age, sex = NULL, ax = NULL){
  n <- c(diff(age))
  n <- c(n,n[length(n)])
  
  if (is.null(ax)) {
    ax <- 0.5 * n
    ax[length(ax)] <- if (mx[length(mx)] == 0) 0.5 else 1/mx[length(mx)]
    
    if(!is.null(sex)){
      if (n[2] == 4) {
        if (sex == 1) {
          if (mx[1] >= 0.107) {
            ax[1] <- 0.33
            ax[2] <- 1.352
          }
          else {
            ax[1] <- 0.045 + 2.684 * mx[1]
            ax[2] <- 1.651 - 2.816 * mx[1]
          }
        }
        if (sex == 2) {
          if (mx[1] >= 0.107) {
            ax[1] <- 0.35
            ax[2] <- 1.361
          }
          else {
            ax[1] <- 0.053 + 2.8 * mx[1]
            ax[2] <- 1.522 - 1.518 * mx[1]
          }
        }
      }
    }
  }
  
  qx          <- (n * mx)/(1 + (n - ax) * mx)
  qx          <- c(qx[-(length(qx))], 1)
  qx[qx > 1] <- 1
  
  px <- 1 - qx
  lx <- cumprod(c(1, px))
  dx <- -diff(lx)
  lxpn <- lx[-1]
  Lxpn <- n * lxpn + dx * ax
  Lx <- c(Lxpn[-length(Lxpn)], lxpn[length(lxpn)]/mx[length(mx)])
  Tx <- rev(cumsum(rev(Lx)))
  lx <- lx[1:length(age)]
  ex <- Tx/lx
  ex[is.na(ex)] <- 0
  ex[length(ex)] <- if (ex[length(ex)] == 0) 0 else ax[length(ex)]
  
  v        <- (ax*c(ex[-1L],0) + (1-ax)*ex)
  v[length(ex)] <- ex[length(ex)]
  v <- dx*v
  e.dagger <- rev(cumsum(rev(v)))/lx
  
  return(e.dagger[1])
}


# Decompositions: e-dagger differences among R/E groups in 2019

# Black and white females
contrib_F_NHB_NHW <- stepwise_replacement(func = edagger.frommx,
                                          pars1 = mx_F_2019_NHW,
                                          pars2 = mx_F_2019_NHB,
                                          symmetrical = TRUE,
                                          direction = "down",
                                          age = 0:110)
contrib_F_NHB_NHW
barplot(contrib_F_NHB_NHW, type = "l")

decomp_F_NHB_NHW <- cbind(age = seq(from = 0, to = 110, by = 1),
                          contrib_F_NHB_NHW, 
                          F_NHB_dx = F_2019_NHB$dx, F_NHB_Lx = F_2019_NHB$Lx,
                          F_NHW_dx = F_2019_NHW$dx, F_NHW_Lx = F_2019_NHB$Lx)

decomp_F_NHB_NHW <- data.frame(decomp_F_NHB_NHW)

# combine single-year ages into 0, 1-4, and then five-year age groups
decomp_F_NHB_NHW_5yr <- decomp_F_NHB_NHW |>
  mutate(
    age_group = case_when(
      age == 0 ~ "0",
      age >= 1 & age <= 4 ~ "1-4",
      TRUE ~ paste0(5 * floor(age / 5), "-", 5 * floor(age / 5) + 4),
    )
  )

decomp_F_NHB_NHW_5yr <- decomp_F_NHB_NHW_5yr |>
  summarise(
    contrib_F_NHB_NHW = sum(contrib_F_NHB_NHW),
    F_NHB_dx = sum(F_NHB_dx),
    F_NHB_Lx = sum(F_NHB_Lx),
    F_NHW_dx = sum(F_NHW_dx),
    F_NHW_Lx = sum(F_NHW_Lx),
    .by = age_group
  )

  # I was getting an error were the age groups were reordered as 0-1, 10-14,
  # 100-104, 105-109, 110-114. This was because I placed group_by(age_group)
  # before the summarise() command. The solution was to remove 
  # group_by(age_group) from before summarise() and place .by = age_group at the
  # end of summarise().

decomp_F_NHB_NHW_5yr <- decomp_F_NHB_NHW_5yr |>
  mutate(age_group = replace_values(age_group, "110-114" ~ "110"))

# Calculate mortality rates and then rate ratios from the age groups
decomp_F_NHB_NHW_5yr <- decomp_F_NHB_NHW_5yr |>
  mutate(F_NHB_mx = F_NHB_dx / F_NHB_Lx,
         F_NHW_mx = F_NHW_dx / F_NHW_Lx) |>
  mutate(F_NHB_NHW_ratio = F_NHB_mx / F_NHW_mx)
  
  # The mortality rate ratios make sense until the age groups 100-104, 105-109,
  # and 110+, the age groups that I extrapoliated with the Kannisto curve.

decomp_F_NHB_NHW_5yr <- data.frame(cbind(decomp_F_NHB_NHW_5yr, num = seq(1,24,1)))
 # I add row numbers because ggplot was reordering bars when I used age_group as
  # the x axis.

ggplot(decomp_F_NHB_NHW_5yr, aes(x = num, y = contrib_F_NHB_NHW)) + 
  geom_bar(stat = "identity")



contrib_F_API_NHW <- stepwise_replacement(func = edagger.frommx,
                                          pars1 = mx_F_2019_NHW,
                                          pars2 = mx_F_2019_API,
                                          symmetrical = TRUE,
                                          direction = "down",
                                          age = 0:110)
contrib_F_API_NHW
barplot(contrib_F_API_NHW, type = "l")
