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


# Define function
edagger.frommx <- function(mx = mx, age, sex = NULL, ax = NULL){
  n <- c(diff(age))
  n <- c(n, n[length(n)])
  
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
  
  qx <- (n * mx) / (1 + (n - ax) * mx)
  qx <- c(qx[-(length(qx))], 1)
  qx[qx > 1] <- 1
  
  px <- 1 - qx
  lx <- cumprod(c(1, px))
  dx <- -diff(lx)
  lxpn <- lx[-1]
  Lxpn <- n * lxpn + dx * ax
  Lx <- c(Lxpn[-length(Lxpn)], lxpn[length(lxpn)] / mx[length(mx)])
  Tx <- rev(cumsum(rev(Lx)))
  lx <- lx[1:length(age)]
  ex <- Tx / lx
  ex[is.na(ex)] <- 0
  ex[length(ex)] <- if (ex[length(ex)] == 0) 0 else ax[length(ex)]
  
  v <- (ax * c(ex[-1L], 0) + (1 - ax) * ex)
  v[length(ex)] <- ex[length(ex)]
  v <- dx * v
  e.dagger <- rev(cumsum(rev(v))) / lx
  
  return(e.dagger[1])
}


# Female decomposition: e-dagger differences among racial/ethnic groups in 2019----

# Black and white females----
contrib_F_NHB_NHW <- stepwise_replacement(func = edagger.frommx,
                                          pars1 = mx_F_2019_NHW,
                                          pars2 = mx_F_2019_NHB,
                                          symmetrical = FALSE,
                                          direction = "down",
                                          age = 0:110)
contrib_F_NHB_NHW
barplot(contrib_F_NHB_NHW, type = "l")

decomp_F_NHB_NHW <- cbind(age = seq(from = 0, to = 110, by = 1),
                          contrib_F_NHB_NHW, 
                          F_NHB_dx = F_2019_NHB$dx, F_NHB_Lx = F_2019_NHB$Lx,
                          F_NHW_dx = F_2019_NHW$dx, F_NHW_Lx = F_2019_NHW$Lx)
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
  summarise(contrib_F_NHB_NHW = sum(contrib_F_NHB_NHW),
            F_NHB_dx = sum(F_NHB_dx),
            F_NHB_Lx = sum(F_NHB_Lx),
            F_NHW_dx = sum(F_NHW_dx),
            F_NHW_Lx = sum(F_NHW_Lx),
            .by = age_group)

  # I was getting an error were the age groups were reordered as 0-1, 10-14,
  # 100-104, 105-109, 110-114. This was because I placed group_by(age_group)
  # before the summarise() command. The solution was to remove 
  # group_by(age_group) from before summarise() and place .by = age_group at the
  # end of summarise().

decomp_F_NHB_NHW_5yr <- decomp_F_NHB_NHW_5yr |>
  mutate(age_group = replace_values(age_group, "110-114" ~ "110"))

# Calculate mortality rates and rate ratios from the age groups
decomp_F_NHB_NHW_5yr <- decomp_F_NHB_NHW_5yr |>
  mutate(F_NHB_mx = F_NHB_dx / F_NHB_Lx,
         F_NHW_mx = F_NHW_dx / F_NHW_Lx) |>
  mutate(F_NHB_NHW_ratio = F_NHB_mx / F_NHW_mx)
  
  # The mortality rate ratios make sense until the age groups 100-104, 105-109,
  # and 110+, the age groups that I extrapolated with the Kannisto curve.

decomp_F_NHB_NHW_5yr <- data.frame(cbind(decomp_F_NHB_NHW_5yr, num = seq(1, 24, 1)))
 # I add row numbers because ggplot was reordering bars when I used age_group as
  # the x axis.

# Value labels for x-axis
age.lbl <- c("0", "1\u20134", "5\u20139", "10\u201314", 
             "15\u201319", "20\u201324", "25\u201329", "30\u201334",
             "35\u201339", "40\u201344", "45\u201349", "50\u201354", 
             "55\u201359", "60\u201364", "65\u201369", "70\u201374", 
             "75\u201379", "80\u201384", "85\u201389", "90\u201394",
             "95\u201399", "100\u2013104", "105\u2013109", "110+")
  # \u2013 makes an endash

# Bar chart of e-dagger decomposition
windows(width = 10, height = 6.5)
F_NHB_decomp <- ggplot(decomp_F_NHB_NHW_5yr, aes(x = num, y = contrib_F_NHB_NHW)) + 
  geom_bar(stat = "identity") +
  geom_hline(yintercept = 0) +
  scale_x_continuous(breaks = 1:24, labels = age.lbl) +
  xlab(expression(bold("Age group"))) +
  ylab(expression(bold("Age contribution to black-white diff. in lifespan inequality"))) +
  theme_bw() +
  theme(text = element_text(family = "serif"),
        axis.title = element_text(size = 14),
        axis.text.y = element_text(color = "black", size = 14),
        axis.text.x = element_text(color = "black", size = 14, angle = 45,
                                   vjust = 1, hjust = 1),
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank())
ggsave("C:/Users/jlariscy/Dropbox/RE disparities in e-dagger/analysis/race_ethnicity_lifespan_inequality/tables and figures/decomp figures/F_NHB_decomp.png")

# Line graph of five-year mortality rate ratios
windows(width = 10, height = 6.5)
ggplot(decomp_F_NHB_NHW_5yr, aes(x = num, y = F_NHB_NHW_ratio)) + 
  geom_line(color = "#500000", size = 1) +
  geom_hline(yintercept = 1) +
  xlab(expression(bold("Age"))) +
  ylab(expression(bold("Black-white mortality rate ratio"))) +
  scale_x_continuous(breaks = 1:24, labels = age.lbl) +
  theme_bw() +
  theme(text = element_text(family = "serif"),
        axis.title = element_text(size = 20),
        axis.text.y = element_text(color = "black", size = 20),
        axis.text.x = element_text(color = "black", size = 20, angle = 45,
                                   vjust = 1, hjust = 1),
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank())
ggsave("C:/Users/jlariscy/Dropbox/RE disparities in e-dagger/analysis/race_ethnicity_lifespan_inequality/tables and figures/decomp figures/F_NHB_NHW_ratio.png")



# Asian and white females
contrib_F_API_NHW <- stepwise_replacement(func = edagger.frommx,
                                          pars1 = mx_F_2019_NHW,
                                          pars2 = mx_F_2019_API,
                                          symmetrical = FALSE,
                                          direction = "down",
                                          age = 0:110)
contrib_F_API_NHW
barplot(contrib_F_API_NHW, type = "l")

decomp_F_API_NHW <- cbind(age = seq(from = 0, to = 110, by = 1),
                          contrib_F_API_NHW, 
                          F_API_dx = F_2019_API$dx, F_API_Lx = F_2019_API$Lx,
                          F_NHW_dx = F_2019_NHW$dx, F_NHW_Lx = F_2019_NHW$Lx)
decomp_F_API_NHW <- data.frame(decomp_F_API_NHW)

# combine single-year ages into 0, 1-4, and then five-year age groups
decomp_F_API_NHW_5yr <- decomp_F_API_NHW |>
  mutate(
    age_group = case_when(
      age == 0 ~ "0",
      age >= 1 & age <= 4 ~ "1-4",
      TRUE ~ paste0(5 * floor(age / 5), "-", 5 * floor(age / 5) + 4),
    )
  )

decomp_F_API_NHW_5yr <- decomp_F_API_NHW_5yr |>
  summarise(contrib_F_API_NHW = sum(contrib_F_API_NHW),
            F_API_dx = sum(F_API_dx),
            F_API_Lx = sum(F_API_Lx),
            F_NHW_dx = sum(F_NHW_dx),
            F_NHW_Lx = sum(F_NHW_Lx),
            .by = age_group)

decomp_F_API_NHW_5yr <- decomp_F_API_NHW_5yr |>
  mutate(age_group = replace_values(age_group, "110-114" ~ "110"))

# Calculate mortality rates and rate ratios from the age groups
decomp_F_API_NHW_5yr <- decomp_F_API_NHW_5yr |>
  mutate(F_API_mx = F_API_dx / F_API_Lx,
         F_NHW_mx = F_NHW_dx / F_NHW_Lx) |>
  mutate(F_API_NHW_ratio = F_API_mx / F_NHW_mx)


decomp_F_API_NHW_5yr <- data.frame(cbind(decomp_F_API_NHW_5yr, num = seq(1, 24, 1)))
  # I add row numbers because ggplot was reordering bars when I used age_group
  # as the x axis.

# Bar chart of decomposition
windows(width = 10, height = 6.5)
F_API_NHW_decomp <- ggplot(decomp_F_API_NHW_5yr, aes(x = num, y = contrib_F_API_NHW)) + 
  geom_bar(stat = "identity") +
  geom_hline(yintercept = 0) +
  scale_x_continuous(breaks = 1:24, labels = age.lbl) +
  xlab(expression(bold("Age group"))) +
  ylab(expression(bold("Age contribution to Asian-white diff. in lifespan inequality"))) +
  theme_bw() +
  theme(text = element_text(family = "serif"),
        axis.title = element_text(size = 14),
        axis.text.y = element_text(color = "black", size = 14),
        axis.text.x = element_text(color = "black", size = 14, angle = 45,
                                   vjust = 1, hjust = 1),
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank())
ggsave("C:/Users/jlariscy/Dropbox/RE disparities in e-dagger/analysis/race_ethnicity_lifespan_inequality/tables and figures/decomp figures/F_API_NHW_decomp.png")

# Rate ratios in five-year groups
windows(width = 10, height = 6.5)
F_API_NHW_ratio <- ggplot(decomp_F_API_NHW_5yr, aes(x = num, y = F_API_NHW_ratio)) + 
  geom_line(color = "#500000", size = 1) +
  geom_hline(yintercept = 1) +
  xlab(expression(bold("Age"))) +
  ylab(expression(bold("Asian-white mortality rate ratio"))) +
  scale_x_continuous(breaks = 1:24, labels = age.lbl) +
  theme_bw() +
  theme(text = element_text(family = "serif"),
        axis.title = element_text(size = 20),
        axis.text.y = element_text(color = "black", size = 20),
        axis.text.x = element_text(color = "black", size = 20, angle = 45,
                                   vjust = 1, hjust = 1),
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank())
ggsave("C:/Users/jlariscy/Dropbox/RE disparities in e-dagger/analysis/race_ethnicity_lifespan_inequality/tables and figures/decomp figures/F_API_NHW_ratio.png")


# Indian and white females
contrib_F_IND_NHW <- stepwise_replacement(func = edagger.frommx,
                                          pars1 = mx_F_2019_NHW,
                                          pars2 = mx_F_2019_IND,
                                          symmetrical = FALSE,
                                          direction = "down",
                                          age = 0:110)
contrib_F_IND_NHW
barplot(contrib_F_IND_NHW)

decomp_F_IND_NHW <- cbind(age = seq(from = 0, to = 110, by = 1),
                          contrib_F_IND_NHW, 
                          F_IND_dx = F_2019_IND$dx, F_IND_Lx = F_2019_IND$Lx,
                          F_NHW_dx = F_2019_NHW$dx, F_NHW_Lx = F_2019_NHW$Lx)
decomp_F_IND_NHW <- data.frame(decomp_F_IND_NHW)

# combine single-year ages into 0, 1-4, and then five-year age groups
decomp_F_IND_NHW_5yr <- decomp_F_IND_NHW |>
  mutate(
    age_group = case_when(
      age == 0 ~ "0",
      age >= 1 & age <= 4 ~ "1-4",
      TRUE ~ paste0(5 * floor(age / 5), "-", 5 * floor(age / 5) + 4),
    )
  )

decomp_F_IND_NHW_5yr <- decomp_F_IND_NHW_5yr |>
  summarise(contrib_F_IND_NHW = sum(contrib_F_IND_NHW),
            F_IND_dx = sum(F_IND_dx),
            F_IND_Lx = sum(F_IND_Lx),
            F_NHW_dx = sum(F_NHW_dx),
            F_NHW_Lx = sum(F_NHW_Lx),
            .by = age_group)

decomp_F_IND_NHW_5yr <- decomp_F_IND_NHW_5yr |>
  mutate(age_group = replace_values(age_group, "110-114" ~ "110"))

# Calculate mortality rates and rate ratios from the age groups
decomp_F_IND_NHW_5yr <- decomp_F_IND_NHW_5yr |>
  mutate(F_IND_mx = F_IND_dx / F_IND_Lx,
         F_NHW_mx = F_NHW_dx / F_NHW_Lx) |>
  mutate(F_IND_NHW_ratio = F_IND_mx / F_NHW_mx)


decomp_F_IND_NHW_5yr <- data.frame(cbind(decomp_F_IND_NHW_5yr, num = seq(1, 24, 1)))
  # I add row numbers because ggplot was reordering bars when I used age_group
  # as the x axis.

# Bar chart of decomposition
windows(width = 10, height = 6.5)
F_IND_NHW_decomp <- ggplot(decomp_F_IND_NHW_5yr, aes(x = num, y = contrib_F_IND_NHW)) + 
  geom_bar(stat = "identity") +
  geom_hline(yintercept = 0) +
  scale_x_continuous(breaks = 1:24, labels = age.lbl) +
  xlab(expression(bold("Age group"))) +
  ylab(expression(bold("Age contribution to AI/AN-white diff. in lifespan inequality"))) +
  theme_bw() +
  theme(text = element_text(family = "serif"),
        axis.title = element_text(size = 14),
        axis.text.y = element_text(color = "black", size = 14),
        axis.text.x = element_text(color = "black", size = 14, angle = 45,
                                   vjust = 1, hjust = 1),
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank())
ggsave("C:/Users/jlariscy/Dropbox/RE disparities in e-dagger/analysis/race_ethnicity_lifespan_inequality/tables and figures/decomp figures/F_IND_NHW_decomp.png")

# Rate ratios in five-year groups
windows(width = 10, height = 6.5)
F_IND_NHW_ratio <- ggplot(decomp_F_IND_NHW_5yr, aes(x = num, y = F_IND_NHW_ratio)) + 
  geom_line(color = "#500000", size = 1) +
  geom_hline(yintercept = 1) +
  xlab(expression(bold("Age"))) +
  ylab(expression(bold("AI/AN-white mortality rate ratio"))) +
  scale_x_continuous(breaks = 1:24, labels = age.lbl) +
  theme_bw() +
  theme(text = element_text(family = "serif"),
        axis.title = element_text(size = 20),
        axis.text.y = element_text(color = "black", size = 20),
        axis.text.x = element_text(color = "black", size = 20, angle = 45,
                                   vjust = 1, hjust = 1),
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank())
ggsave("C:/Users/jlariscy/Dropbox/RE disparities in e-dagger/analysis/race_ethnicity_lifespan_inequality/tables and figures/decomp figures/F_IND_NHW_ratio.png")


# Hispanic and white females
contrib_F_HIS_NHW <- stepwise_replacement(func = edagger.frommx,
                                          pars1 = mx_F_2019_NHW,
                                          pars2 = mx_F_2019_HIS,
                                          symmetrical = FALSE,
                                          direction = "down",
                                          age = 0:110)
contrib_F_HIS_NHW
barplot(contrib_F_HIS_NHW)

decomp_F_HIS_NHW <- cbind(age = seq(from = 0, to = 110, by = 1),
                          contrib_F_HIS_NHW, 
                          F_HIS_dx = F_2019_HIS$dx, F_HIS_Lx = F_2019_HIS$Lx,
                          F_NHW_dx = F_2019_NHW$dx, F_NHW_Lx = F_2019_NHW$Lx)
decomp_F_HIS_NHW <- data.frame(decomp_F_HIS_NHW)

# combine single-year ages into 0, 1-4, and then five-year age groups
decomp_F_HIS_NHW_5yr <- decomp_F_HIS_NHW |>
  mutate(
    age_group = case_when(
      age == 0 ~ "0",
      age >= 1 & age <= 4 ~ "1-4",
      TRUE ~ paste0(5 * floor(age / 5), "-", 5 * floor(age / 5) + 4),
    )
  )

decomp_F_HIS_NHW_5yr <- decomp_F_HIS_NHW_5yr |>
  summarise(contrib_F_HIS_NHW = sum(contrib_F_HIS_NHW),
            F_HIS_dx = sum(F_HIS_dx),
            F_HIS_Lx = sum(F_HIS_Lx),
            F_NHW_dx = sum(F_NHW_dx),
            F_NHW_Lx = sum(F_NHW_Lx),
            .by = age_group)

decomp_F_HIS_NHW_5yr <- decomp_F_HIS_NHW_5yr |>
  mutate(age_group = replace_values(age_group, "110-114" ~ "110"))

# Calculate mortality rates and rate ratios from the age groups
decomp_F_HIS_NHW_5yr <- decomp_F_HIS_NHW_5yr |>
  mutate(F_HIS_mx = F_HIS_dx / F_HIS_Lx,
         F_NHW_mx = F_NHW_dx / F_NHW_Lx) |>
  mutate(F_HIS_NHW_ratio = F_HIS_mx / F_NHW_mx)


decomp_F_HIS_NHW_5yr <- data.frame(cbind(decomp_F_HIS_NHW_5yr, num = seq(1, 24, 1)))
# I add row numbers because ggplot was reordering bars when I used age_group
# as the x axis.

# Bar chart of decomposition
windows(width = 10, height = 6.5)
F_HIS_NHW_decomp <- ggplot(decomp_F_HIS_NHW_5yr, aes(x = num, y = contrib_F_HIS_NHW)) + 
  geom_bar(stat = "identity") +
  geom_hline(yintercept = 0) +
  scale_x_continuous(breaks = 1:24, labels = age.lbl) +
  xlab(expression(bold("Age group"))) +
  ylab(expression(bold("Age contribution to Hispanic-white diff. in lifespan inequality"))) +
  theme_bw() +
  theme(text = element_text(family = "serif"),
        axis.title = element_text(size = 14),
        axis.text.y = element_text(color = "black", size = 14),
        axis.text.x = element_text(color = "black", size = 14, angle = 45,
                                   vjust = 1, hjust = 1),
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank())
ggsave("C:/Users/jlariscy/Dropbox/RE disparities in e-dagger/analysis/race_ethnicity_lifespan_inequality/tables and figures/decomp figures/F_HIS_NHW_decomp.png")

# Rate ratios in five-year groups
windows(width = 10, height = 6.5)
F_HIS_NHW_ratio <- ggplot(decomp_F_HIS_NHW_5yr, aes(x = num, y = F_HIS_NHW_ratio)) + 
  geom_line(color = "#500000", size = 1) +
  geom_hline(yintercept = 1) +
  xlab(expression(bold("Age"))) +
  ylab(expression(bold("Hispanic-white mortality rate ratio"))) +
  scale_x_continuous(breaks = 1:24, labels = age.lbl) +
  theme_bw() +
  theme(text = element_text(family = "serif"),
        axis.title = element_text(size = 20),
        axis.text.y = element_text(color = "black", size = 20),
        axis.text.x = element_text(color = "black", size = 20, angle = 45,
                                   vjust = 1, hjust = 1),
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank())
ggsave("C:/Users/jlariscy/Dropbox/RE disparities in e-dagger/analysis/race_ethnicity_lifespan_inequality/tables and figures/decomp figures/F_HIS_NHW_ratio.png")



# Male decomposition: e-dagger differences among racial/ethnic groups in 2019----

# Black and white males----
contrib_M_NHB_NHW <- stepwise_replacement(func = edagger.frommx,
                                          pars1 = mx_M_2019_NHW,
                                          pars2 = mx_M_2019_NHB,
                                          symmetrical = FALSE,
                                          direction = "down",
                                          age = 0:110)
contrib_M_NHB_NHW
barplot(contrib_M_NHB_NHW, type = "l")

decomp_M_NHB_NHW <- cbind(age = seq(from = 0, to = 110, by = 1),
                          contrib_M_NHB_NHW, 
                          M_NHB_dx = M_2019_NHB$dx, M_NHB_Lx = M_2019_NHB$Lx,
                          M_NHW_dx = M_2019_NHW$dx, M_NHW_Lx = M_2019_NHW$Lx)
decomp_M_NHB_NHW <- data.frame(decomp_M_NHB_NHW)

# combine single-year ages into 0, 1-4, and then five-year age groups
decomp_M_NHB_NHW_5yr <- decomp_M_NHB_NHW |>
  mutate(
    age_group = case_when(
      age == 0 ~ "0",
      age >= 1 & age <= 4 ~ "1-4",
      TRUE ~ paste0(5 * floor(age / 5), "-", 5 * floor(age / 5) + 4),
    )
  )

decomp_M_NHB_NHW_5yr <- decomp_M_NHB_NHW_5yr |>
  summarise(contrib_M_NHB_NHW = sum(contrib_M_NHB_NHW),
            M_NHB_dx = sum(M_NHB_dx),
            M_NHB_Lx = sum(M_NHB_Lx),
            M_NHW_dx = sum(M_NHW_dx),
            M_NHW_Lx = sum(M_NHW_Lx),
            .by = age_group)

# I was getting an error were the age groups were reordered as 0-1, 10-14,
# 100-104, 105-109, 110-114. This was because I placed group_by(age_group)
# before the summarise() command. The solution was to remove 
# group_by(age_group) from before summarise() and place .by = age_group at the
# end of summarise().

decomp_M_NHB_NHW_5yr <- decomp_M_NHB_NHW_5yr |>
  mutate(age_group = replace_values(age_group, "110-114" ~ "110"))

# Calculate mortality rates and rate ratios from the age groups
decomp_M_NHB_NHW_5yr <- decomp_M_NHB_NHW_5yr |>
  mutate(M_NHB_mx = M_NHB_dx / M_NHB_Lx,
         M_NHW_mx = M_NHW_dx / M_NHW_Lx) |>
  mutate(M_NHB_NHW_ratio = M_NHB_mx / M_NHW_mx)

# The mortality rate ratios make sense until the age groups 100-104, 105-109,
# and 110+, the age groups that I extrapolated with the Kannisto curve.

decomp_M_NHB_NHW_5yr <- data.frame(cbind(decomp_M_NHB_NHW_5yr, num = seq(1, 24, 1)))
# I add row numbers because ggplot was reordering bars when I used age_group as
# the x axis.

# Value labels for x-axis
age.lbl <- c("0", "1\u20134", "5\u20139", "10\u201314", 
             "15\u201319", "20\u201324", "25\u201329", "30\u201334",
             "35\u201339", "40\u201344", "45\u201349", "50\u201354", 
             "55\u201359", "60\u201364", "65\u201369", "70\u201374", 
             "75\u201379", "80\u201384", "85\u201389", "90\u201394",
             "95\u201399", "100\u2013104", "105\u2013109", "110+")
# \u2013 makes an endash

# Bar chart of e-dagger decomposition
windows(width = 10, height = 6.5)
M_BW_decomp <- ggplot(decomp_M_NHB_NHW_5yr, aes(x = num, y = contrib_M_NHB_NHW)) + 
  geom_bar(stat = "identity") +
  geom_hline(yintercept = 0) +
  scale_x_continuous(breaks = 1:24, labels = age.lbl) +
  xlab(expression(bold("Age group"))) +
  ylab(expression(bold("Age contribution to black-white diff. in lifespan inequality"))) +
  theme_bw() +
  theme(text = element_text(family = "serif"),
        axis.title = element_text(size = 14),
        axis.text.y = element_text(color = "black", size = 14),
        axis.text.x = element_text(color = "black", size = 14, angle = 45,
                                   vjust = 1, hjust = 1),
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank())
ggsave("C:/Users/jlariscy/Dropbox/RE disparities in e-dagger/analysis/race_ethnicity_lifespan_inequality/tables and figures/decomp figures/M_NHB_NHW_decomp.png")

# Line graph of five-year mortality rate ratios
windows(width = 10, height = 6.5)
ggplot(decomp_M_NHB_NHW_5yr, aes(x = num, y = M_NHB_NHW_ratio)) + 
  geom_line(color = "#500000", size = 1) +
  geom_hline(yintercept = 1) +
  xlab(expression(bold("Age"))) +
  ylab(expression(bold("Black-white mortality rate ratio"))) +
  scale_x_continuous(breaks = 1:24, labels = age.lbl) +
  theme_bw() +
  theme(text = element_text(family = "serif"),
        axis.title = element_text(size = 20),
        axis.text.y = element_text(color = "black", size = 20),
        axis.text.x = element_text(color = "black", size = 20, angle = 45,
                                   vjust = 1, hjust = 1),
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank())
ggsave("C:/Users/jlariscy/Dropbox/RE disparities in e-dagger/analysis/race_ethnicity_lifespan_inequality/tables and figures/decomp figures/M_NHB_NHW_ratio.png")



# Asian and white males
contrib_M_API_NHW <- stepwise_replacement(func = edagger.frommx,
                                          pars1 = mx_M_2019_NHW,
                                          pars2 = mx_M_2019_API,
                                          symmetrical = FALSE,
                                          direction = "down",
                                          age = 0:110)
contrib_M_API_NHW
barplot(contrib_M_API_NHW, type = "l")

decomp_M_API_NHW <- cbind(age = seq(from = 0, to = 110, by = 1),
                          contrib_M_API_NHW, 
                          M_API_dx = M_2019_API$dx, M_API_Lx = M_2019_API$Lx,
                          M_NHW_dx = M_2019_NHW$dx, M_NHW_Lx = M_2019_NHW$Lx)
decomp_M_API_NHW <- data.frame(decomp_M_API_NHW)

# combine single-year ages into 0, 1-4, and then five-year age groups
decomp_M_API_NHW_5yr <- decomp_M_API_NHW |>
  mutate(
    age_group = case_when(
      age == 0 ~ "0",
      age >= 1 & age <= 4 ~ "1-4",
      TRUE ~ paste0(5 * floor(age / 5), "-", 5 * floor(age / 5) + 4),
    )
  )

decomp_M_API_NHW_5yr <- decomp_M_API_NHW_5yr |>
  summarise(contrib_M_API_NHW = sum(contrib_M_API_NHW),
            M_API_dx = sum(M_API_dx),
            M_API_Lx = sum(M_API_Lx),
            M_NHW_dx = sum(M_NHW_dx),
            M_NHW_Lx = sum(M_NHW_Lx),
            .by = age_group)

decomp_M_API_NHW_5yr <- decomp_M_API_NHW_5yr |>
  mutate(age_group = replace_values(age_group, "110-114" ~ "110"))

# Calculate mortality rates and rate ratios from the age groups
decomp_M_API_NHW_5yr <- decomp_M_API_NHW_5yr |>
  mutate(M_API_mx = M_API_dx / M_API_Lx,
         M_NHW_mx = M_NHW_dx / M_NHW_Lx) |>
  mutate(M_API_NHW_ratio = M_API_mx / M_NHW_mx)


decomp_M_API_NHW_5yr <- data.frame(cbind(decomp_M_API_NHW_5yr, num = seq(1, 24, 1)))
# I add row numbers because ggplot was reordering bars when I used age_group
# as the x axis.

# Bar chart of decomposition
windows(width = 10, height = 6.5)
M_API_NHW_decomp <- ggplot(decomp_M_API_NHW_5yr, aes(x = num, y = contrib_M_API_NHW)) + 
  geom_bar(stat = "identity") +
  geom_hline(yintercept = 0) +
  scale_x_continuous(breaks = 1:24, labels = age.lbl) +
  xlab(expression(bold("Age group"))) +
  ylab(expression(bold("Age contribution to Asian-white diff. in lifespan inequality"))) +
  theme_bw() +
  theme(text = element_text(family = "serif"),
        axis.title = element_text(size = 14),
        axis.text.y = element_text(color = "black", size = 14),
        axis.text.x = element_text(color = "black", size = 14, angle = 45,
                                   vjust = 1, hjust = 1),
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank())
ggsave("C:/Users/jlariscy/Dropbox/RE disparities in e-dagger/analysis/race_ethnicity_lifespan_inequality/tables and figures/decomp figures/M_API_NHW_decomp.png")

# Rate ratios in five-year groups
windows(width = 10, height = 6.5)
M_API_NHW_ratio <- ggplot(decomp_M_API_NHW_5yr, aes(x = num, y = M_API_NHW_ratio)) + 
  geom_line(color = "#500000", size = 1) +
  geom_hline(yintercept = 1) +
  xlab(expression(bold("Age"))) +
  ylab(expression(bold("Asian-white mortality rate ratio"))) +
  scale_x_continuous(breaks = 1:24, labels = age.lbl) +
  theme_bw() +
  theme(text = element_text(family = "serif"),
        axis.title = element_text(size = 20),
        axis.text.y = element_text(color = "black", size = 20),
        axis.text.x = element_text(color = "black", size = 20, angle = 45,
                                   vjust = 1, hjust = 1),
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank())
ggsave("C:/Users/jlariscy/Dropbox/RE disparities in e-dagger/analysis/race_ethnicity_lifespan_inequality/tables and figures/decomp figures/M_API_NHW_ratio.png")


# Indian and white females
contrib_M_IND_NHW <- stepwise_replacement(func = edagger.frommx,
                                          pars1 = mx_M_2019_NHW,
                                          pars2 = mx_M_2019_IND,
                                          symmetrical = FALSE,
                                          direction = "down",
                                          age = 0:110)
contrib_M_IND_NHW
barplot(contrib_M_IND_NHW)

decomp_M_IND_NHW <- cbind(age = seq(from = 0, to = 110, by = 1),
                          contrib_M_IND_NHW, 
                          M_IND_dx = M_2019_IND$dx, M_IND_Lx = M_2019_IND$Lx,
                          M_NHW_dx = M_2019_NHW$dx, M_NHW_Lx = M_2019_NHW$Lx)
decomp_M_IND_NHW <- data.frame(decomp_M_IND_NHW)

# combine single-year ages into 0, 1-4, and then five-year age groups
decomp_M_IND_NHW_5yr <- decomp_M_IND_NHW |>
  mutate(
    age_group = case_when(
      age == 0 ~ "0",
      age >= 1 & age <= 4 ~ "1-4",
      TRUE ~ paste0(5 * floor(age / 5), "-", 5 * floor(age / 5) + 4),
    )
  )

decomp_M_IND_NHW_5yr <- decomp_M_IND_NHW_5yr |>
  summarise(contrib_M_IND_NHW = sum(contrib_M_IND_NHW),
            M_IND_dx = sum(M_IND_dx),
            M_IND_Lx = sum(M_IND_Lx),
            M_NHW_dx = sum(M_NHW_dx),
            M_NHW_Lx = sum(M_NHW_Lx),
            .by = age_group)

decomp_M_IND_NHW_5yr <- decomp_M_IND_NHW_5yr |>
  mutate(age_group = replace_values(age_group, "110-114" ~ "110"))

# Calculate mortality rates and rate ratios from the age groups
decomp_M_IND_NHW_5yr <- decomp_M_IND_NHW_5yr |>
  mutate(M_IND_mx = M_IND_dx / M_IND_Lx,
         M_NHW_mx = M_NHW_dx / M_NHW_Lx) |>
  mutate(M_IND_NHW_ratio = M_IND_mx / M_NHW_mx)


decomp_M_IND_NHW_5yr <- data.frame(cbind(decomp_M_IND_NHW_5yr, num = seq(1, 24, 1)))
# I add row numbers because ggplot was reordering bars when I used age_group
# as the x axis.

# Bar chart of decomposition
windows(width = 10, height = 6.5)
M_IND_NHW_decomp <- ggplot(decomp_M_IND_NHW_5yr, aes(x = num, y = contrib_M_IND_NHW)) + 
  geom_bar(stat = "identity") +
  geom_hline(yintercept = 0) +
  scale_x_continuous(breaks = 1:24, labels = age.lbl) +
  xlab(expression(bold("Age group"))) +
  ylab(expression(bold("Age contribution to AI/AN-white diff. in lifespan inequality"))) +
  theme_bw() +
  theme(text = element_text(family = "serif"),
        axis.title = element_text(size = 14),
        axis.text.y = element_text(color = "black", size = 14),
        axis.text.x = element_text(color = "black", size = 14, angle = 45,
                                   vjust = 1, hjust = 1),
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank())
ggsave("C:/Users/jlariscy/Dropbox/RE disparities in e-dagger/analysis/race_ethnicity_lifespan_inequality/tables and figures/decomp figures/M_IND_NHW_decomp.png")

# Rate ratios in five-year groups
windows(width = 10, height = 6.5)
M_IND_NHW_ratio <- ggplot(decomp_M_IND_NHW_5yr, aes(x = num, y = M_IND_NHW_ratio)) + 
  geom_line(color = "#500000", size = 1) +
  geom_hline(yintercept = 1) +
  xlab(expression(bold("Age"))) +
  ylab(expression(bold("AI/AN-white mortality rate ratio"))) +
  scale_x_continuous(breaks = 1:24, labels = age.lbl) +
  theme_bw() +
  theme(text = element_text(family = "serif"),
        axis.title = element_text(size = 20),
        axis.text.y = element_text(color = "black", size = 20),
        axis.text.x = element_text(color = "black", size = 20, angle = 45,
                                   vjust = 1, hjust = 1),
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank())
ggsave("C:/Users/jlariscy/Dropbox/RE disparities in e-dagger/analysis/race_ethnicity_lifespan_inequality/tables and figures/decomp figures/M_IND_NHW_ratio.png")


# Hispanic and white females
contrib_M_HIS_NHW <- stepwise_replacement(func = edagger.frommx,
                                          pars1 = mx_M_2019_NHW,
                                          pars2 = mx_M_2019_HIS,
                                          symmetrical = FALSE,
                                          direction = "down",
                                          age = 0:110)
contrib_M_HIS_NHW
barplot(contrib_M_HIS_NHW)

decomp_M_HIS_NHW <- cbind(age = seq(from = 0, to = 110, by = 1),
                          contrib_M_HIS_NHW, 
                          M_HIS_dx = M_2019_HIS$dx, M_HIS_Lx = M_2019_HIS$Lx,
                          M_NHW_dx = M_2019_NHW$dx, M_NHW_Lx = M_2019_NHW$Lx)
decomp_M_HIS_NHW <- data.frame(decomp_M_HIS_NHW)

# combine single-year ages into 0, 1-4, and then five-year age groups
decomp_M_HIS_NHW_5yr <- decomp_M_HIS_NHW |>
  mutate(
    age_group = case_when(
      age == 0 ~ "0",
      age >= 1 & age <= 4 ~ "1-4",
      TRUE ~ paste0(5 * floor(age / 5), "-", 5 * floor(age / 5) + 4),
    )
  )

decomp_M_HIS_NHW_5yr <- decomp_M_HIS_NHW_5yr |>
  summarise(contrib_M_HIS_NHW = sum(contrib_M_HIS_NHW),
            M_HIS_dx = sum(M_HIS_dx),
            M_HIS_Lx = sum(M_HIS_Lx),
            M_NHW_dx = sum(M_NHW_dx),
            M_NHW_Lx = sum(M_NHW_Lx),
            .by = age_group)

decomp_M_HIS_NHW_5yr <- decomp_M_HIS_NHW_5yr |>
  mutate(age_group = replace_values(age_group, "110-114" ~ "110"))

# Calculate mortality rates and rate ratios from the age groups
decomp_M_HIS_NHW_5yr <- decomp_M_HIS_NHW_5yr |>
  mutate(M_HIS_mx = M_HIS_dx / M_HIS_Lx,
         M_NHW_mx = M_NHW_dx / M_NHW_Lx) |>
  mutate(M_HIS_NHW_ratio = M_HIS_mx / M_NHW_mx)


decomp_M_HIS_NHW_5yr <- data.frame(cbind(decomp_M_HIS_NHW_5yr, num = seq(1, 24, 1)))
# I add row numbers because ggplot was reordering bars when I used age_group
# as the x axis.

# Bar chart of decomposition
windows(width = 10, height = 6.5)
M_HIS_NHW_decomp <- ggplot(decomp_M_HIS_NHW_5yr, aes(x = num, y = contrib_M_HIS_NHW)) + 
  geom_bar(stat = "identity") +
  geom_hline(yintercept = 0) +
  scale_x_continuous(breaks = 1:24, labels = age.lbl) +
  xlab(expression(bold("Age group"))) +
  ylab(expression(bold("Age contribution to Hispanic-white diff. in lifespan inequality"))) +
  theme_bw() +
  theme(text = element_text(family = "serif"),
        axis.title = element_text(size = 14),
        axis.text.y = element_text(color = "black", size = 14),
        axis.text.x = element_text(color = "black", size = 14, angle = 45,
                                   vjust = 1, hjust = 1),
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank())
ggsave("C:/Users/jlariscy/Dropbox/RE disparities in e-dagger/analysis/race_ethnicity_lifespan_inequality/tables and figures/decomp figures/M_HIS_NHW_decomp.png")

# Rate ratios in five-year groups
windows(width = 10, height = 6.5)
M_HIS_NHW_ratio <- ggplot(decomp_M_HIS_NHW_5yr, aes(x = num, y = M_HIS_NHW_ratio)) + 
  geom_line(color = "#500000", size = 1) +
  geom_hline(yintercept = 1) +
  xlab(expression(bold("Age"))) +
  ylab(expression(bold("Hispanic-white mortality rate ratio"))) +
  scale_x_continuous(breaks = 1:24, labels = age.lbl) +
  theme_bw() +
  theme(text = element_text(family = "serif"),
        axis.title = element_text(size = 20),
        axis.text.y = element_text(color = "black", size = 20),
        axis.text.x = element_text(color = "black", size = 20, angle = 45,
                                   vjust = 1, hjust = 1),
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank())
ggsave("C:/Users/jlariscy/Dropbox/RE disparities in e-dagger/analysis/race_ethnicity_lifespan_inequality/tables and figures/decomp figures/M_HIS_NHW_ratio.png")

# Combined chart: Hispanic-white
#coeff <- 1
ggplot(decomp_M_HIS_NHW_5yr, aes(x = num)) +
  geom_col(aes(y = contrib_M_HIS_NHW)) +
  geom_line(aes( y = M_HIS_NHW_ratio - 1)) +
  geom_hline(yintercept = 0) +
  scale_y_continuous(
    name = "Age contribution to Hispanic-white 
diff. in lifespan inequality (bars)",
    sec.axis = sec_axis(~. + 1, name = "Hispanic-white mortality rate ratio (line)")
  )



# Combined chart: Hispanic-white

# This worked, but I'd like to further customize the secondary y-axis
ggplot(decomp_F_HIS_NHW_5yr, aes(x = num)) +
  geom_col(aes(y = contrib_F_HIS_NHW)) +
  geom_line(aes(y = F_HIS_NHW_ratio - 1)) +
  geom_hline(yintercept = 0) +
  scale_y_continuous(
    name = "Age contribution to Hispanic-white 
diff. in lifespan inequality (bars)",
    sec.axis = sec_axis(~. + 1,
                        name = "Hispanic-white mortality rate ratio (line)")
  )


# Improving secondary y-axis - this works but I want to align
# the decomp value of 0 with the rate ratio value of 1
primary_min <- -0.4
primary_max <- 0.5
secondary_min <- 0.2
secondary_max <- 4.5
slope <- (secondary_max - secondary_min) / (primary_max - primary_min)
c <- secondary_min - (slope * primary_min)

ggplot(decomp_F_HIS_NHW_5yr, aes(x = num)) +
  geom_col(aes(y = contrib_F_HIS_NHW)) +
  geom_line(aes(y = (F_HIS_NHW_ratio - c) / slope)) +
  geom_hline(yintercept = 0) +
  scale_y_continuous(name = "Age group contribution to diff.
in lifespan inequality (bars)",
                     limits = c(primary_min, primary_max),
                     sec.axis = sec_axis(~ . * slope + c, name = "Mortality rate ratio (line)")) +
  theme_bw()



# Figure for groups with e-dagger ADVANTAGE
primary_min <- -0.4
primary_max <- 0.4
secondary_min <- 0.2
secondary_max <- 1.8
slope <- ((secondary_max - secondary_min) / (primary_max - primary_min))


# Hispanic-NHW women
ggplot(decomp_F_HIS_NHW_5yr, aes(x = num)) +
  geom_col(aes(y = contrib_F_HIS_NHW)) +
  geom_line(aes(y = (F_HIS_NHW_ratio - 1) / slope), 
            color = "#500000") +
  geom_hline(yintercept = 0) +
  scale_y_continuous(name = "Age group contribution to diff.
in lifespan inequality (bars)",
                     limits = c(primary_min, primary_max),
                     sec.axis = sec_axis(~ . * slope + 1, name = "Mortality rate ratio (line)")) +
  scale_x_continuous(breaks = 1:24, labels = age.lbl) +
  xlab(expression(bold("Age group"))) +
  theme_bw() +
  theme(text = element_text(family = "serif"),
        axis.title = element_text(size = 12),
        axis.text.y = element_text(color = "black", size = 12),
        axis.text.x = element_text(color = "black", size = 12, angle = 45,
                                   vjust = 1, hjust = 1),
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank())


# Asian-NHW women
ggplot(decomp_F_API_NHW_5yr, aes(x = num)) +
  geom_col(aes(y = contrib_F_API_NHW)) +
  geom_line(aes(y = (F_API_NHW_ratio - 1) / slope), 
            color = "#500000") +
  geom_hline(yintercept = 0) +
  scale_y_continuous(name = "Age group contribution to diff.
in lifespan inequality (bars)",
                     limits = c(primary_min, primary_max),
                     sec.axis = sec_axis(~ . * slope + 1, name = "Mortality rate ratio (line)")) +
  scale_x_continuous(breaks = 1:24, labels = age.lbl) +
  xlab(expression(bold("Age group"))) +
  theme_bw() +
  theme(text = element_text(family = "serif"),
        axis.title = element_text(size = 12),
        axis.text.y = element_text(color = "black", size = 12),
        axis.text.x = element_text(color = "black", size = 12, angle = 45,
                                   vjust = 1, hjust = 1),
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank())


# Hispanic-NHW men
ggplot(decomp_M_HIS_NHW_5yr, aes(x = num)) +
  geom_col(aes(y = contrib_M_HIS_NHW)) +
  geom_line(aes(y = (M_HIS_NHW_ratio - 1) / slope), 
            color = "#500000") +
  geom_hline(yintercept = 0) +
  scale_y_continuous(name = "Age group contribution to diff.
in lifespan inequality (bars)",
                     limits = c(primary_min, primary_max),
                     sec.axis = sec_axis(~ . * slope + 1, name = "Mortality rate ratio (line)")) +
  scale_x_continuous(breaks = 1:24, labels = age.lbl) +
  xlab(expression(bold("Age group"))) +
  theme_bw() +
  theme(text = element_text(family = "serif"),
        axis.title = element_text(size = 12),
        axis.text.y = element_text(color = "black", size = 12),
        axis.text.x = element_text(color = "black", size = 12, angle = 45,
                                   vjust = 1, hjust = 1),
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank())


# Asian-NHW men
ggplot(decomp_M_API_NHW_5yr, aes(x = num)) +
  geom_col(aes(y = contrib_M_API_NHW)) +
  geom_line(aes(y = (M_API_NHW_ratio - 1) / slope), 
            color = "#500000") +
  geom_hline(yintercept = 0) +
  scale_y_continuous(name = "Age group contribution to diff.
in lifespan inequality (bars)",
                     limits = c(primary_min, primary_max),
                     sec.axis = sec_axis(~ . * slope + 1, name = "Mortality rate ratio (line)")) +
  scale_x_continuous(breaks = 1:24, labels = age.lbl) +
  xlab(expression(bold("Age group"))) +
  theme_bw() +
  theme(text = element_text(family = "serif"),
        axis.title = element_text(size = 12),
        axis.text.y = element_text(color = "black", size = 12),
        axis.text.x = element_text(color = "black", size = 12, angle = 45,
                                   vjust = 1, hjust = 1),
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank())




# Figure for groups with e-dagger DISADVANTAGE
primary_min <- -0.1
primary_max <- 0.5
secondary_min <- 0.5
secondary_max <- 4.5
slope <- ((secondary_max - secondary_min) / (primary_max - primary_min))


# NHB-NHW women
ggplot(decomp_F_NHB_NHW_5yr, aes(x = num)) +
  geom_col(aes(y = contrib_F_NHB_NHW)) +
  geom_line(aes(y = (F_NHB_NHW_ratio - 1) / slope), 
            color = "#500000") +
  geom_hline(yintercept = 0) +
  scale_y_continuous(name = "Age group contribution to diff.
in lifespan inequality (bars)",
                     limits = c(primary_min, primary_max),
                     sec.axis = sec_axis(~ . * slope + 1, name = "Mortality rate ratio (line)")) +
  scale_x_continuous(breaks = 1:24, labels = age.lbl) +
  xlab(expression(bold("Age group"))) +
  theme_bw() +
  theme(text = element_text(family = "serif"),
        axis.title = element_text(size = 12),
        axis.text.y = element_text(color = "black", size = 12),
        axis.text.x = element_text(color = "black", size = 12, angle = 45,
                                   vjust = 1, hjust = 1),
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank())


# Indian-NHW women
ggplot(decomp_F_IND_NHW_5yr, aes(x = num)) +
  geom_col(aes(y = contrib_F_IND_NHW)) +
  geom_line(aes(y = (F_IND_NHW_ratio - 1) / slope), 
            color = "#500000") +
  geom_hline(yintercept = 0) +
  scale_y_continuous(name = "Age group contribution to diff.
in lifespan inequality (bars)",
                     limits = c(primary_min, primary_max),
                     sec.axis = sec_axis(~ . * slope + 1, name = "Mortality rate ratio (line)")) +
  scale_x_continuous(breaks = 1:24, labels = age.lbl) +
  xlab(expression(bold("Age group"))) +
  theme_bw() +
  theme(text = element_text(family = "serif"),
        axis.title = element_text(size = 12),
        axis.text.y = element_text(color = "black", size = 12),
        axis.text.x = element_text(color = "black", size = 12, angle = 45,
                                   vjust = 1, hjust = 1),
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank())


# NHB-NHW men
ggplot(decomp_M_NHB_NHW_5yr, aes(x = num)) +
  geom_col(aes(y = contrib_M_NHB_NHW)) +
  geom_line(aes(y = (M_NHB_NHW_ratio - 1) / slope), 
            color = "#500000") +
  geom_hline(yintercept = 0) +
  scale_y_continuous(name = "Age group contribution to diff.
in lifespan inequality (bars)",
                     limits = c(primary_min, primary_max),
                     sec.axis = sec_axis(~ . * slope + 1, name = "Mortality rate ratio (line)")) +
  scale_x_continuous(breaks = 1:24, labels = age.lbl) +
  xlab(expression(bold("Age group"))) +
  theme_bw() +
  theme(text = element_text(family = "serif"),
        axis.title = element_text(size = 12),
        axis.text.y = element_text(color = "black", size = 12),
        axis.text.x = element_text(color = "black", size = 12, angle = 45,
                                   vjust = 1, hjust = 1),
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank())


# Indian-NHW men
ggplot(decomp_M_IND_NHW_5yr, aes(x = num)) +
  geom_col(aes(y = contrib_M_IND_NHW)) +
  geom_line(aes(y = (M_IND_NHW_ratio - 1) / slope), 
            color = "#500000") +
  geom_hline(yintercept = 0) +
  scale_y_continuous(name = "Age group contribution to diff.
in lifespan inequality (bars)",
                     limits = c(primary_min, primary_max),
                     sec.axis = sec_axis(~ . * slope + 1, name = "Mortality rate ratio (line)")) +
  scale_x_continuous(breaks = 1:24, labels = age.lbl) +
  xlab(expression(bold("Age group"))) +
  theme_bw() +
  theme(text = element_text(family = "serif"),
        axis.title = element_text(size = 12),
        axis.text.y = element_text(color = "black", size = 12),
        axis.text.x = element_text(color = "black", size = 12, angle = 45,
                                   vjust = 1, hjust = 1),
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank())
