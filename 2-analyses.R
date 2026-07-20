# Calculations and figures

install.packages("dplyr")
install.packages("ggplot2")
install.packages("ggpubr")
install.packages("gt")
install.packages("scales")
install.packages("webshot2")  # needed for gt_save()
library(dplyr)
library(ggplot2)
library(gt)
library(ggpubr)  # Required for ggarrange
library(scales)  # scale_y_continuous(label = comma)
library(webshot2)


# Figure 1 with plot() ----

#Women
 plot(F_2019_API$x, F_2019_API$dx, type = "l", col = "black", main = "Women")
lines(F_2019_HIS$x, F_2019_HIS$dx, type = "l", col = "blue")
lines(F_2019_NHW$x, F_2019_NHW$dx, type = "l", col = "orange")
lines(F_2019_NHB$x, F_2019_NHB$dx, type = "l", col = "green")
lines(F_2019_IND$x, F_2019_IND$dx, type = "l", col = "red")

#Men
 plot(M_2019_API$x, M_2019_API$dx, type = "l", col = "black", main = "Men")
lines(M_2019_HIS$x, M_2019_HIS$dx, type = "l", col = "blue")
lines(M_2019_NHW$x, M_2019_NHW$dx, type = "l", col = "orange")
lines(M_2019_NHB$x, M_2019_NHB$dx, type = "l", col = "green")
lines(M_2019_IND$x, M_2019_IND$dx, type = "l", col = "red")


# Figure 1 with ggplot() ----

# Prep data for ggplot
F_2019 <- rbind(F_2019_API, F_2019_HIS, F_2019_NHW, F_2019_NHB, F_2019_IND)
F_2019$re <- factor(F_2019$re,
                    levels = c("API", "HIS", "NHW", "NHB", "IND"),
                    labels = c("NH Asian", "Hispanic", "NH white", "NH black", "AI/AN"))
M_2019 <- rbind(M_2019_API, M_2019_HIS, M_2019_NHW, M_2019_NHB, M_2019_IND)
M_2019$re <- factor(M_2019$re,
                    levels = c("API", "HIS", "NHW", "NHB", "IND"),
                    labels = c("NH Asian", "Hispanic", "NH white", "NH black", "AI/AN"))
  # I had to convert re to a factor variable to keep re groups from being shown
  # in alphabetical order


# 


p1 <- ggplot(data = F_2019,
       aes(x = x, y = dx, linetype = re, color = re, shape = re)) +
  geom_line(linewidth = 0.8) +
  geom_point(data = subset(F_2019, x %% 5 == 0 & re == "NH white"), size = 2.5) +
  geom_point(data = subset(F_2019, x %% 5 == 0 & re == "AI/AN"), size = 2.5, 
             fill = "white") +
  scale_x_continuous(breaks = seq(0, 110, by = 10), expand = c(0.02, 0.1)) +
  scale_y_continuous(label = comma, limits = c(0, 5000), expand = c(0.02, 0.1)) +
  scale_color_manual(values = rep("black", times = 5)) +
  scale_linetype_manual(values = c("solid", "longdash", "solid", "dotted", "solid")) +
  scale_shape_manual(values = c(0, 0, 17, 0, 22)) +
  #ggtitle(expression(bold("Figure 1:\n")~"Age-at-death distributions for\nracial/ethnic groups in 2019, female")) +
  ylab(expression(bold("Life table deaths"))) +
  xlab(expression(bold("Age"))) +
  labs(dictionary = c(re = expression(bold("Race/ethnicity")))) +
  theme_bw() +
  theme(axis.text.x = element_text(size = 11, color = "black"),
        axis.text.y = element_text(size = 11, color = "black"),
        text = element_text(size = 12, family = "serif"),
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        #plot.margin = margin(t = 20, r = 5, b = 5, l = 5),
        legend.position = c(0.3, 0.6),
        legend.text = element_text(size = 12),
        legend.key.width = unit(3, "line"))


p2 <- ggplot(data = M_2019,
       aes(x = x, y = dx, linetype = re, color = re, shape = re)) +
  geom_line(linewidth = 0.8) +
  geom_point(data = subset(M_2019, x %% 5 == 0 & re == "NH white"), size = 2.5) +
  geom_point(data = subset(M_2019, x %% 5 == 0 & re == "AI/AN"), size = 2.5, 
             fill = "white") +
  scale_x_continuous(breaks = seq(0, 110, by = 10), expand = c(0.02, 0.1)) +
  scale_y_continuous(label = comma, limits = c(0, 5000), expand = c(0.02, 0.1)) +
  scale_color_manual(values = rep("black", times = 5)) +
  scale_linetype_manual(values = c("solid", "longdash", "solid", "dotted", "solid")) +
  scale_shape_manual(values = c(0, 0, 17, 0, 22)) +
  #ggtitle(expression(bold("Figure 1:\n")~"Age-at-death distributions for\nracial/ethnic groups in 2019, female")) +
  ylab(expression(bold("Life table deaths"))) +
  xlab(expression(bold("Age"))) +
  labs(dictionary = c(re = expression(bold("Race/ethnicity")))) +
  theme_bw() +
  theme(axis.text.x = element_text(size = 11, color = "black"),
        axis.text.y = element_text(size = 11, color = "black"),
        text = element_text(size = 12, family = "serif"),
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        #plot.margin = margin(t = 20, r = 5, b = 5, l = 5),
        legend.position = c(0.3, 0.6),
        legend.text = element_text(size = 12),
        legend.key.width = unit(3, "line"))
  

# Notes:
  # The option "geom_point(subset(F_2019, x %% 5 == 0..." places markers every 
  # five units instead of every one unit.

  # default ggplot2 colors:
  # scale_color_manual(values = c("#F8766D", "#A3A500", "#00BF7D", "#00B0F6", "#E76BF3"))

  # The expand() option in scale_x_continuous(..., expand = c(0.02, 0.1))
  # reduces the amount of white space below age 0 and above age 110.

windows(width = 6, height = 8)
figure <- ggarrange(p1, p2,
                    labels = c("Women", "Men"),
                    hjust = c(-1.5, -2.5),
                    vjust = c(3.5, 3.5),
                    ncol = 1, nrow = 2,
                    font.label = list(family = "serif", size = 16))
figure
ggsave("C:/Users/jlariscy/Dropbox/RE disparities in e-dagger/analysis/race_ethnicity_lifespan_inequality/tables and figures/figure1.png")


# Table 1: Life expectancy and lifespan inequality in 2019 and 2020 ----

  # I stack the 2020 life tables in the same way I stacked 2019 life tables.

F_2020 <- rbind(F_2020_API, F_2020_HIS, F_2020_NHW, F_2020_NHB, F_2020_IND)
F_2020$re <- factor(F_2020$re,
                    levels = c("API", "HIS", "NHW", "NHB", "IND"),
                    labels = c("NH Asian", "Hispanic", "NH white", "NH black", "AI/AN"))
M_2020 <- rbind(M_2020_API, M_2020_HIS, M_2020_NHW, M_2020_NHB, M_2020_IND)
M_2020$re <- factor(M_2020$re,
                    levels = c("API", "HIS", "NHW", "NHB", "IND"),
                    labels = c("NH Asian", "Hispanic", "NH white", "NH black", "AI/AN"))


# Female life expectancy at birth (e0)
F_2019_e0 <- F_2019 |> filter(x == 0) |> rename(F_stat_2019 = ex) |> select(re, F_stat_2019)
F_2020_e0 <- F_2020 |> filter(x == 0) |> rename(F_stat_2020 = ex) |> select(re, F_stat_2020)
F_e0 <- merge(F_2019_e0, F_2020_e0, by = "re", sort = FALSE)
  # sort = FALSE prevents the re groups from being sorted in alphabetical order
F_e0$F_stat_diff = F_e0$F_stat_2020 - F_e0$F_stat_2019

# Male life expectancy at birth (e0)
M_2019_e0 <- M_2019 |> filter(x == 0) |> rename(M_stat_2019 = ex) |> select(re, M_stat_2019)
M_2020_e0 <- M_2020 |> filter(x == 0) |> rename(M_stat_2020 = ex) |> select(re, M_stat_2020)
M_e0 <- merge(M_2019_e0, M_2020_e0, by = "re", sort = FALSE)
M_e0$M_stat_diff = M_e0$M_stat_2020 - M_e0$M_stat_2019

# Female life disparity at birth (e-dagger-0)
F_2019_edag0 <- F_2019 |> filter(x == 0) |> rename(F_stat_2019 = edag) |> select(re, F_stat_2019)
F_2020_edag0 <- F_2020 |> filter(x == 0) |> rename(F_stat_2020 = edag) |> select(re, F_stat_2020)
F_edag0 <- merge(F_2019_edag0, F_2020_edag0, by = "re", sort = FALSE)
F_edag0$F_stat_diff = F_edag0$F_stat_2020 - F_edag0$F_stat_2019

# Male life disparity at birth (e-dagger-0)
M_2019_edag0 <- M_2019 |> filter(x == 0) |> rename(M_stat_2019 = edag) |> select(re, M_stat_2019)
M_2020_edag0 <- M_2020 |> filter(x == 0) |> rename(M_stat_2020 = edag) |> select(re, M_stat_2020)
M_edag0 <- merge(M_2019_edag0, M_2020_edag0, by = "re", sort = FALSE)
M_edag0$M_stat_diff = M_edag0$M_stat_2020 - M_edag0$M_stat_2019

# Female life disparity at birth (e-dagger-10)
F_2019_edag10 <- F_2019 |> filter(x == 10) |> rename(F_stat_2019 = edag) |> select(re, F_stat_2019)
F_2020_edag10 <- F_2020 |> filter(x == 10) |> rename(F_stat_2020 = edag) |> select(re, F_stat_2020)
F_edag10 <- merge(F_2019_edag10, F_2020_edag10, by = "re", sort = FALSE)
F_edag10$F_stat_diff = F_edag10$F_stat_2020 - F_edag10$F_stat_2019

# Male life disparity at birth (e-dagger-10)
M_2019_edag10 <- M_2019 |> filter(x == 10) |> rename(M_stat_2019 = edag) |> select(re, M_stat_2019)
M_2020_edag10 <- M_2020 |> filter(x == 10) |> rename(M_stat_2020 = edag) |> select(re, M_stat_2020)
M_edag10 <- merge(M_2019_edag10, M_2020_edag10, by = "re", sort = FALSE)
M_edag10$M_stat_diff = M_edag10$M_stat_2020 - M_edag10$M_stat_2019

e0 <- merge(F_e0, M_e0, by = "re", sort = FALSE)
e0$stat = rep("e0", 5)
edag0 <- merge(F_edag0, M_edag0, by = "re", sort = FALSE)
edag0$stat = rep("edag0", 5)
edag10 <- merge(F_edag10, M_edag10, by = "re", sort = FALSE)
edag10$stat = rep("edag10", 5)
table1 <- rbind(e0, edag0, edag10)

table1 <- table1 |> 
  mutate(stat = recode(stat, 
                       "e0" = "Life expectancy at age 0",
                       "edag0" = "Life disparity at age 0",
                       "edag10" = "Life disparity at age 10"))
                        

# Table 1

table1_gt <- table1 |>
  gt(rowname_col = "re", groupname_col = "stat") |>
  tab_spanner(label = "Female", columns = starts_with("F")) |>
  tab_spanner(label = "Male", columns = starts_with("M")) |>
  tab_style(style = cell_text(align = "left", indent = px(15)),
            locations = cells_stub()) |>
  tab_style(style = cell_text(style = "italic"),
            locations = cells_row_groups()) |>
  tab_style(style = cell_borders(sides = "top", color = "black"),
            locations = cells_row_groups(groups = "Life expectancy at age 0")) |>
  tab_style(style = cell_borders(sides = "bottom", color = "white"),
            locations = cells_row_groups(groups = c("Life expectancy at age 0",
                                                    "Life disparity at age 0",
                                                    "Life disparity at age 10"))) |>
  tab_style(style = cell_borders(sides = "right", color = "white"),
            locations = cells_stub()) |>
  tab_style(style = cell_borders(sides = "top", color = "white"),
            locations = cells_row_groups(groups = c("Life disparity at age 0",
                                                    "Life disparity at age 10"))) |>
  tab_style(style = cell_text(align = "left", indent = px(15)),
            locations = cells_stub()) |>  
  tab_header(title = md("**Table 1.** Life expectancy and lifespan disparity by race/ethnicity and sex, 2019 and 2020")) |>  
  opt_align_table_header(align = "left") |>
  cols_align(align = "center", columns = c("F_stat_diff", "M_stat_diff")) |>
  cols_hide(columns = stat) |>
  tab_source_note(source_note = md("*Note:* NH = Non-Hispanic and AI/AN = American Indian/Alaska Native.")) |>
  tab_options(table_body.hlines.style = "none",
              table.border.top.color = "white",
              table.border.bottom.color = "white",
              heading.border.bottom.color = "black",
              column_labels.border.bottom.color = "black",  # spanner line color
              table_body.border.bottom.color = "black",
              table.font.color = "black",
              table.font.names = "serif",
              heading.title.font.size = px(16),
              source_notes.font.size = px(16)) |>
  fmt_number(columns = everything(), decimals = 2) |>
  opt_vertical_padding(scale = 0.2) |>
  cols_label(re = "Race/ethnicity",
             F_stat_2019 = "2019", F_stat_2020 = "2020",
             F_stat_diff = md("\u0394<sub>2020--2019</sub>"),
             M_stat_2019 = "2019", M_stat_2020 = "2020",
             M_stat_diff = md("\u0394<sub>2020--2019</sub>"))


  # Helpful source for changing line colors within body of table:
  # https://adrumm.quarto.pub/basic-gt-styling-reference/

table1_gt

table1_gt |> 
  gtsave("C:/Users/jlariscy/Dropbox/RE disparities in e-dagger/analysis/race_ethnicity_lifespan_inequality/tables and figures/table1.png")



# Decomposition analyses

# I use the Andreev and Shkolnikov Excel spreadsheet to decompose differences
# in lifespan variability. I use the DemoDecomp() package in R.


# The input for the first decomposition will be mx columns in 2019, by sex.

mx_F_2019_NHB <- F_2019_NHB[, c("mx")]
mx_F_2019_NHB <- mx_F_2019_NHB$mx
mx_F_2019_NHB
#colnames(mx_F_2019_NHB) <- "nMx"

mx_F_2019_NHW <- F_2019_NHW[, c("mx")]
mx_F_2019_NHW <- mx_F_2019_NHW$mx
mx_F_2019_NHW
#colnames(mx_F_2019_NHW) <- "nMx"


install.packages("DemoDecomp")
library(DemoDecomp)
remotes::install_github("timriffe/DemoTools")
  # DemoTools isn't on CRAN, I have to download from Tim Riffe's GitHub
library(DemoTools)

dims <- dim(mx_F_2019_NHW)

# Define function
edag.fun <- function(mx) {
  lt <- lt_single_mx(nMx = mx, age = 0:110)
  
  edag <- ineq(age = lt$Age,
               dx = lt$dx,
               lx = lt$lx,
               ex = lt$ex,
               method = 'edag')
  }

edag.fun(mx_F_2019_NHW)

contrib_F_NHB_NHW <- stepwise_replacement(func = edag.fun,
                                pars1 = mx_F_2019_NHB,
                                pars2 = mx_F_2019_NHW,
                                symmetrical = TRUE,
                                direction = "up")


edagger.frommx <- function(mx =  mx,age, sex=NULL, ax = NULL){
  n   <- c(diff(age))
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


contrib_F_NHB_NHW <- stepwise_replacement(func = edagger.frommx,
                                          pars1 = mx_F_2019_NHW,
                                          pars2 = mx_F_2019_NHB,
                                          age = 10:110)
contrib_F_NHB_NHW

plot(contrib_F_NHB_NHW, type = "l")
abline(h = 0, col = "red", lwd = 2, lty = "dashed")
