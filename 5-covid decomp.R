# I estimated and saved 2019 threshold ages for each sex and race/ethnicity
# group in the program "1-read in life tables.R"

# For some groups, the threshold age based on the switch from positive to
# negative values differs from the threshold ages I calculated when I imported
# the life tables. It seems that the threshold ages based on the positive-to-
# negative switches are the average of the 2019 and 2020 threshold ages for each
# group. This only seems to matter for AI/AN and NH blacks since their threshold
# ages declined a lot from 2019 to 2020.


# Females ##########################################

# Asian females
contrib_F_API <- stepwise_replacement(func = edagger.frommx,
                                      pars1 = mx_F_2019_API,
                                      pars2 = mx_F_2020_API,
                                      symmetrical = FALSE,
                                      direction = "down",
                                      age = 0:110)
#contrib_F_API
barplot(contrib_F_API, type = "l")

covid_decomp_F_API <- cbind(age = seq(from = 0, to = 110, by = 1),
                            contrib_F_API)
covid_decomp_F_API <- data.frame(covid_decomp_F_API)

ggplot(data = covid_decomp_F_API, aes(y = contrib_F_API, x = age)) +
  geom_col()

F_API_thresh <- covid_decomp_F_API$age[covid_decomp_F_API$contrib_F_API < 0 & covid_decomp_F_API$age > 50][1]
F_API_thresh
F_API_young <- sum(covid_decomp_F_API$contrib_F_API[covid_decomp_F_API$age < F_API_thresh])
F_API_old   <- sum(covid_decomp_F_API$contrib_F_API[covid_decomp_F_API$age >= F_API_thresh])
round(F_API_young, 2)
round(F_API_old, 2)
round(F_API_young + F_API_old, 2)


# Hispanic females
contrib_F_HIS <- stepwise_replacement(func = edagger.frommx,
                                      pars1 = mx_F_2019_HIS,
                                      pars2 = mx_F_2020_HIS,
                                      symmetrical = FALSE,
                                      direction = "down",
                                      age = 0:110)
#contrib_F_NHB
barplot(contrib_F_HIS, type = "l")

covid_decomp_F_HIS <- cbind(age = seq(from = 0, to = 110, by = 1),
                            contrib_F_HIS)
covid_decomp_F_HIS <- data.frame(covid_decomp_F_HIS)

F_HIS_thresh <- covid_decomp_F_HIS$age[covid_decomp_F_HIS$contrib_F_HIS < 0 & covid_decomp_F_HIS$age > 50][1]
F_HIS_thresh
F_HIS_young <- sum(covid_decomp_F_HIS$contrib_F_HIS[covid_decomp_F_HIS$age < F_HIS_thresh])
F_HIS_old   <- sum(covid_decomp_F_HIS$contrib_F_HIS[covid_decomp_F_HIS$age >= F_HIS_thresh])
round(F_HIS_young, 2)
round(F_HIS_old, 2)
round(F_HIS_young + F_HIS_old, 2)


# NHW females
contrib_F_NHW <- stepwise_replacement(func = edagger.frommx,
                                      pars1 = mx_F_2019_NHW,
                                      pars2 = mx_F_2020_NHW,
                                      symmetrical = FALSE,
                                      direction = "down",
                                      age = 0:110)
#contrib_F_NHW
barplot(contrib_F_NHW, type = "l")

covid_decomp_F_NHW <- cbind(age = seq(from = 0, to = 110, by = 1),
                            contrib_F_NHW)
covid_decomp_F_NHW <- data.frame(covid_decomp_F_NHW)

F_NHW_thresh <- covid_decomp_F_NHW$age[covid_decomp_F_NHW$contrib_F_NHW < 0 & covid_decomp_F_NHW$age > 50][1]
F_NHW_thresh
F_NHW_young <- sum(covid_decomp_F_NHW$contrib_F_NHW[covid_decomp_F_NHW$age < F_NHW_thresh])
F_NHW_old   <- sum(covid_decomp_F_NHW$contrib_F_NHW[covid_decomp_F_NHW$age >= F_NHW_thresh])
round(F_NHW_young, 2)
round(F_NHW_old, 2)
round(F_NHW_young + F_NHW_old, 2)


# NHB females
contrib_F_NHB <- stepwise_replacement(func = edagger.frommx,
                                          pars1 = mx_F_2019_NHB,
                                          pars2 = mx_F_2020_NHB,
                                          symmetrical = FALSE,
                                          direction = "down",
                                          age = 0:110)
#contrib_F_NHB
barplot(contrib_F_NHB, type = "l")

covid_decomp_F_NHB <- cbind(age = seq(from = 0, to = 110, by = 1),
                            contrib_F_NHB)
covid_decomp_F_NHB <- data.frame(covid_decomp_F_NHB)

F_NHB_thresh <- covid_decomp_F_NHB$age[covid_decomp_F_NHB$contrib_F_NHB < 0 & covid_decomp_F_NHB$age > 50][1]
F_NHB_thresh
F_NHB_young <- sum(covid_decomp_F_NHB$contrib_F_NHB[covid_decomp_F_NHB$age < F_NHB_thresh])
F_NHB_old   <- sum(covid_decomp_F_NHB$contrib_F_NHB[covid_decomp_F_NHB$age >= F_NHB_thresh])
round(F_NHB_young, 2)
round(F_NHB_old, 2)
round(F_NHB_young + F_NHB_old, 2)


# IND females
contrib_F_IND <- stepwise_replacement(func = edagger.frommx,
                                      pars1 = mx_F_2019_IND,
                                      pars2 = mx_F_2020_IND,
                                      symmetrical = FALSE,
                                      direction = "down",
                                      age = 0:110)
#contrib_F_IND
barplot(contrib_F_IND, type = "l")

covid_decomp_F_IND <- cbind(age = seq(from = 0, to = 110, by = 1),
                            contrib_F_IND)
covid_decomp_F_IND <- data.frame(covid_decomp_F_IND)

F_IND_thresh <- covid_decomp_F_IND$age[covid_decomp_F_IND$contrib_F_IND < 0 & covid_decomp_F_IND$age > 50][1]
F_IND_thresh
F_IND_young <- sum(covid_decomp_F_IND$contrib_F_IND[covid_decomp_F_IND$age < F_IND_thresh])
F_IND_old   <- sum(covid_decomp_F_IND$contrib_F_IND[covid_decomp_F_IND$age >= F_IND_thresh])
round(F_IND_young, 2)
round(F_IND_old, 2)
round(F_IND_young + F_IND_old, 2)


# Males ######################################

# Asian males
contrib_M_API <- stepwise_replacement(func = edagger.frommx,
                                      pars1 = mx_M_2019_API,
                                      pars2 = mx_M_2020_API,
                                      symmetrical = FALSE,
                                      direction = "down",
                                      age = 0:110)
#contrib_M_API
barplot(contrib_M_API, type = "l")

covid_decomp_M_API <- cbind(age = seq(from = 0, to = 110, by = 1),
                            contrib_M_API)
covid_decomp_M_API <- data.frame(covid_decomp_M_API)

M_API_thresh <- covid_decomp_M_API$age[covid_decomp_M_API$contrib_M_API < 0 & covid_decomp_M_API$age > 50][1]
M_API_thresh
M_API_young <- sum(covid_decomp_M_API$contrib_M_API[covid_decomp_M_API$age < M_API_thresh])
M_API_old   <- sum(covid_decomp_M_API$contrib_M_API[covid_decomp_M_API$age >= M_API_thresh])
round(M_API_young, 2)
round(M_API_old, 2)
round(M_API_young + M_API_old, 2)


# Hispanic males
contrib_M_HIS <- stepwise_replacement(func = edagger.frommx,
                                      pars1 = mx_M_2019_HIS,
                                      pars2 = mx_M_2020_HIS,
                                      symmetrical = FALSE,
                                      direction = "down",
                                      age = 0:110)
#contrib_M_NHB
barplot(contrib_M_HIS, type = "l")

covid_decomp_M_HIS <- cbind(age = seq(from = 0, to = 110, by = 1),
                            contrib_M_HIS)
covid_decomp_M_HIS <- data.frame(covid_decomp_M_HIS)

M_HIS_thresh <- covid_decomp_M_HIS$age[covid_decomp_M_HIS$contrib_M_HIS < 0 & covid_decomp_M_HIS$age > 50][1]
M_HIS_thresh
M_HIS_young <- sum(covid_decomp_M_HIS$contrib_M_HIS[covid_decomp_M_HIS$age < M_HIS_thresh])
M_HIS_old   <- sum(covid_decomp_M_HIS$contrib_M_HIS[covid_decomp_M_HIS$age >= M_HIS_thresh])
round(M_HIS_young, 2)
round(M_HIS_old, 2)
round(M_HIS_young + M_HIS_old, 2)


# NHW males
contrib_M_NHW <- stepwise_replacement(func = edagger.frommx,
                                      pars1 = mx_M_2019_NHW,
                                      pars2 = mx_M_2020_NHW,
                                      symmetrical = FALSE,
                                      direction = "down",
                                      age = 0:110)
#contrib_M_NHW
barplot(contrib_M_NHW, type = "l")

covid_decomp_M_NHW <- cbind(age = seq(from = 0, to = 110, by = 1),
                            contrib_M_NHW)
covid_decomp_M_NHW <- data.frame(covid_decomp_M_NHW)

M_NHW_thresh <- covid_decomp_M_NHW$age[covid_decomp_M_NHW$contrib_M_NHW < 0 & covid_decomp_M_NHW$age > 50][1]
M_NHW_thresh
M_NHW_young <- sum(covid_decomp_M_NHW$contrib_M_NHW[covid_decomp_M_NHW$age < M_NHW_thresh])
M_NHW_old   <- sum(covid_decomp_M_NHW$contrib_M_NHW[covid_decomp_M_NHW$age >= M_NHW_thresh])
round(M_NHW_young, 2)
round(M_NHW_old, 2)
round(M_NHW_young + M_NHW_old, 2)


# NHB males
contrib_M_NHB <- stepwise_replacement(func = edagger.frommx,
                                      pars1 = mx_M_2019_NHB,
                                      pars2 = mx_M_2020_NHB,
                                      symmetrical = FALSE,
                                      direction = "down",
                                      age = 0:110)
#contrib_M_NHB
barplot(contrib_M_NHB, type = "l")

covid_decomp_M_NHB <- cbind(age = seq(from = 0, to = 110, by = 1),
                            contrib_M_NHB)
covid_decomp_M_NHB <- data.frame(covid_decomp_M_NHB)

M_NHB_thresh <- covid_decomp_M_NHB$age[covid_decomp_M_NHB$contrib_M_NHB < 0 & covid_decomp_M_NHB$age > 50][1]
M_NHB_thresh
M_NHB_young <- sum(covid_decomp_M_NHB$contrib_M_NHB[covid_decomp_M_NHB$age < M_NHB_thresh])
M_NHB_old   <- sum(covid_decomp_M_NHB$contrib_M_NHB[covid_decomp_M_NHB$age >= M_NHB_thresh])
round(M_NHB_young, 2)
round(M_NHB_old, 2)
round(M_NHB_young + M_NHB_old, 2)


# IND males
contrib_M_IND <- stepwise_replacement(func = edagger.frommx,
                                      pars1 = mx_M_2019_IND,
                                      pars2 = mx_M_2020_IND,
                                      symmetrical = FALSE,
                                      direction = "down",
                                      age = 0:110)
#contrib_M_IND
barplot(contrib_M_IND, type = "l")

covid_decomp_M_IND <- cbind(age = seq(from = 0, to = 110, by = 1),
                            contrib_M_IND)
covid_decomp_M_IND <- data.frame(covid_decomp_M_IND)

M_IND_thresh <- covid_decomp_M_IND$age[covid_decomp_M_IND$contrib_M_IND < 0 & covid_decomp_M_IND$age > 50][1]
M_IND_thresh
M_IND_young <- sum(covid_decomp_M_IND$contrib_M_IND[covid_decomp_M_IND$age < M_IND_thresh])
M_IND_old   <- sum(covid_decomp_M_IND$contrib_M_IND[covid_decomp_M_IND$age >= M_IND_thresh])
round(M_IND_young, 2)
round(M_IND_old, 2)
round(M_IND_young + M_IND_old, 2)


# Now I combine this information into a data frame with values:
# RE, threshold, young, old, young_old_diff, blank

# I think I will also need a value that equals threshold age minus young.
# In the stacked bar chart, this bar will have a white fill and white outline
# so that it isn't visible.


F_re <- c("NH Asian", "Hispanic", "NH white", "NH black", "NH AI/AN")
F_threshold <- c(F_API_thresh, F_HIS_thresh,F_NHW_thresh,F_NHB_thresh,F_IND_thresh)
F_young <- c(F_API_young, F_HIS_young, F_NHW_young, F_NHB_young, F_IND_young)
F_old <- c(F_API_old, F_HIS_old, F_NHW_old, F_NHB_old, F_IND_old)
F_offset_wide <- data.frame(F_re, F_threshold, F_young, F_old)

F_offset_wide$F_young_old_diff <- F_offset_wide$F_young + F_offset_wide$F_old
F_offset_wide$F_blank <- F_offset_wide$F_threshold - F_offset_wide$F_young


library(tidyr)
# I need to change the data frame from wide to long for the stacked bar chart
F_offset_long <- F_offset_wide |> 
  pivot_longer(cols = c(F_blank, F_young, F_old),
               names_to = 'bar',
               values_to = 'value') 

# Change F_old values to absolute value
F_offset_long$value <- abs(F_offset_long$value)

#install.packages("forcats")
library(forcats)
F_offset_long$bar = fct_relevel(F_offset_long$bar, "F_blank", "F_young", "F_old")


# This code moves the bar labels to the left and right of the bars
F_offset_long <- F_offset_long |>
  mutate(my_hjust = case_when(
    bar == "F_young" & value < 0.6 ~ 1.6,
    bar == "F_young" & value >= 0.6 ~ 2.1,
    bar == "F_old" ~ -0.2))

# Order the racial/ethnic groups, not in alphabetical order
# Specify your preferred custom order
order <- c("NH AI/AN", "NH black", "NH white", "Hispanic", "NH Asian")

# Convert the column to a factor with those exact levels
F_offset_long$F_re <- factor(F_offset_long$F_re, levels = order)


p3 <- ggplot(F_offset_long, aes(fill = bar, color = bar, y = F_re, x = value)) + 
  geom_col(position = position_stack(reverse = TRUE), 
            linewidth = 0.5) +
  geom_text(aes(label = ifelse(bar == "F_old", paste0("\u2013", sprintf("%.1f", value)), sprintf("%.1f", value)), hjust = my_hjust),
            position = position_stack(reverse = TRUE), 
            show.legend = FALSE,
            family = "serif") + 
  # ifelse adds en dash to F_old values
  # sprintf rounds to one decimal place and forces trailing 0 to be displayed
    # removes letter a from legend squares
  xlab(expression(bold("Threshold Age (")~bolditalic("a")~bold(""^"\u2020")~bold(")"))) +
  ylab("") +
  coord_cartesian(xlim = c(60, 90)) +
  scale_fill_manual(values = c("white", "grey", "black"),
                    labels = c("", "Young deaths", "Old deaths")) +
  scale_color_manual(values = c("transparent", "black", "black"),
                     guide = "none") +
    # sclae_color_manual() adds black borders for bars
    # guide = "none" removes a second legend
  #scale_fill_discrete(labels = c("", "Young deaths", "Old")) +
  theme_bw() +
  theme(
    text = element_text(family = "serif"),
    legend.title = element_blank(),
    legend.position = "inside",
    legend.position.inside = c(0.25, 0.7),
    legend.text = element_text(size = 12),
    axis.title = element_text(face = "bold", size = 12),
    axis.text.y = element_text(color = "black", size = 12),
    axis.text.x = element_text(color = "black", size = 12),
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    panel.border = element_rect(colour = "black", fill = NA)) +
  annotate("segment", x = F_threshold[F_re=="NH AI/AN"], 
           xend = F_threshold[F_re=="NH AI/AN"], 
           y = 0, yend = "NH AI/AN") +
  annotate("segment", x = F_threshold[F_re=="NH white"], 
           xend = F_threshold[F_re=="NH white"], 
           y = 0, yend = "NH white") +
  annotate("segment", x = F_threshold[F_re=="NH black"], 
           xend = F_threshold[F_re=="NH black"], 
           y = 0, yend = "NH black") +
  annotate("segment", x = F_threshold[F_re=="Hispanic"], 
           xend = F_threshold[F_re=="Hispanic"], 
           y = 0, yend = "Hispanic") +
  annotate("segment", x = F_threshold[F_re=="NH Asian"], 
           xend = F_threshold[F_re=="NH Asian"], 
           y = 0, yend = "NH Asian") +
  annotate("text", x = -Inf, y = Inf, hjust = -0.2, vjust = 1.8, 
           label = "Females", size = 6, fontface = "bold", family = "serif")

p3

# Source for stacked bar: https://r-graph-gallery.com/48-grouped-barplot-with-ggplot2



# Figure for males

M_re <- c("NH Asian", "Hispanic", "NH white", "NH black", "NH AI/AN")
M_threshold <- c(M_API_thresh,M_HIS_thresh,M_NHW_thresh,M_NHB_thresh,M_IND_thresh)
M_young <- c(M_API_young, M_HIS_young, M_NHW_young, M_NHB_young, M_IND_young)
M_old <- c(M_API_old, M_HIS_old, M_NHW_old, M_NHB_old, M_IND_old)
M_offset_wide <- data.frame(M_re, M_threshold, M_young, M_old)

M_offset_wide$M_young_old_diff <- M_offset_wide$M_young + M_offset_wide$M_old
M_offset_wide$M_blank <- M_offset_wide$M_threshold - M_offset_wide$M_young


library(tidyr)
# I need to change the data frame from wide to long for the stacked bar chart
M_offset_long <- M_offset_wide |> 
  pivot_longer(cols = c(M_blank, M_young, M_old),
               names_to = 'bar',
               values_to = 'value') 

# Change M_old values to absolute value
M_offset_long$value <- abs(M_offset_long$value)

#install.packages("forcats")
library(forcats)
M_offset_long$bar = fct_relevel(M_offset_long$bar, "M_blank", "M_young", "M_old")


# This code moves the bar labels to the left and right of the bars
M_offset_long <- M_offset_long |>
  mutate(my_hjust = case_when(
    bar == "M_young" & value < 0.9 ~ 1.7,
    bar == "M_young" & value >= 0.9 ~ 2.2,
    bar == "M_old" ~ -0.2))

# Order the racial/ethnic groups, not in alphabetical order
# Specify your preferred custom order
order <- c("NH AI/AN", "NH black", "NH white", "Hispanic", "NH Asian")

# Convert the column to a factor with those exact levels
M_offset_long$M_re <- factor(M_offset_long$M_re, levels = order)


p4 <- ggplot(M_offset_long, aes(fill = bar, color = bar, y = M_re, x = value)) + 
  geom_col(position = position_stack(reverse = TRUE), 
           linewidth = 0.5) +
  geom_text(aes(label = ifelse(bar == "M_old", paste0("\u2013", sprintf("%.1f", value)), sprintf("%.1f", value)), hjust = my_hjust),
            position = position_stack(reverse = TRUE), 
            show.legend = FALSE,
            family = "serif") + 
  # ifelse adds en dash to M_old values
  # sprintf rounds to one decimal place and forces trailing 0 to be displayed
  # removes letter a from legend squares
  xlab(expression(bold("Threshold Age (")~bolditalic("a")~bold(""^"\u2020")~bold(")"))) +
  ylab("") +
  coord_cartesian(xlim = c(60, 90)) +
  scale_fill_manual(values = c("white", "grey", "black"),
                    labels = c("", "Young deaths", "Old deaths")) +
  scale_color_manual(values = c("transparent", "black", "black"),
                     guide = "none") +
  # sclae_color_manual() adds black borders for bars
  # guide = "none" removes a second legend
  #scale_fill_discrete(labels = c("", "Young deaths", "Old")) +
  theme_bw() +
  theme(
    text = element_text(family = "serif"),
    legend.title = element_blank(),
    legend.position = "inside",
    legend.position.inside = c(0.25, 0.7),
    legend.text = element_text(size = 12),
    axis.title = element_text(face = "bold", size = 12),
    axis.text.y = element_text(color = "black", size = 12),
    axis.text.x = element_text(color = "black", size = 12),
    panel.grid.major = element_blank(),
    panel.grid.minor = element_blank(),
    panel.border = element_rect(colour = "black", fill = NA)) +
  annotate("segment", x = M_threshold[M_re=="NH AI/AN"], 
           xend = M_threshold[M_re=="NH AI/AN"], 
           y = 0, yend = "NH AI/AN") +
  annotate("segment", x = M_threshold[M_re=="NH white"], 
           xend = M_threshold[M_re=="NH white"], 
           y = 0, yend = "NH white") +
  annotate("segment", x = M_threshold[M_re=="NH black"], 
           xend = M_threshold[M_re=="NH black"], 
           y = 0, yend = "NH black") +
  annotate("segment", x = M_threshold[M_re=="Hispanic"], 
           xend = M_threshold[M_re=="Hispanic"], 
           y = 0, yend = "Hispanic") +
  annotate("segment", x = M_threshold[M_re=="NH Asian"], 
           xend = M_threshold[M_re=="NH Asian"], 
           y = 0, yend = "NH Asian") +
  annotate("text", x = -Inf, y = Inf, hjust = -0.2, vjust = 1.8, 
           label = "Males", size = 6, fontface = "bold", family = "serif")


windows(width = 6, height = 8)
figure4 <- ggarrange(p3, p4,
                    #labels = c("Women", "Men"),
                    #hjust = c(-1.5, -2.5),
                    #vjust = c(3.5, 3.5),
                    ncol = 1, nrow = 2,
                    spacing = 1,
                    font.label = list(family = "serif", size = 16))
figure4
ggsave("C:/Users/jlariscy/Dropbox/RE disparities in e-dagger/analysis/race_ethnicity_lifespan_inequality/tables and figures/figure4.png", bg = "white")
   # bg = "white" removed a thin grey line between the two plots")

