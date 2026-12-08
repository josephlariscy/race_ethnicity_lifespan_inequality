# Decompositions in facet plots

# Remove data frames with 111 single age values so I can focus on data frames 
# with 24 age groups
rm(decomp_F_API_NHW, decomp_F_HIS_NHW, decomp_F_IND_NHW, decomp_F_NHB_NHW,
   decomp_M_API_NHW, decomp_M_HIS_NHW, decomp_M_IND_NHW, decomp_M_NHB_NHW)

# Add a label for each comparison and keep only variables that are needed
decomp_F_API_NHW_5yr <- cbind(decomp_F_API_NHW_5yr, 
                              label = rep("NH Asian females relative to NH white females", 24))
decomp_F_API_NHW_5yr <- subset(decomp_F_API_NHW_5yr,
                               select = c(age_group, contrib_F_API_NHW, 
                                          F_API_NHW_ratio, num, label))
  
decomp_F_HIS_NHW_5yr <- cbind(decomp_F_HIS_NHW_5yr,
                               label = rep("Hispanic females relative to NH white females", 24))
decomp_F_HIS_NHW_5yr <- subset(decomp_F_HIS_NHW_5yr,
                               select = c(age_group, contrib_F_HIS_NHW,
                                          F_HIS_NHW_ratio, num, label))

decomp_F_IND_NHW_5yr <- cbind(decomp_F_IND_NHW_5yr,
                              label = rep("NH AI/AN females relative to NH white females", 24))
decomp_F_IND_NHW_5yr <- subset(decomp_F_IND_NHW_5yr,
                               select = c(age_group, contrib_F_IND_NHW,
                                          F_IND_NHW_ratio, num, label))

decomp_F_NHB_NHW_5yr <- cbind(decomp_F_NHB_NHW_5yr,
                              label = rep("NH black females relative to NH white females", 24))
decomp_F_NHB_NHW_5yr <- subset(decomp_F_NHB_NHW_5yr,
                               select = c(age_group, contrib_F_NHB_NHW,
                                          F_NHB_NHW_ratio, num, label))

decomp_M_API_NHW_5yr <- cbind(decomp_M_API_NHW_5yr, 
                              label = rep("NH Asian males relative to NH white males", 24))
decomp_M_API_NHW_5yr <- subset(decomp_M_API_NHW_5yr,
                               select = c(age_group, contrib_M_API_NHW, 
                                          M_API_NHW_ratio, num, label))

decomp_M_HIS_NHW_5yr <- cbind(decomp_M_HIS_NHW_5yr,
                              label = rep("Hispanic males relative to NH white males", 24))
decomp_M_HIS_NHW_5yr <- subset(decomp_M_HIS_NHW_5yr,
                               select = c(age_group, contrib_M_HIS_NHW,
                                          M_HIS_NHW_ratio, num, label))

decomp_M_IND_NHW_5yr <- cbind(decomp_M_IND_NHW_5yr,
                              label = rep("NH AI/AN males relative to NH white males", 24))
decomp_M_IND_NHW_5yr <- subset(decomp_M_IND_NHW_5yr,
                               select = c(age_group, contrib_M_IND_NHW,
                                          M_IND_NHW_ratio, num, label))

decomp_M_NHB_NHW_5yr <- cbind(decomp_M_NHB_NHW_5yr,
                              label = rep("NH black males relative to NH white males", 24))
decomp_M_NHB_NHW_5yr <- subset(decomp_M_NHB_NHW_5yr,
                               select = c(age_group, contrib_M_NHB_NHW,
                                          M_NHB_NHW_ratio, num, label))

# standardize the variable names
# Females
decomp_F_API_NHW_5yr <- decomp_F_API_NHW_5yr |> 
  rename(contrib = contrib_F_API_NHW,
        ratio = F_API_NHW_ratio)

decomp_F_HIS_NHW_5yr <- decomp_F_HIS_NHW_5yr |>
  rename(contrib = contrib_F_HIS_NHW,
         ratio = F_HIS_NHW_ratio)

decomp_F_IND_NHW_5yr <- decomp_F_IND_NHW_5yr |>
  rename(contrib = contrib_F_IND_NHW,
         ratio = F_IND_NHW_ratio)

decomp_F_NHB_NHW_5yr <- decomp_F_NHB_NHW_5yr |>
  rename(contrib = contrib_F_NHB_NHW,
         ratio = F_NHB_NHW_ratio)

# Males
decomp_M_API_NHW_5yr <- decomp_M_API_NHW_5yr |> 
  rename(contrib = contrib_M_API_NHW,
         ratio = M_API_NHW_ratio)

decomp_M_HIS_NHW_5yr <- decomp_M_HIS_NHW_5yr |>
  rename(contrib = contrib_M_HIS_NHW,
         ratio = M_HIS_NHW_ratio)

decomp_M_IND_NHW_5yr <- decomp_M_IND_NHW_5yr |>
  rename(contrib = contrib_M_IND_NHW,
         ratio = M_IND_NHW_ratio)

decomp_M_NHB_NHW_5yr <- decomp_M_NHB_NHW_5yr |>
  rename(contrib = contrib_M_NHB_NHW,
         ratio = M_NHB_NHW_ratio)


# Figure for groups with e-dagger DISADVANTAGE (AI/AN and NH black)
decomp_disadvantaged <- rbind(decomp_F_IND_NHW_5yr, decomp_F_NHB_NHW_5yr,
                              decomp_M_IND_NHW_5yr, decomp_M_NHB_NHW_5yr)

# Setting the limits of the two y-axes
primary_min <- -0.1
primary_max <- 0.5
secondary_min <- 0.5
secondary_max <- 4.5
slope1 <- ((secondary_max - secondary_min) / (primary_max - primary_min))

windows(width = 10, height = 6)
ggplot(decomp_disadvantaged, aes(x = num)) +
  geom_col(aes(y = contrib)) +
  geom_line(aes(y = (ratio - 1) / slope1), 
            color = "#500000") +
  geom_hline(yintercept = 0) +
  facet_wrap(~ label, ncol = 2) +
  scale_y_continuous(name = "Age contribution to difference in lifespan inequality (bars)",
                     limits = c(primary_min, primary_max),
                     sec.axis = sec_axis(~ . * slope1 + 1, name = "Mortality rate ratio (line)")) +
  scale_x_continuous(breaks = 1:24, labels = age.lbl) +
  xlab("Age group") +
  theme_bw() +
  theme(text = element_text(family = "serif"),
        strip.text = element_text(size = 12),
        axis.title = element_text(face = "bold", size = 12),
        axis.text.y = element_text(color = "black", size = 12),
        axis.text.x = element_text(color = "black", size = 8, angle = 45,
                                   vjust = 1, hjust = 1),
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        panel.border = element_rect(colour = "black", fill = NA))
ggsave("C:/Users/jlariscy/Dropbox/RE disparities in e-dagger/analysis/race_ethnicity_lifespan_inequality/tables and figures/figure2_disadvantaged.png")

  # strip-text changes the size of the title for each facet plot


# Figure for groups with e-dagger ADVANTAGE (Asian and Hispanic)
decomp_advantaged <- rbind(decomp_F_API_NHW_5yr, decomp_F_HIS_NHW_5yr,
                           decomp_M_API_NHW_5yr, decomp_M_HIS_NHW_5yr)

# Function to have true minus sign for negative numbers on y-axis of plots
label_true_minus <- function(x){
  ifelse(sign(x) == -1, paste0("\u2212", abs(x)), x)
}

primary_min <- -0.4
primary_max <- 0.4
secondary_min <- 0.2
secondary_max <- 1.8
slope2 <- ((secondary_max - secondary_min) / (primary_max - primary_min))

windows(width = 10, height = 6)
ggplot(decomp_advantaged, aes(x = num)) +
  geom_col(aes(y = contrib)) +
  geom_line(aes(y = (ratio - 1) / slope2), 
            color = "#500000") +
  geom_hline(yintercept = 0) +
  facet_wrap(~ label, ncol = 2) +
  scale_y_continuous(name = "Age contribution to difference in lifespan inequality (bars)",
                     limits = c(primary_min, primary_max),
                     labels = label_true_minus,
                     sec.axis = sec_axis(~ . * slope2 + 1, name = "Mortality rate ratio (line)")) +
  scale_x_continuous(breaks = 1:24, labels = age.lbl) +
  xlab("Age group") +
  theme_bw() +
  theme(text = element_text(family = "serif"),
        strip.text = element_text(size = 12),
        axis.title = element_text(face = "bold", size = 12),
        axis.text.y = element_text(color = "black", size = 12),
        axis.text.x = element_text(color = "black", size = 8, angle = 45,
                                   vjust = 1, hjust = 1),
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        panel.border = element_rect(colour = "black", fill = NA))
ggsave("C:/Users/jlariscy/Dropbox/RE disparities in e-dagger/analysis/race_ethnicity_lifespan_inequality/tables and figures/figure3_advantaged.png")
