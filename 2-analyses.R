# Calculations and figures


install.packages("ggplot2")
install.packages("scales")
install.packages("ggpubr")
library(ggplot2)
library(scales)  # scale_y_continuous(label = comma)
library(ggpubr)  # Required for ggarrange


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
                    labels = c("Asian", "Hispanic", "NH white", "NH black", "AI/AN"))
M_2019 <- rbind(M_2019_API, M_2019_HIS, M_2019_NHW, M_2019_NHB, M_2019_IND)
M_2019$re <- factor(M_2019$re,
                    levels = c("API", "HIS", "NHW", "NHB", "IND"),
                    labels = c("Asian", "Hispanic", "NH white", "NH black", "AI/AN"))
  # I had to convert re to a factor variable to keep re groups from being shown
  # in alphabetical order


# 


p1 <- ggplot(data = F_2019,
       aes(x = x, y = dx, linetype = re, color = re, shape = re)) +
  geom_line(linewidth = 0.8) +
  geom_point(data = subset(F_2019, x %% 5 == 0 & re == "NH white"), size = 2) +
  geom_point(data = subset(F_2019, x %% 5 == 0 & re == "AI/AN"), size = 2, 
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
  geom_point(data = subset(M_2019, x %% 5 == 0 & re == "NH white"), size = 2) +
  geom_point(data = subset(M_2019, x %% 5 == 0 & re == "AI/AN"), size = 2, 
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

ggsave("C:/Users/jlariscy/Dropbox/RE disparities in e-dagger/analysis/figure1.png")


# Table 1: Life expectancy and lifespan inequality in 2019 and 2020 ----


# Decomposition analyses

# I use the Andreev and Shkolnikov Excel spreadsheet to decompose differences
# in lifespan variability. Then I use ChatGPT to provide the DemoDecomp() code
# to complete this step in R. I'll confirm that the values match.


