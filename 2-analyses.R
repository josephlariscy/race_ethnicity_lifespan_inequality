# Calculations and figures


install.packages("ggplot2")
install.packages("scales")
library(ggplot2)
library(scales)  # scale_y_continuous(label = comma)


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

# 

ggplot(data = F_2019,
       aes(x = x, y = dx, group = re, linetype = re, color = re)) +
  geom_line() +
  scale_x_continuous(breaks = seq(0, 110, by = 10), expand = c(0.02, 0.1)) +
  scale_y_continuous(label = comma, expand = c(0.02, 0.1)) +
  scale_color_manual(values = c("#F8766D", "#A3A500", "#00BF7D", "#00B0F6", "#E76BF3"), 
                     labels = c("Asian", "Hispanic", "NH white", "NH black", "AI/AN")) +
  scale_linetype_manual(values = c("solid", "solid", "solid", "solid", "solid"), 
                        labels = c("Asian", "Hispanic", "NH white", "NH black", "AI/AN")) +
  ggtitle(expression(bold("Figure 1:\n")~"Age-at-death distributions for\nracial/ethnic groups in 2019, female")) +
  ylab(expression(bold("Life table deaths (")~bold(""["1"])~bolditalic("d")~bold(""["x"])~bold(")"))) +
  xlab(expression(bold("Age"))) +
  labs(dictionary = c(re = "Race/ethnicity")) +
  theme_bw() +
  theme(axis.text.x = element_text(size = 11, color = "black"),
        axis.text.y = element_text(size = 11, color = "black"),
        text = element_text(size = 12, family = "Times New Roman"),
        panel.grid.major = element_blank(),
        panel.grid.minor = element_blank(),
        # panel.spacing = unit(1, "lines"), # adds space between facets
        # strip.text = element_text(face = "bold", size = 12), # facet labels
        legend.position = c(0.3, 0.6),
        legend.text = element_text(size = 12),
        legend.key.width = unit(4, "line"),
        plot.margin = margin(t = 20, r = 5, b = 5, l = 5))
  
  



# Table 1: Life expectancy and lifespan inequality in 2019 and 2020 ----


# Decomposition analyses

# I use the Andreev and Shkolnikov Excel spreadsheet to decompose differences
# in lifespan variability. Then I use ChatGPT to provide the DemoDecomp() code
# to complete this step in R. I'll confirm that the values match.


