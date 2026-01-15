library(data.table)
library(ggplot2)
library(ggpubr)

data <- readxl::read_xlsx('.../soc.xlsx',sheet = 5)
data <- as.data.table(data)

data$significance <- ifelse(data$p_value < 0.001, "***",
                            ifelse(data$p_value < 0.01, "**",
                                   ifelse(data$p_value < 0.05, "*", "")))

data$significance_pos <- ifelse(data$Parameter_estimate >= 0, data$Parameter_estimate + data$Standard_error, data$Parameter_estimate - data$Standard_error)

data$Moderator <- factor(data$Moderator, levels = unique(data$Moderator))

p1 <- ggplot(data, aes(x = Moderator, y = Parameter_estimate, fill = Moderator)) +
  geom_bar(stat = "identity", position = "dodge", width = 0.7, color = NA) +
  
  geom_errorbar(aes(ymin = Parameter_estimate - Standard_error, ymax = Parameter_estimate + Standard_error),
                position = position_dodge(width = 0.7), width = 0.1, size = 0.2, color = "gray20") +
  
  geom_text(aes(x = Moderator, y = significance_pos, label = significance),
            position = position_dodge(width = 0.7), color = "black", 
            vjust = ifelse(data$Parameter_estimate >= 0, 0.35, 1.25),
            size = 3) +
  
  geom_hline(yintercept = 0, color = "gray40", size = 0.1) +
  
  theme(legend.position = "none") +
  theme_minimal() +
  theme(panel.grid = element_blank()) +
  guides(fill = FALSE) +
  
  labs(x = "Management practices & Site conditions",
       y = expression("SOC Parameter estimate")) +
  
  theme(axis.title.x = element_blank(),
        axis.text.x = element_text(angle = 45, hjust = 1, size = 8, color = "black"),
        axis.text.y = element_text(hjust = 1, size = 8, color = "black"),
        axis.ticks = element_line(color = "black"),
        panel.border = element_rect(color = "black", fill = NA),
        text = element_text(size = 12, color = "black"),
        plot.title = element_text(size = 12, color = "black", hjust = 0.5, vjust = 1))

ggsave(".../Figure S6.png", p1, width = 8, height = 4, dpi = 300)

