
# Week 2: Data Visualization and Insight Communication using R
# Dataset: airquality (included with base R)
data("airquality")
aq <- airquality

# Inspect
dim(aq)
str(aq)
summary(aq)
colSums(is.na(aq))

# Clean copy: median imputation, matching Week 1 approach
aq_clean <- aq
aq_clean$Ozone[is.na(aq_clean$Ozone)] <-
  median(aq_clean$Ozone, na.rm = TRUE)
aq_clean$Solar.R[is.na(aq_clean$Solar.R)] <-
  median(aq_clean$Solar.R, na.rm = TRUE)

# Install ggplot2 once if needed:
# install.packages("ggplot2")
library(ggplot2)

# Missing values bar chart (original dataset)
missing_counts <- colSums(is.na(aq))
png("missing_values_bar.png", width=1200, height=750, res=150)
barplot(missing_counts, col="steelblue",
        main="Missing Values by Variable",
        ylab="Number of missing observations", las=2)
dev.off()

# Ozone histogram
p1 <- ggplot(aq_clean, aes(Ozone)) +
  geom_histogram(binwidth=10, fill="skyblue", color="white") +
  labs(title="Distribution of Ozone", x="Ozone (ppb)",
       y="Number of days") + theme_minimal()
ggsave("ozone_histogram.png", p1, width=8, height=5, dpi=300)

# Temperature vs ozone scatter plot
p2 <- ggplot(aq_clean, aes(Temp, Ozone)) +
  geom_point(color="steelblue", alpha=.75, size=2) +
  geom_smooth(method="lm", se=TRUE, color="darkorange") +
  labs(title="Temperature and Ozone", x="Temperature (F)",
       y="Ozone (ppb)") + theme_minimal()
ggsave("temperature_ozone_scatter.png", p2,
       width=8, height=5, dpi=300)

# Daily temperature line chart
aq_clean$Date <- as.Date(sprintf("1973-%02d-%02d",
                                 aq_clean$Month, aq_clean$Day))
p3 <- ggplot(aq_clean, aes(Date, Temp)) +
  geom_line(color="steelblue") +
  geom_point(color="darkorange", size=1.2) +
  labs(title="Daily Maximum Temperature, May-September 1973",
       x="Date", y="Temperature (F)") + theme_minimal()
ggsave("daily_temperature_line.png", p3,
       width=9, height=5, dpi=300)

# Ozone boxplot by month
aq_clean$MonthName <- factor(aq_clean$Month, levels=5:9,
  labels=c("May","June","July","August","September"))
p4 <- ggplot(aq_clean, aes(MonthName, Ozone)) +
  geom_boxplot(fill="lightgreen", na.rm=TRUE) +
  labs(title="Ozone Distribution by Month",
       x="Month", y="Ozone (ppb)") + theme_minimal()
ggsave("ozone_by_month_boxplot.png", p4,
       width=8, height=5, dpi=300)

# Correlation heatmap
num_data <- aq_clean[, c("Ozone","Solar.R","Wind","Temp")]
cor_matrix <- cor(num_data, use="complete.obs")
print(round(cor_matrix, 2))
cor_long <- as.data.frame(as.table(cor_matrix))
p5 <- ggplot(cor_long, aes(Var1, Var2, fill=Freq)) +
  geom_tile(color="white") +
  geom_text(aes(label=round(Freq,2)), size=4) +
  scale_fill_gradient2(low="navy", mid="white",
                       high="firebrick", midpoint=0) +
  labs(title="Correlation Matrix", x=NULL, y=NULL,
       fill="Correlation") + theme_minimal()
ggsave("correlation_heatmap.png", p5,
       width=7, height=6, dpi=300)

# Save the cleaned dataset
write.csv(aq_clean, "airquality_cleaned_week2.csv", row.names=FALSE)
