install.packages(c("dplyr","tidyr","ggplot2","readxl"))
library(readxl)
packageVersion("readxl")
library(readxl)
library(ggplot2)
packageVersion("ggplot2")
library(ggplot2)
library(dplyr)
library(tidyr)
search()
data <- read_excel(
  "C:/Users/Laxmi/Downloads/Master_data_Combined_CPI_0_CFPI.xlsx",
  sheet = "combined data",
  range = "A1:G133"
)
data <- Master_data_Combined_CPI_0_CFPI
dim(data)
names(data)
head(data)
str(data)
range(data$year,na.rm = TRUE)
unique(data$sector)
colSums(is.na(data))
unique(data$group)
unique(data$subgroup)
table(data$subgroup)
table(data$group)
excel_sheets(file.choose())
data <- read_excel(
  file.choose(),
  sheet = "combined data"
)
dim(data)
names(data)
head(data)
tail(data)
unique(data$group)
unique(data$subgroup)
colSums(is.na(data))
head(data, 10)
names(data)
str(data)
colSums(is.na(data[, c("Date", "Headline YoY", "Food YoY")]))
sum(duplicated(data$Date))
range(data$Date)
all(diff(data$Date) > 0)
head(data[, 8:12], 10)

# cleaning the dataset
clean_data <- data[, c(
  "Year",
  "Date",
  "month",
  "CPI Index",
  "CFPI Index",
  "Headline YoY",
  "Food YoY"
)]
clean_data <- data[, 1:7]
names(clean_data) <- c("Year", "Date", "Month", "CPI_Index", "CFPI_Index", "Headline_YoY", "Food_YoY")
colSums(is.na(clean_data))
range(clean_data$Date)
table(clean_data$Year)
summary(clean_data)
 # descriptive statistics
# Headline inflation
summary(clean_data$Headline_YoY)
sd(clean_data$Headline_YoY, na.rm = TRUE)
# Food inflation
summary(clean_data$Food_YoY)
sd(clean_data$Food_YoY, na.rm = TRUE)
Q
# graphs for Headline vs Food inflation Trends
# Arrange data chronologically
clean_data <- clean_data[order(clean_data$Date), ]

# Compare inflation trends
library(ggplot2)

ggplot(clean_data, aes(x = Date)) +
  geom_line(aes(y = Headline_YoY,
                colour = "Headline Inflation"),
            size = 0.8, na.rm = TRUE) +
  geom_line(aes(y = Food_YoY,
                colour = "Food Inflation"),
            size = 0.8, na.rm = TRUE) +
  labs(
    title = "Food Inflation vs Headline Inflation in India",
    subtitle = "Monthly trends, 2015–2025",
    x = "Year",
    y = "Inflation Rate (%)",
    colour = "Inflation Type"
  ) +
  scale_x_date(date_breaks = "1 year",
               date_labels = "%Y") +
  theme_minimal()
names(clean_data)
names(clean_data) <- c(
  "Year",
  "Date",
  "Month",
  "CPI_Index",
  "CFPI_Index",
  "Headline_YoY",
  "Food_YoY"
)
names(clean_data)
library(ggplot2)

ggplot(clean_data, aes(x = Date)) +
  
  geom_line(aes(y = Headline_YoY,
                colour = "Headline Inflation"),
            linewidth = 0.8, na.rm = TRUE) +
  
  geom_line(aes(y = Food_YoY,
                colour = "Food Inflation"),
            linewidth = 0.8, na.rm = TRUE) +
  
  labs(
    title = "Food Inflation vs Headline Inflation in India",
    subtitle = "Monthly trends, 2015–2025",
    x = "Year",
    y = "Inflation Rate (%)",
    colour = "Inflation Type"
  ) +
  
  scale_x_date(
    date_breaks = "1 year",
    date_labels = "%Y"
  ) +
  
  theme_minimal()
clean_data[is.na(clean_data$Headline_YoY) |
             is.na(clean_data$Food_YoY),
           c("Date", "Headline_YoY", "Food_YoY")]
# CPI vs CFPI index
ggplot(clean_data, aes(x = Date)) +
  
  geom_line(aes(y = CPI_Index,
                colour = "CPI Index"),
            linewidth = 0.9) +
  
  geom_line(aes(y = CFPI_Index,
                colour = "CFPI Index"),
            linewidth = 0.9) +
  
  labs(
    title = "CPI and CFPI Trends in India",
    subtitle = "Monthly Index Trends, 2015–2025",
    x = "Year",
    y = "Index Value",
    colour = "Index"
  ) +
  
  scale_x_date(date_breaks = "1 year",
               date_labels = "%Y") +
  
  theme_minimal()
library(ggplot2)
ggplot(clean_data, aes(x = Date)) +
  
  geom_line(aes(y = Headline_YoY,
                colour = "Headline Inflation"),
            linewidth = 1.1, na.rm = TRUE) +
  
  geom_line(aes(y = Food_YoY,
                colour = "Food Inflation"),
            linewidth = 1.1, na.rm = TRUE) +
  
  scale_colour_manual(
    values = c(
      "Headline Inflation" = "#7956A5",
      "Food Inflation" = "#E99A72"
    )
  ) +
  
  scale_x_date(date_breaks = "1 year",
               date_labels = "%Y") +
  
  labs(
    title = "Food Inflation vs Headline Inflation",
    subtitle = "India | Monthly observations, 2015–2025",
    x = "Year",
    y = "Inflation Rate (%)",
    colour = "Inflation Type",
    caption = "Source: Author's calculations based on MoSPI data"
  ) +
  
  theme_minimal(base_size = 13) +
  
  theme(
    plot.background = element_rect(fill = "#F1F0F3", colour = NA),
    panel.background = element_rect(fill = "#F1F0F3", colour = NA),
    panel.grid.major = element_line(colour = "#DAD7DF"),
    panel.grid.minor = element_blank(),
    plot.title = element_text(face = "bold", size = 17,
                              colour = "#30283B"),
    plot.subtitle = element_text(colour = "#77717F"),
    axis.text = element_text(colour = "#514B59"),
    legend.position = "bottom",
    legend.text = element_text(face = "bold"),
    plot.caption = element_text(colour = "#77717F")
  )
ggplot(clean_data, aes(x = Date)) +
  geom_line(aes(y = CPI_Index, colour = "CPI Index"), linewidth = 1.1) +
  geom_line(aes(y = CFPI_Index, colour = "CFPI Index"), linewidth = 1.1) +
  scale_colour_manual(values = c(
    "CPI Index" = "#7956A5",
    "CFPI Index" = "#E99A72"
  )) +
  scale_x_date(date_breaks = "1 year", date_labels = "%Y") +
  labs(
    title = "CPI vs Consumer Food Price Index",
    subtitle = "India | Monthly observations, 2015–2025",
    x = "Year",
    y = "Price Index",
    colour = "Index Type",
    caption = "Source: Author's calculations based on MoSPI data"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.background = element_rect(fill = "#F1F0F3", colour = NA),
    panel.background = element_rect(fill = "#F1F0F3", colour = NA),
    panel.grid.major = element_line(colour = "#DAD7DF"),
    panel.grid.minor = element_blank(),
    plot.title = element_text(face = "bold", size = 17, colour = "#30283B"),
    plot.subtitle = element_text(colour = "#77717F"),
    axis.text = element_text(colour = "#514B59"),
    legend.position = "bottom",
    plot.caption = element_text(colour = "#77717F")
  )
ggplot(
  tidyr::pivot_longer(
    clean_data,
    cols = c(Headline_YoY, Food_YoY),
    names_to = "Inflation_Type",
    values_to = "Inflation_Rate"
  ),
  aes(x = Inflation_Type, y = Inflation_Rate, fill = Inflation_Type)
) +
  geom_boxplot(alpha = 0.85, na.rm = TRUE) +
  scale_fill_manual(values = c(
    "Headline_YoY" = "#7956A5",
    "Food_YoY" = "#E99A72"
  )) +
  scale_x_discrete(labels = c(
    "Headline_YoY" = "Headline Inflation",
    "Food_YoY" = "Food Inflation"
  )) +
  labs(
    title = "Distribution of Food and Headline Inflation",
    subtitle = "India | 2015–2025",
    x = "",
    y = "Inflation Rate (%)",
    caption = "Source: Author's calculations based on MoSPI data"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.background = element_rect(fill = "#F1F0F3", colour = NA),
    panel.background = element_rect(fill = "#F1F0F3", colour = NA),
    panel.grid.major = element_line(colour = "#DAD7DF"),
    panel.grid.minor = element_blank(),
    plot.title = element_text(face = "bold", size = 17, colour = "#30283B"),
    plot.subtitle = element_text(colour = "#77717F"),
    axis.text = element_text(colour = "#514B59"),
    legend.position = "none",
    plot.caption = element_text(colour = "#77717F")
  )
ggplot(
  tidyr::pivot_longer(
    clean_data,
    cols = c(Headline_YoY, Food_YoY),
    names_to = "Inflation_Type",
    values_to = "Inflation_Rate"
  ),
  aes(x = Inflation_Rate, fill = Inflation_Type)
) +
  geom_histogram(bins = 20, alpha = 0.85, na.rm = TRUE) +
  facet_wrap(~Inflation_Type, labeller = as_labeller(c(
    "Headline_YoY" = "Headline Inflation",
    "Food_YoY" = "Food Inflation"
  ))) +
  scale_fill_manual(values = c(
    "Headline_YoY" = "#7956A5",
    "Food_YoY" = "#E99A72"
  )) +
  labs(
    title = "Frequency Distribution of Inflation",
    subtitle = "India | 2015–2025",
    x = "Inflation Rate (%)",
    y = "Frequency",
    caption = "Source: Author's calculations based on MoSPI data"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.background = element_rect(fill = "#F1F0F3", colour = NA),
    panel.background = element_rect(fill = "#F1F0F3", colour = NA),
    panel.grid.major = element_line(colour = "#DAD7DF"),
    panel.grid.minor = element_blank(),
    plot.title = element_text(face = "bold", size = 17, colour = "#30283B"),
    plot.subtitle = element_text(colour = "#77717F"),
    axis.text = element_text(colour = "#514B59"),
    strip.text = element_text(face = "bold", colour = "#30283B"),
    legend.position = "none",
    plot.caption = element_text(colour = "#77717F")
  )
ggplot(
  tidyr::pivot_longer(
    clean_data,
    cols = c(Headline_YoY, Food_YoY),
    names_to = "Inflation_Type",
    values_to = "Inflation_Rate"
  ),
  aes(x = Inflation_Rate, fill = Inflation_Type)
) +
  geom_histogram(
    bins = 20,
    alpha = 0.55,
    position = "identity",
    na.rm = TRUE
  ) +
  scale_fill_manual(values = c(
    "Headline_YoY" = "#7956A5",
    "Food_YoY" = "#E99A72"
  )) +
  scale_x_continuous(breaks = seq(-6, 16, 2)) +
  labs(
    title = "Frequency Distribution of Inflation",
    subtitle = "Food vs Headline Inflation | India, 2015–2025",
    x = "Inflation Rate (%)",
    y = "Frequency",
    fill = "Inflation Type",
    caption = "Source: Author's calculations based on MoSPI data"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.background = element_rect(fill = "#F1F0F3", colour = NA),
    panel.background = element_rect(fill = "#F1F0F3", colour = NA),
    panel.grid.major = element_line(colour = "#DAD7DF"),
    panel.grid.minor = element_blank(),
    plot.title = element_text(face = "bold", size = 17, colour = "#30283B"),
    plot.subtitle = element_text(colour = "#77717F"),
    axis.text = element_text(colour = "#514B59"),
    legend.position = "bottom",
    legend.text = element_text(face = "bold"),
    plot.caption = element_text(colour = "#77717F")
  )
ggplot(clean_data, aes(x = Food_YoY, y = Headline_YoY)) +
  geom_point(colour = "#7956A5", alpha = 0.65, size = 2.5, na.rm = TRUE) +
  geom_smooth(
    method = "lm",
    se = FALSE,
    colour = "#E99A72",
    linewidth = 1.1,
    na.rm = TRUE
  ) +
  labs(
    title = "Relationship Between Food and Headline Inflation",
    subtitle = "India | Monthly observations, 2015–2025",
    x = "Food Inflation (%)",
    y = "Headline Inflation (%)",
    caption = "Source: Author's calculations based on MoSPI data"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    plot.background = element_rect(fill = "#F1F0F3", colour = NA),
    panel.background = element_rect(fill = "#F1F0F3", colour = NA),
    panel.grid.major = element_line(colour = "#DAD7DF"),
    panel.grid.minor = element_blank(),
    plot.title = element_text(face = "bold", size = 17, colour = "#30283B"),
    plot.subtitle = element_text(colour = "#77717F"),
    axis.text = element_text(colour = "#514B59"),
    plot.caption = element_text(colour = "#77717F")
  )

clean_data[
  is.na(clean_data$Headline_YoY) |
    is.na(clean_data$Food_YoY),
  c("Date", "Headline_YoY", "Food_YoY")
]
savehistory("R_Console_History.Rhistory")

# statistical test
# paired t-test
paired_data <- clean_data[
  complete.cases(clean_data$Headline_YoY, clean_data$Food_YoY),
]
nrow(paired_data)
t.test(
  paired_data$Food_YoY,
  paired_data$Headline_YoY,
  paired = TRUE,
  conf.level = 0.95
)
# pearson corelation test
cor.test(
  paired_data$Food_YoY,
  paired_data$Headline_YoY,
  method = "pearson"
)