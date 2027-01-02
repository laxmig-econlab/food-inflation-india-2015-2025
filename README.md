# food-inflation-india-2015-2025
Comparative and time-series analysis of food and headline CPI inflation in India (2015–2025) using R and MoSPI data.
## Research Overview

This project examines the relationship between food inflation and headline inflation in India over the period January 2015 to December 2025.

The study uses monthly Consumer Price Index (CPI) and Consumer Food Price Index (CFPI) data for All-India Combined, sourced from the Ministry of Statistics and Programme Implementation (MoSPI), Government of India.

The main objective is to understand how food-price movements relate to overall consumer inflation, how their volatility differs across periods, and whether their short-run movements have predictive relationships.

## Research Objectives

- Examine the trends and patterns of food and headline inflation in India.
- Compare the average levels and volatility of both inflation series.
- Analyse the relationship between food inflation and headline inflation.
- Examine changes in inflation behaviour across pre-COVID, COVID and post-COVID periods.
- Investigate short-run predictive relationships using time-series techniques.

## Data Sources

- **Source:** Ministry of Statistics and Programme Implementation (MoSPI), Government of India.
- **Indicators:** Consumer Price Index (CPI) and Consumer Food Price Index (CFPI).
- **Coverage:** All-India Combined.
- **Period:** January 2015 to December 2025.
- **Frequency:** Monthly.

The dataset contains 132 monthly observations. Some observations are missing around April and May 2020 and are treated with appropriate care in the analysis.

## Methodology

The study uses the following empirical techniques:

1. Descriptive statistics to examine the distribution and variation of both inflation series.
2. Correlation analysis to assess their association.
3. Regression analysis with Newey-West standard errors.
4. Period-wise volatility comparisons across pre-COVID, COVID and post-COVID periods.
5. Regime interaction analysis to examine differences in the relationship across predefined periods.
6. Vector Autoregression (VAR) and Granger causality tests to examine short-run predictive relationships.
7. Exploratory time-series analysis, including ARDL-related specifications and impulse response analysis.

The findings are interpreted with consideration of the limitations of monthly time-series data and the fact that food prices form a component of headline CPI.

## Key Findings

- Average food inflation was approximately 4.61%, while average headline inflation was approximately 4.71%.
- Food inflation showed greater variation than headline inflation over the study period.
- Food inflation and headline inflation displayed a strong positive correlation.
- Headline inflation volatility differed across the three predefined periods, while the corresponding difference for food inflation was not statistically significant in the exploratory comparison.
- Granger causality tests indicated bidirectional predictive relationships between the two inflation series. These results should not be interpreted as proof of structural causation.
- The regime interaction analysis provided limited evidence of a change in the food inflation relationship during the COVID period.

## Repository Contents

- **Research Paper:** Final research paper in PDF format.
- **Dataset:** Compiled CPI and CFPI data used in the analysis.
- **R Scripts:** Scripts for visualisation and econometric analysis.
- **Figures:** Graphical representations of inflation trends and relationships.
- **Results:** Regression output and supporting analytical results.

## Tools Used

- R and RStudio
- Microsoft Excel
- GitHub

## Limitations

The study is based on aggregate national-level monthly data. It does not separately examine regional inflation differences or individual food commodities.

The relationship between food inflation and headline inflation also involves a component relationship because food prices are included in the headline CPI basket. Therefore, correlation and predictive results should not automatically be interpreted as causal effects.

Some time-series procedures are exploratory and require further validation. The results should be interpreted within the scope of the data and methods used.

## Researcher

**Laxmi Gupta**  
Undergraduate Economics Researcher

This project was undertaken as an independent empirical research project in economics.
