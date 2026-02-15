## Wealth Inequality and Macroeconomic Dynamics
Time series analysis examining the relationship between the distribution of wealth and macroeconomic indicators using a Vector Autoregression (VAR) model.

*This project was originally created as a final project for a graduate Time Series Analysis course (Spring 2021). Improvements to the code have been made since.*

### Overview
Analyzes how macroeconomic shocks propogate through different segements of the weatlh distribution, and how households in different wealth categories are affected by these shocks. 

### Methodology
Analysis includes the following:
- **Time Series Transformations:** data manipulations to ensure stationarity
- **Autocorrelation Analysis:** identifying temporal relationships within a series
- **Cross-Correlation Analysis:** examining lead/lag relationship between different variables
- **Spectral Analysis:** frequency domain analyses to identify cyclical patterns
- **Vector Autoregression:** multivariate time series model
- **Impulse Response Functions:** measuring the response of variables to a one standard deviation shock to a particular variable


### Data
Code expects .csv file (`data/processed/TimeSeries_Data.csv`). Data is reported at a quarterly frequency and includes the following variables:

**Wealth Distirubtion:**
- `networth_top1` - share of wealth held by households in the top 1%
- `networth_next9` - share of wealth held by households in the next 9% (i.e. 90-99th percentile)
- `networth_next40` - share of wealth held by households in the next 40% (i.e. 50-89th percentile)
- `networth_bottomr50` - share of wealth held by households in the bottom 50%

**Macroeconomic Variables:**
- `ygr` - growth rate of real GDP per capita
- `unemployment` - unemployment rate
- `effr` - effective federal funds rate
- `infl` - annualized inflation rate
- `HPindex` - home price index


### Usage
**Requirements:**
- R (version 4.0 or higher)
- R packages: `vars`, `ggplot2`, `gridExtra`, `reshape2`, `scales`, `zoo` 

**Running Analysis:**
```r
# clone repository or download script
# ensure data file is in correct directory

# run analysis
source("wealth_inequality.R")

results <- run_analysis("data/processed/TimeSeries_Data.csv")
```

### Output
Analysis generates the following visualizations, saves to `figures/` directory:

**Time Series Plots:**
- `wealth_distribution_series.png` - evolution of wealth distribution over time
- `macro_series.png` - macroeconomics indicators over time

**Autocorrelation Analyses:**
- `acf_wealth.png` - ACF plots for changes in wealth distribution
- `acf_macro.png` - ACF plots for macroeconomic indicators

**Cross-Correlation Analyses:**
- `ccf_wealth_gdp.png` - CCF plot, wealth shares vs. GDP growth
- `ccf_wealth_unemp.png` - CCF plot, wealth shares vs. unemployment
- `ccf_wealth_effr.png` - CCF plot, wealth shares vs. Fed Funds rate
- `ccf_wealth_infl.png` - CCF plot, wealth shares vs. inflation 
- `ccf_wealth_hp.png` - CCF plot, wealth shares vs. home price index

**Spectral Analysis:**
- `spectral_wealth.png` - frequency domain analysis of wealth share

**Impulse Response Functions:**
- `irf_ygr_d_shock_stacked.png` - wealth responses to GDP growth shock
- `irf_unemp_diff_shock_stacked.png` - wealth responses to unemployment shock
- `irf_effr_diff_shock_stacked.png` - wealth responses to Fed Funds rate shock
- `irf_infl_d_shock_stacked.png` - wealth responses to inflation shock
- `irf_hp_diff_shock_stacked.png` - wealth responses to home price shock


### Technical Notes
- Wealth and macro variables are differenced before VAR estimation to ensure stationarity
- Default specification excludes the most recent 3 quarters in the data to avoid COVID-19 pandemic anomolies in the data
- IRFs use Cholesky decomposition (wealth shares ordered first)
- Spectral analysis applies 5-5 moving average smoothing filter

### License
This project is available for research and educational purposes.

### Author
Ellie Cothren   
PhD Candidate, Economics  
Indiana University

[LinkedIn](www.linkedin.com/in/elliecothren) | [Personal Website](www.elliecothren.com)