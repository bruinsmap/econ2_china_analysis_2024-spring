# Econometrics II: CO2 Emission of China

This project explores the relationship between CO2 emissions, GDP per capita, and population in China from 1950 to 2022. It employs various econometric techniques, including Box-Jenkins (BJ) modelling for univariate time series and Vector Autoregression (VAR) for multivariate analysis, to investigate how these factors influence carbon dioxide emissions.

## Project Structure

- `code/`: Contains the R scripts for analysis.
  - `BJ_modelling.r`: Box-Jenkins modelling for individual time series (CO2, GDP, Population).
  - `VAR.r`: Vector Autoregression analysis, Granger causality tests, and Impulse Response Functions (IRF).
- `data/`: Contains the dataset used for analysis.
  - `econometrics_gw_data.xlsx`: Annual data for China from 1950 onwards.
- `outputs/figures/`: Automatically exported plots and figures from the analysis scripts.
- `china_analysis.pdf`: Detailed project report and background information.

## Getting Started

1. Ensure you have R and RStudio installed.
2. The scripts require the following R packages: `readxl`, `ggplot2`, `forecast`, `aTSA`, `tseries`, `lmtest`, `vars`, `lattice`, `urca`, `aod`, `extrafont`.
3. Open the scripts in the `code/` folder.
4. The scripts are configured to work with the project's folder structure. Executing them will automatically read the data from the `data/` folder and export figures to `outputs/figures/`.

## License

This project is for educational and research purposes.
