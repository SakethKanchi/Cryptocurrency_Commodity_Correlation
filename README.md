<img src="docs/banner.webp" alt="Cryptocurrency and commodity correlation analysis">

# Cryptocurrency and Commodity Correlation

This FA-582 group project asks whether changes in the relationship between cryptocurrency and commodity returns can identify market regimes.

![Rolling Bitcoin and gold return correlation](Submission/output/figures/Figure2_BTC_Gold_Correlation.png)

## Data and method

The R scripts download Bitcoin and Ethereum prices and gold and crude oil futures prices from Yahoo Finance. They align returns, test for stationarity, and compare full-sample Pearson correlations with rolling correlations. The root analysis also tests each rolling correlation for significance and groups the results into regimes.

## Main results

- Bitcoin and Ethereum returns had a correlation of **0.835**. Crypto and commodity pairs ranged from **0.089 to 0.125** in the [full-sample correlation matrix](output/correlation_matrix.csv).
- Bitcoin and gold had a mean rolling correlation of **0.103**, with a range from **−0.245 to 0.540** in the [rolling summary](output/rolling_correlation_summary.csv).
- Bitcoin and gold had significant correlations in **28.21%** of the tested windows in the [significance results](output/correlation_significance_results.csv).

## Run it

From the repository root, with R installed:

```sh
Rscript scripts/main_analysis.R
```

The driver loads [setup.R](setup.R) and runs data collection, preprocessing, exploratory analysis, and initial analysis. It needs internet access to fetch fresh prices. Run `Rscript scripts/05_advanced_analysis.R` separately after the initial analysis for the additional robustness checks.

## Project structure

- [data](data/) holds raw and processed series; [output](output/) holds result tables.
- [scripts](scripts/) contains the analysis, and [reports](reports/) contains the course report.
- [Submission](Submission/) preserves the submission ZIP and published figures. The root adds an advanced-analysis script, significance tests, regime tables, and report files. The joined dataset differs. The driver runs the same stages, with changes to formatting and its final message.

## Limits

The results describe historical co-movement. They do not validate a market regime indicator out of sample.

## Credits

Jhanvi Damwani, Saketh Kanchi, and Ajith Gangishetty. Historical prices from Yahoo Finance.
