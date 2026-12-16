
# London Airbnb price prediction

Individual UCL Management Science coursework for Data Analytics II (MSIN0025).

The analysis models advertised nightly prices using London listings from [Inside Airbnb](https://insideairbnb.com/get-the-data/). It cleans and explores listing data, prepares predictors, and compares multiple linear regression, a pruned regression tree and a random forest on held-out listings. The R script is sourced from the coursework report appendix and accepts a configurable input path.

| Model | Held-out RMSE on log nightly price in the coursework report |
| --- | ---: |
| Multiple linear regression | 0.511 |
| Pruned regression tree | 0.505 |
| Random forest | 0.432 |

The random forest lowered log-price RMSE by 15.5% relative to linear regression. These were predictions of advertised rates. The report's results describe the data snapshot used for coursework, and a newer snapshot may give different results.

## Run locally

Download the **detailed London listings** CSV from Inside Airbnb and decompress it. Provide the path to the resulting file:

```shell
Rscript -e 'install.packages(c("tidyverse", "scales", "corrplot", "caret", "knitr", "rpart", "rpart.plot", "randomForest"))'
Rscript airbnb_analysis.R /path/to/listings.csv
```

See [airbnb_analysis.R](airbnb_analysis.R) for preprocessing, validation, model comparison and diagnostic plots. The dataset is available from the original provider.
