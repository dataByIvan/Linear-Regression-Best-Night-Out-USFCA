\# Data Dictionary



This directory contains the original survey responses, cleaned datasets, exploratory data analysis datasets, and regression modeling datasets for the Best Night Out project.



\## Directory Overview



| Folder | Purpose |

|---|---|

| `raw/` | Original survey data |

| `eda/` | Exploratory data analysis |

| `actual/` | Actual night-out regression modeling |

| `ideal/` | Ideal night-out analysis and modeling |

| `sql/` | Datasets prepared for SQL |

| `archive/` | Previous preprocessing and modeling experiments |

| `archive/duplicates/` | Redundant copies of existing datasets |



\## Raw Data



| Filename | Rows | Columns | Description |

|---|---:|---:|---|

| `filtered\_modelling.csv` | 107 | 44 | Original survey responses containing timestamps, screening questions, demographics, actual night-out experiences, ideal night-out preferences, and enjoyment scores. |



\## Exploratory Data Analysis



| Filename | Rows | Columns | Description |

|---|---:|---:|---|

| `df\_eda.csv` | 107 | 43 | Complete survey dataset with standardized column names, removed timestamps, and enjoyment score renamed to `y`. |



\## Actual Night-Out Modeling



| Filename | Rows | Columns | Description |

|---|---:|---:|---|

| `df\_filtered\_model.csv` | 107 | 27 | Contains screening questions, demographics, actual night-out responses, and enjoyment score. All 16 ideal night-out variables were removed. Missing values remain. |

| `actual\_clean.csv` | 105 | 27 | Cleaned actual night-out dataset with binned categories, standardized heights in inches, companion indicators, and no missing values. Previously named `temp\_df\_model`. Requires categorical encoding before regression. |



\## Ideal Night-Out Modeling



| Filename | Rows | Columns | Description |

|---|---:|---:|---|

| `ideal\_clean.csv` | 105 | 29 | Cleaned demographics and ideal night-out preferences. Contains categorical variables and companion indicators. No missing values or target variable. |

| `ideal\_model\_ready.csv` | 105 | 53 | Numerically encoded ideal night-out predictors. No missing values or target variable. |

| `ideal\_model.csv` | 105 | 54 | Encoded ideal night-out predictors with an artificial target variable of `y = 10` for every observation. Not suitable for independently training an enjoyment prediction model. |

| `ideal\_model\_peter.csv` | 105 | 54 | Same feature schema as `ideal\_model.csv`, but uses observed enjoyment scores rather than a constant target. |



\## SQL Data



| Filename | Rows | Columns | Description |

|---|---:|---:|---|

| `new\_ascii.csv` | 107 | 43 | ASCII-prepared survey dataset with timestamps removed. |

| `sql\_ready.csv` | 107 | 43 | Dataset prepared for SQL import. Long column names were shortened and timestamps were removed. |



\## Archived Datasets



These datasets represent earlier stages of data cleaning, feature engineering, and regression experimentation. They are preserved for reproducibility.



| Filename | Rows | Columns | Description |

|---|---:|---:|---|

| `renamed.csv` | 107 | 44 | Original survey with the enjoyment score column renamed to `score`. |

| `survey\_cleaned\_backup.csv` | 103 | 48 | Partially cleaned survey with standardized height, education, neighborhood, time, and venue indicators. |

| `clean2.csv` | 103 | 48 | Additional feature engineering for companions, eating behavior, sobriety, group size, and preferred venues. |

| `model\_bestnightout.csv` | 103 | 48 | Further processing of transportation, substance preferences, ideal sobriety, and desired locations. |

| `model\_clean.csv` | 103 | 44 | Removes redundant variables. Contains both actual and ideal night-out information. Missing values and categorical variables remain. |

| `model\_full\_rank.csv` | 103 | 92 | Numerically encoded dataset containing dummy variables. Contains 19 missing height values. Full matrix rank has not been independently verified. |

| `model\_filled.csv` | 103 | 92 | Fully numeric dataset with no missing values. Contains 91 predictors and one target variable. |

| `new.txt` | N/A | N/A | Empty placeholder file. |



\## Duplicate Files



| Duplicate | Original Equivalent |

|---|---|

| `clean2` | `archive/clean2.csv` |

| `for\_eda.csv` | `raw/filtered\_modelling.csv` |

| `new.csv` | `raw/filtered\_modelling.csv` |

| `usf.csv` | `raw/filtered\_modelling.csv` |



Duplicates were verified using identical Git content hashes.



\## Dataset Summary



\- Original survey responses: 107

\- Current cleaned actual night-out observations: 105

\- Current ideal night-out observations: 105

\- Earlier modeling observations: 103

\- Response variable: `y`

\- Observed enjoyment scores: 3–10



\## Modeling Notes



\- Actual and ideal night-out datasets are separated to distinguish observed experiences from hypothetical preferences.

\- Archived datasets should not be used for current modeling unless reproducing previous experiments.

\- The artificial target in `ideal\_model.csv` has zero variance and cannot be used to independently train a meaningful enjoyment prediction model.

\- Actual and ideal predictor schemas must be aligned before applying a model trained on actual experiences to ideal night-out preferences.

\- Having too many predictors relative to the sample size can lead to overfitting, multicollinearity, and unstable coefficient estimates.



\## Recommended Datasets



| Task | Dataset |

|---|---|

| Original survey analysis | `raw/filtered\_modelling.csv` |

| Exploratory data analysis | `eda/df\_eda.csv` |

| Actual night-out regression | `actual/actual\_clean.csv` |

| Ideal night-out exploration | `ideal/ideal\_clean.csv` |

| Encoded ideal preferences | `ideal/ideal\_model\_ready.csv` |

| SQL analysis | `sql/sql\_ready.csv` |



\## File Management



All original datasets have been preserved. Duplicate files and earlier modeling experiments are archived rather than deleted.



Dataset paths are relative to the root of the GitHub repository.

