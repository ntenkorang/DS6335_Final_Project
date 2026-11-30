\# DS 6335 Final Project



\## Understanding Missed Clinic Appointments



\### Project Description



This project examines missed clinic appointments using SQL, statistical model formulation, and reproducible data management. The synthetic database contains 450 patients, 6 clinics, and 2,400 appointments.



\### Project Files



\- `analysis.R`: SQL queries, editing commands, and validation checks.

\- `Final\_project\_generate\_data.R`: Original data-generation script.

\- `report.pdf`: Final project report.

\- `.gitignore`: Excludes generated databases, temporary files, and secrets.

\- `README.md`: Project description and reproduction instructions.



\### Reproducing the Analysis



Open RStudio and set the working directory to the project folder.



Install the required packages if they are not already installed:



```r

install.packages(c("DBI", "duckdb"))

```



Generate the database:



```r

source("Final\_project\_generate\_data.R")

```



Run the complete analysis:



```r

source("analysis.R")

```



The generated DuckDB database is excluded from version control and can be recreated using the supplied data-generation script.



\### Statistical Modeling



The project formulates simple and mixed-effects logistic regression models to examine factors associated with missed appointments. No models are fitted, and no causal effects are claimed.

