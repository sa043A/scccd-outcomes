# SCCCD Outcomes, R Shiny app

The State Center Community College District dashboard as an R Shiny app. It has five tabs:

- District: 9 KPI cards and trend charts, SCCCD against the Central/Mother Lode region and California. Strong Workforce metrics run 2014-15 to 2024-25, other metrics 2017-18 to 2023-24.
- Colleges: Clovis, Fresno City, Madera and Reedley against the median of 116 California colleges.
- Equity gaps: Strong Workforce outcomes by race, Pell grant and first-generation status for the district, each college, the region and California.
- Service area: income, poverty, jobs and wages for the district, its counties and California, plus race and ethnicity.
- Sources.

## Files

- app.R: the whole app.
- data/trend.csv: district, Central/Mother Lode and statewide DataVista trends (area, year, metric, value, n). n is the student count.
- data/equity.csv: DataVista Strong Workforce metrics by student group (metric, area, group_type, group, year, value, n), from the bulk download.
- data/employment.csv, data/student_race.csv: DataVista metric 700 and metric 122.
- data/retention.csv: IPEDS first-time retention, full-time and part-time, fall 2015 to fall 2024, with cohort counts and California rank.
- data/course_success.csv: CCC Data Mart credit course retention and success, fall 2015 to fall 2025, by college, district sum and statewide.
- data/persistence.csv: DataVista metric 406, fall-to-spring persistence at the same college, 2014-15 to 2024-25.
- data/colleges.csv: one row per California college, 68 outcome and context columns.
- data/areas.csv: district, Fresno, Madera and Tulare counties, California.

## Run it on your computer

1. Install R (4.1 or newer) and RStudio.
2. Install the packages once:

   install.packages(c("shiny", "bslib", "dplyr", "tidyr", "readr", "ggplot2", "plotly", "DT", "scales", "rsconnect"))

3. Open app.R in RStudio and press Run App.

## Host it on Posit Cloud (your subscription)

Posit Cloud no longer hosts apps itself. You build and test in a Posit Cloud RStudio project, then publish to Posit Connect Cloud (connect.posit.cloud), which uses the same Posit login.

1. At posit.cloud, choose New Project, then New RStudio Project.
2. In the Files pane, choose Upload and pick scccd-shiny.zip. Posit Cloud unzips it into a scccd-shiny folder.
3. In the console, install the packages once:

   install.packages(c("shiny", "bslib", "dplyr", "tidyr", "readr", "ggplot2", "plotly", "DT", "scales", "renv", "rsconnect"))

4. Set the working folder and record the package versions Connect Cloud needs:

   setwd("~/scccd-shiny")
   renv::init()

   Choose "Use only the DESCRIPTION / explicit dependencies" if asked, or accept the default. This writes renv.lock.
5. Open app.R and press Run App to check it.
6. Press the blue Publish button in the editor toolbar. Choose Posit Connect Cloud, sign in, keep app.R and the data folder ticked, and press Publish.
7. In connect.posit.cloud, open the app's settings to make it public or share it with named people.

If the Publish dialog does not list Posit Connect Cloud, use the GitHub route below (Option B).

## Other hosting options

Option A, shinyapps.io (free tier: 5 apps, 25 active hours a month):

1. Make an account at shinyapps.io.
2. In shinyapps.io, open Account, then Tokens, then Show, and copy the setAccountInfo line into the R console.
3. Run, from this folder:

   rsconnect::deployApp(appName = "scccd-outcomes")

Option B, Posit Connect Cloud (free tier, deploys from GitHub):

1. Put this folder in a GitHub repository.
2. Run once, from this folder, and commit the renv.lock file it makes:

   renv::init()

3. At connect.posit.cloud, choose Publish, then Shiny, pick the repository and app.R.

## Small groups and missing values

Every rate shows its student count. Rates for fewer than 30 students show in grey (SMALL_N near the top of app.R). Madera living wage shows as Not reported: DataVista reports 0% for Madera every year, which signals a missing value.

## Update the data

Replace a CSV in data/ with a new one that keeps the same column names, then deploy again. To add a DataVista metric to the trends, add rows to trend.csv with a new metric name, and add a line for it in the metric_info table near the top of app.R.
