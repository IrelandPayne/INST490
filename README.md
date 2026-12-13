# MDOT Bikeways Cost Estimator (INST 490 capstone)

This repo holds the code and data behind the MDOT Bikeways Cost Estimator. Our INST 490 team built it in Fall 2026 for the Maryland Department of Transportation's Kim Lamphier Bikeways Network Program. The team was Ireland Payne, Sai Seyyadri, Mohamed Camara, Andre Wonasue, and Jack McKee. At MDOT, Aviva Klugh (Strategic Planning Manager) was our main contact, and Emmanuel Boateng (graduate assistant) provided the award data and background research.

The Estimator is an Excel workbook built on 66 past single-facility MDOT Bikeways awards. You pick a bikeway type, a length in miles, and a design milestone, and it returns estimated design and construction awards with a low and high range. The R script rebuilds the workbook's rates from the award data and reruns every accuracy test in our final report.

For questions, contact Jack McKee (mckeejack279@gmail.com) through April 2027, and after that, Aviva Klugh at MDOT.

## What is in this repo

| File | What it is |
| --- | --- |
| `MDOT Cost Estimator.xlsx` | The Estimator workbook. The Notes tab explains how to use it and how to add new awards after each funding round. |
| `MDOT_Bikeways_Cost_Estimator_Analysis.R` | One script with all of our analysis. |
| `MDOT_Bikeways_Cost_Estimator_Analysis.pdf` | The same script as a PDF, for reading without R. |
| `data/MDOT_Award_Data.csv` | The 66 awards the Estimator is built on. |
| `data/MDOT_Rate_Table.csv` | The low, typical, and high 1-mile award for each bikeway type and phase. |
| `data/MDOT_Estimator_Test_Results.csv` | The leave-one-out test for each award: actual award, estimate, range, and error. |
| `output/` | Charts and CSV results the script writes when it runs. |

## How to run the script

1. Install R and RStudio.
2. Install the packages once: `install.packages(c("readxl", "ggplot2", "scales"))`
3. Open `MDOT_Bikeways_Cost_Estimator_Analysis.R` in RStudio and set the working directory to this folder (Session > Set Working Directory > To Source File Location).
4. Click Source. The run takes about four minutes, mostly for the length shuffle test.

The script reads the Award Data and Rate Table tabs of the workbook, so it must sit in the same folder as `MDOT Cost Estimator.xlsx`.

## What the script does

1. Reads the eligible awards and the 2020 planning-tool guide values from the workbook.
2. Rebuilds the Estimator's math: the length effect, the typical 1-mile award for each type and phase, the 10th to 90th percentile range, the blend with the 2020 planning tool for groups with fewer than 5 awards, and the design milestone factors.
3. Prints the rate table and a worked example (a 5-mile shared-use path).
4. Runs the leave-one-out test, which hides each award in turn and estimates it from the other 65. Median error falls from 54% for the first version to 39% for the final tool.
5. Runs the length shuffle test and the groups-of-projects test.
6. Runs a simulation (made-up data, labeled as such) showing how project details and applicant estimates could improve accuracy.
7. Saves charts and CSV results to `output/`.

After MDOT adds new awards to the Award Data tab, rerun the script to refit the rates and retest the tool on the larger data set.
