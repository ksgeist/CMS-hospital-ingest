# Developing a Reproducible Computational Pipeline for Hospital-Level Readmissions Analysis Using Routinely-Collected CMS Data
Katie Geist

This ingest pipeline uses the annually reported hospital-level readmissions data collected under the the federal [Hospital Readmissions Reduction Program (HRRP)](https://www.cms.gov/medicare/quality/value-based-programs/hospital-readmissions), which is intended to incentivize hospital-provided patient care and healthcare quality through reimbursement penalties. 

The goal of this project was to develop a flexible computational workflow. CMS hospital-level aggregates of readmissions are reported annually, by each hospital, and across 6 difference readmission metrics:

- Pneumonia (PN)
- Chronic Obstructive Pulmonary Disease (COPD)
- Heart Failure (HF)
- Acute Myocardial Infarction (AMI)
- Coronary Artery Bypass Graft (CABG)
- Total Hip/Knee Arthroplasty (HIP-KNEE)
- Sample pipeline for CMS hospital files from API

## What Is the Ingestion Pipeline?
The ingest pipeline retrieves all hospital-level records programmatically from the [CMS Provider Data Catalog API](https://data.cms.gov/provider-data/about/faq). I made this choice to avoid temporal structure (longitudinal records) for an analytical pipeline under development.

All ingestion is handled through an accompanying Shiny application, which serves as a standalone desktop GUI (graphical user interface) that walks you through the ingestion steps without you needing to know how to retrieve data from an API or how to run the functions that perform the work. **It is intended to be your partner through what would otherwise be a rather messy data ingestion and preparation process.**

The app walks you through data acquisition, reformatting, cleaning, pivoting, & variable selection. Future work will include joining into a single, usable table for export for your own analyses, as well as machine learning analytic pipelines.  

## Brief Methods 

After API calls to complete ingestion and parsing of the JSON files, the pipeline begins handling the various data structures and formatting, including:

- long vs. wide format ingestion
- small numbers reporting
- missing values
- type conversion
- variable extraction
- predictor selection

It follows a processing pipeline that goes from:

**Data Retrieval** > **Data Loading and Cleaning** > **Measure Selection and Reshaping Long-Format Tables** > **Preparation of Readmissions Outcome(s)** > **Variable Screening and Selection**

## Getting Started: CMS Hospital Ingestion Application

**Requirements to Run**: 

- `R` version 4.6 or higher
- `RStudio` IDE
- Currently only available to users with a GitHub account, which is [free and easy to create](https://github.com/signup)

### 1. Fork and Clone the Repository

1. Navigate to the project’s GitHub repository: [CMS Hospital Ingestion App](https://github.com/ksgeist/CMS-hospital-ingest).
2. Select **Fork** to create your own copy of the repository under your GitHub account.
3. Then, clone your fork to your local computer:
   - Open your fork on GitHub and select **Code**.
   - Copy the `HTTPS URL`.
   - In RStudio, select **File > New Project > Version Control > Git**.
   - Paste the repository URL and choose a local directory for the project (I usually suggest creating a GitHub repo directory in your home directory.)

You should now have a local copy of the project connected to your GitHub fork.

### 2. Set Up Your R Environment

The application is built in `R` and uses Shiny to provide an interactive interface.

**Before running the app:**

1. Install a current version of [`R`](https://cran.r-project.org/) and [`RStudio`](https://posit.co/download/rstudio-desktop/).
2. Open the cloned project in `RStudio`.
3. The source code should handle all package installations for you. The application uses packages from the Shiny and `tidyverse` ecosystems, along with supporting packages for data processing. All package handling is done for you with `pacman`.


### 3. Open the project in `Rstudio`

**Note:** The application expects its project files and directory structure to remain intact. Run it from the project directory rather than opening individual `R` scripts independently.

Opening the project is easy. Navigate to **source/shiny/** and look for `CMS-hospital-ingest.Rproj`. Double-clicking it to open will open it by default in `RStudio`. If it does not for any reason, you can right-click and "Open with".

### 4. Run the Application in RStudio

Once the project is open in `Rstudio`:

1. Locate the main application file, `app.R`.
2. Open `app.R` and select **Run App** button in the upper-right corner of the editor. <img src="_assets/runapp.png" alt="Run App button" width="80" height="30">

Alternatively, run the following command in the `RStudio` Console from the project directory:

```r
shiny::runApp()
```

The application should launch in the `RStudio` Viewer or you can open it in your default web browser.

### 5. Using the Application

The application guides you through the CMS data preparation workflow as you work through the available tabs and controls in this sequence:

<img src="_assets/processing_pipeline.png" alt="Schematic of processing pipeline" width="700">

1. **Data Retrieval from API.** Download the CMS datasets from API calls. The datasets download for you in comma-separated value (`.csv`) format to `root/data/raw/`.

2. **Data Cleaning:** Clean and prepare the source datasets, which includes standardizing the dataset names, handling footnotes and suppressed values, recoding different types of missing values, and enforcing the correct data types.

3. **Measure Selection and Pivoting:** Select the measures of interest from long-format tables and prepare the datasets for analysis. About 75% of data tables are released from CMS as long-format (meaning each hospital has multiple rows, where each row is a different measure). This format is not suitable for most analyses. This portion of the pipeline allows you to select some or all measures from long tables and reshape (pivot) them into wide-format tables.

4. **Readmissions Preparation:** Prepare the readmissions data and select the relevant conditions. The first pass of this tool focuses on only **readmssions** as an outcome, however, readmissions data are available for 6 conditions. This allows the user to choose which condition(s) they would like included in their final dataset and analysis.

5. **Screening and Variable Selection:** Screen eligible datasets for high missingness and zero variance, both of which can make them not informative as predictors. Users have the ability to use different maximum missingness thresholds. After screening for lack of information, you can then select which variables to retain from each of the tables in your dataset selection.

Follow the prompts and instructions displayed within each tab of the app. Complete the preceding preparation steps before moving to later stages, since downstream steps depend on the data produced earlier in the workflow.

### 6. Current Expected Output

Processed datasets are exported to the project's `root/data/processed` directory. Each selected dataset is saved as an individual file for use in subsequent analysis.

Keep the original project directory structure intact so that the application can locate its scripts, input data, and output directories. The expected directory structure is:

```
CMS-hospital-ingest/
│
├── data/
│   ├── raw/
│   │   ├── Hospital General Information.csv
│   │   ├── Hospital Readmissions Reduction Program.csv
│   │   └── ...
│   │
│   └── processed/
│       ├── hospital_general_nformation.csv
│       ├── hospital_readmissions_reduction_program.csv
│       └── ...
│
├── source/
│   ├── backend/
│   │   ├── retrieveCMShospitalAPI.R
│   │   ├── tidyNjoin.R
│   │   └── ...
│   │
│   └── shiny/
│       ├── app.R
│       ├── dataSelectionUI.R
│       ├── dataSelectionServer.R
│       ├── dataCleaningUI.R
│       ├── dataCleaningServer.R
│       └── ...
│
├── .gitignore
├── README.md
└── CMS-Hospital-Ingest.Rproj
```

## Troubleshooting

- **Missing package errors.** Install the package named in the error message, then restart the application.

- **Missing file or directory errors.** Confirm that you opened the project in `RStudio` and that the expected directory structure is present.

- **No data available in a later step.** Return to the preceding tab and confirm that the required data preparation step completed successfully.

- **Application errors.** Check the `RStudio` Console for the full error message. The console often provides more detail than the notification displayed in the application.

## Future Work

Future work is to include completing readiness for spatial structure analysis (since data are collected from across every state in the U.S.), as well as machine learning to predict readmissions ratios based on user input and the recommendations from the spatial structure analyses. These elements will also be deployed through the Shiny application as they are added. 
