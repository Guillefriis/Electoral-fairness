# Electoral fairness

R scripts accompanying the research proposal *What explains confidence in electoral fairness among Vox voters? A survey experiment and interviews in Sevilla and Las Palmas*, by Guillermo Friis.

## Scripts

- [ElectoralFairness_EQI24_v2.3.R](2026_12_31%20ElectoralFairness_EQI24_v2.3.R): exploratory analysis of the Spanish sample of the 2024 European Quality of Government Index (EQI24), selection of provinces for the comparative qualitative analysis, and estimation of the required survey sample size.
- [SurveySimulation_v1.2.R](2026_12_31%20SurveySimulation_v1.2.R): script for analyzing the proposed survey, including replication of the EQI24 models among Vox voters and tests of the two experimental hypotheses concerning interpersonal trust and social endorsement. Simulated responses were used to develop the script.

## Data and analyses

The first script requires the EQI24 individual-level dataset (`qog_eqi_ind_24.csv`). It downloads the geographical boundaries from Eurostat's GISCO service for the provincial map. The second requires the survey response file (`2026_12_23_Simulated_Survey_Responses.csv` for the simulated dataset).

The scripts retain their original file paths. Adjust the working directory and input paths to your local setup. The required R packages are listed in each script. Input datasets and analysis outputs are not included in this repository.
