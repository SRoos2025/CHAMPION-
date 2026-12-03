The primary aim of this study is to evaluate whether high-volume hemodiafiltration reduces all-cause mortality. 
The secondary aim is to assess cause-specific mortality. 
Other aims include assessing all-cause and cause-specific hospitalizations, as well as cumulative length of hospital stay and the dose–response relationship between convection volume in hemodiafiltration and the outcomes.


The studyprotocol for this study has been published and can be accessed: doi: 10.1186/s12882-026-05315-z
There were some deviations to this protocol, which will be described in the supplemental of the final article.
Here, the analytical steps of each script are summarized. Detailed annotations of how this is coded can be found in the scripts themselves.

Clone-censor weight approach: 
**Script 0-v2-datacleaning trialemulation**
In this script, the in- and exclusion criteria to derive the cohort are applied. Additionally, the dataset containing details about the dialysis treatments is combined with the data that contains events (deaths and hospitalizations). Cause specific hospitalizations are defined here according to the ICD codes. Vascular access is recoded as catheter (which can be 1 or 0 for AV access)

**Script 1-v2-labdata-preparation**
The goal of script is to select last lab measurement to add this to the created dataset in script 0, called combined mortality event. This is needed to define the time of censoring later (if no event happens, we take their last observed date, which can be a labaratory measurement, or any other contact moment). This will then be adminstrative censoring.

**Script 2-v2-comorbid derivation**
The goal of script is to get the baseline Charlson comorbidity Index (CCI) as a time-fixed confounder for the weighting procedure. It is also displayed in the baseline characteristics table. This has to be calculated from the comorbidity dataset containing ICD 10 codes and their timing. Each comorbidity before the first dialysis day or noted within maximum 5 days after dialysis initiation is considered baseline comorbidity. We also define the cause of kidney failure for the baseline table and we make a categorical variable for eduction. The cause of kidney failure will only be used for the baseline table.

**Script 3-v2-hdf-clone**
In this script the censor time and censoring reason are defined for both the standard HDF and the high volume HDF strategy. Additionally, the cause specific mortality is defined here based on ICD codes.
The following flow-chart is used, both for HD clone and HDF clone respectively (click on the image for a higher resolution):
<img width="795" height="347" alt="image" src="https://github.com/user-attachments/assets/1bb8f970-bc80-4fc6-8d78-12398bbb3f7c" />

NOTE: we also select the covariates related to the dialysis treatments here. These are also used for the IPCW. We weight each 14 days within the grace period. Afterwards, each year. We assume that covariates measured at last 14 days ago are still relevant for the weighting. For example, if patient had dialysis with AV access 14 days before the weighting and afterwards it is always missing, this value is carried forwards. If the last value was longer ago, it has to be imputed (which will happen in script 11).

**Script 4-hdf-labdata-ccw**
In this script the laboratory covariates used for weighting are selected. The same as script 3 also applies for laboratory data, values within 14 days of the weighting are considered relevant, so if they are missing at the weighting moment the most recent lab data within 14 days before the weighting moment are carried forward. Otherwise they have to be imputed as well.

**Script 5-v2-complete-cohort-hdf**
This is a short script. Goal is simply to combine dialysis data from script 3 for hdf clone with lab data as created in script 4 for hdf clone

**Script 6-v2-hospdays-hdf**
The goal is to add total days of hospitalization (hospitalizations that occur BEFORE censoring takes place for HDF clone).
NOTE: it can occur that a hospitalization starts before the time of censoring but it continues until after the censor time. In that case, to determine the length, we take the start of the hospitalization until the censor time as the total length. We expect all hospitalizations to be registered and set them to 0 if they are all missing. This is not imputed.

**Script 7-v2-HD-clone until 10-v2hospdays-HD**
These are the same as script 3-6 but now for HD clone/treatment strategy.

**Script 11-v2-imputation**
Missing covariates that are needed for the weighting are imputed longitudinally. See script for details, and which auxilliary covariates predictive for the missing values and the outcome, are used.
NOTE: we only impute the clone of each ID with the longest follow-up. Both clones only differ in censor time and reason. Later we create a stacked database where both clones are combined. The clone with shorter follow-up can simply be created by cutting the rows beyond the censor time of that clone.
NOTE: some patients do not have data on their first dialysis day (as we select patients within 14 days after dialysis initiation). This means they only have "visit/weighting moment" 1. However, this is also the data we assume for them for baseline. So for these cases, we duplicate visit 1 to visit 0. That is, for patients who initiated dialysis after day 0, but before day 14, we assume the same covariates for their day 0 (which is in our data unobserved for that individual).

**Script 12-v2-ipcw**
In this script, we start by preparing the dataset some more for IPCW. We create a database which is ready for time varying cox, so observation intervals with at the last row an indicator for their outcome which can be 0 or 1. We also make indicators for each row if artificial censoring for treatment strategy of informative censoring occured. NOTE: for cause specific outcomes such as cardiac mortality, other forms of mortality are competing risks for that event and should also be included in informative censoring for that outcome. 
We perform different weighting strategies for each outcome, different approaches to reduce extreme weights. We add all these weights to the same dataset so we can easily inspect covariate balance in the next script, which weighting method has the best empirical balance.

**Script 13-v2-inspection-weights**
In this script we make love plots en density plots for each weighting method for each outcome so we can inspect which one gives empirical balance best. NOTE: we do this on the first imputed set only but consequently for each method.

**Script 14-v2-analysis-ccw-bootstrap**
In this script we perform the cox models on the dataset with all the weights as created in 12, to determine the confidence interval we bootstrap the unweighted dataset. Within the bootstrap, this data is weighted again for each bootstrap. The 2.5% and 97.5% of all these new bootstrapped estimates is then our confidence interval. WE also calculate Restricted Mean Survival Time RMST and the survival curve data.

**Weighting results**
In this folder, the weighting results can be downloaded as a zipfile for the outcomes not included in the supplemental file of the final publication. 
Under both standard and high volume, we can find mortality and hospitalization with the respective zipfiles.

