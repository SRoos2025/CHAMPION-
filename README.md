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
