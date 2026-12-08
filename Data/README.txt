R FOR DATA MANAGEMENT TRAINING - LEARNER DATA

This package contains deliberately structured training datasets for the practical R course.

FILES
-----
01_census_data.csv
  Census-level data. Census_date contains deliberately inconsistent date formats for cleaning practice.

02_mfs_data.csv
  Mobile Field Site data for participants who progressed to MFS/reception activities.

03_sputum_eligible_data.csv
  Symptom/CXR/sputum eligibility data.

04_sputum_results_long.csv
  S1 and S2 sputum collection and GeneXpert results combined into ONE LONG-FORMAT file.
  - pin: participant identifier
  - sputum_sample: identifies whether the row is S1 or S2
  - the remaining columns have common names with the S1_/S2_ prefixes removed
  - fields that existed for only S1 or only S2 are blank for the other specimen type

LONG-FORMAT IDEA
----------------
Instead of one set of S1 columns and another set of S2 columns, each specimen occupies a separate row.
A participant may therefore have two rows in 04_sputum_results_long.csv:

  pin   sputum_sample   GXP_Test_ResultTxt
  13    S1              ...
  13    S2              ...

This makes the file useful for teaching filtering, grouping, pivoting, joins and repeated-measures-style data structures.

LINKING KEY
-----------
Use pin to link the datasets.

NOTE
----
These files are for training purposes. Some values and formats were deliberately made inconsistent to support cleaning exercises.
