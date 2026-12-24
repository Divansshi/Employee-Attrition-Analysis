# Data

Put the dataset here as `employee_attrition.csv`. It isn't in the repo because it was given out for a university module.

It has 2,000 rows and 35 columns, one row per employee, with missing values, stray `?` and `_` characters and mixed spellings of yes and no. It looks like an extended version of IBM's fictional [HR attrition dataset](https://www.kaggle.com/datasets/pavansubhasht/ibm-hr-analytics-attrition-dataset). The pay figures in the first 1,470 rows match IBM's file wherever they weren't changed, and the last 530 rows aren't in it.

`R/01_data_cleaning.R` writes the cleaned version to this folder as `employee_attrition_cleaned.csv`. Git ignores both files.
