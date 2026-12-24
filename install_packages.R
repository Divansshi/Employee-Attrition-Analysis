# Installs the packages the scripts need, if they are missing
packages <- c("tidyverse", "skimr", "VIM", "coin", "rstatix", "ggpubr", "gridExtra",
              "broom", "randomForest", "rpart", "rpart.plot", "scales", "caret",
              "ggridges", "themis", "pROC")
missing <- setdiff(packages, rownames(installed.packages()))
if (length(missing) > 0) install.packages(missing, repos = "https://cloud.r-project.org")
