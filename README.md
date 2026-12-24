<p align="center">
  <img src="https://capsule-render.vercel.app/api?type=waving&color=F8A5C2&height=160&section=header&text=Employee%20Attrition%20Analysis&fontSize=40&fontColor=ffffff&fontAlignY=36&desc=What%20do%20employees%20who%20leave%20have%20in%20common%3F&descSize=16&descAlignY=58" />
</p>

<p align="center">
  <img src="https://img.shields.io/badge/R-4.3+-276DC3?style=for-the-badge&logo=r&logoColor=white" />
  <img src="https://img.shields.io/badge/tidyverse-2.0-1A162D?style=for-the-badge&logo=tidyverse&logoColor=white" />
  <img src="https://img.shields.io/badge/caret-modelling-F8A5C2?style=for-the-badge" />
</p>

<p align="center">
  A group project in R that cleans a messy HR dataset, then tests how pay, satisfaction, career growth and work demands relate to employees leaving.
</p>

---

## 📸 Overview

<p align="center">
  <img src="outputs/figures/overview.png" alt="Bar charts of the share of employees who left, by number of low satisfaction ratings, monthly income, job level and overtime" width="880" />
</p>

<p align="center">
  <sub>Share of employees who left. It was highest for people with the lowest pay, at the lowest job level, working overtime or unhappy with several parts of their job. The data is fictional.</sub>
</p>

---

## ✨ What it does

<table>
  <tr>
    <td width="50%" valign="top">
      <h3>🙂 Satisfaction</h3>
      <ul>
        <li>Job, environment and relationship satisfaction, and work-life balance</li>
        <li>Logistic regression, Wilcoxon tests and a random forest</li>
      </ul>
    </td>
    <td width="50%" valign="top">
      <h3>💰 Compensation</h3>
      <ul>
        <li>Monthly income, daily rate, salary hike and stock options</li>
        <li>Mann-Whitney U and chi-square tests with effect sizes, then logistic regression</li>
      </ul>
    </td>
  </tr>
  <tr>
    <td width="50%" valign="top">
      <h3>📈 Career growth</h3>
      <ul>
        <li>Job level, job involvement, years since promotion and training</li>
        <li>Logistic regression compared with a decision tree</li>
      </ul>
    </td>
    <td width="50%" valign="top">
      <h3>⏰ Work demands</h3>
      <ul>
        <li>Overtime, commuting distance, years with a manager and past employers</li>
        <li>Logistic regression compared with a random forest, using SMOTE for the uneven classes</li>
      </ul>
    </td>
  </tr>
</table>

---

## 📊 What we found

After cleaning there were 1,971 employees, and 308 of them (15.6%) had left.

| Factor | Who left more | p-value |
|---|---|---|
| **Overtime** | 25.6% of people working overtime, 11.6% of the rest | < 0.001 |
| **Job level** | 23.7% at the lowest level, 5.7% at the highest | < 0.001 |
| **Monthly income** | Leavers' median was 3,912, against 5,171 for people who stayed | < 0.001 |
| **Years with current manager** | Leavers' median was 2 years, against 3 | < 0.001 |
| Stock options | 22.2% at the highest level and 21.4% with none, but 7.5% at the medium level | < 0.001 |
| Environment satisfaction | Less satisfied people | < 0.001 |
| Job satisfaction | Less satisfied people | 0.002 |
| Work-life balance | People with a worse balance | 0.010 |
| Salary hike, past employers, relationship satisfaction | No clear difference | 0.40 or higher |

Stock options surprised us. We expected people with more of them to stay, but the highest level had the highest rate of leaving. Only 108 people are in that group.

### Predicting who leaves

None of the models is good enough to use on real people. An AUC of 0.5 is the same as guessing.

| Variables used | Best model | AUC |
|---|---|---|
| Work demands | Logistic regression | 0.66 |
| Career growth | Logistic regression | 0.64 |
| Compensation | Logistic regression | 0.63 |

The compensation model got 84.4% accuracy by predicting that nobody would leave, so accuracy alone says very little here.

---

## 💰 My part: compensation

I tested whether people who left were paid less or rewarded differently from people who stayed.

<p align="center">
  <img src="outputs/figures/compensation_charts.png" alt="Box plots of monthly income, daily rate and salary hike for people who left and stayed, and a bar chart of attrition by stock option level" width="800" />
</p>

<p align="center">
  <sub>Pay and stock options for people who left (Yes) and stayed (No). Monthly income shows the clearest gap, and the salary hike charts look almost the same.</sub>
</p>

| Variable | Test | p-value | Effect size |
|---|---|---|---|
| **Monthly income** | Mann-Whitney U | < 0.001 | Cohen's d = 0.34 (small) |
| Daily rate | Mann-Whitney U | 0.037 | Cohen's d = 0.13 (negligible) |
| Salary hike | Mann-Whitney U | 0.670 | Cohen's d = 0.01 (negligible) |
| Stock option level | Chi-square | < 0.001 | Cramér's V = 0.16 (small) |

Monthly income mattered most. The size of someone's last raise made no difference, which suggests looking at base pay first.

---

## ⚙️ How it works

```mermaid
flowchart LR
    A[(Raw HR data)] --> B[Fix stray characters,<br/>mixed yes/no values<br/>and invalid scores]
    B --> C[Drop rows with no<br/>attrition value]
    C --> D[Fill gaps with<br/>k-nearest neighbours]
    D --> E[Satisfaction]
    D --> F[Compensation]
    D --> G[Career growth]
    D --> H[Work demands]
```

- **Filling gaps.** Missing values are estimated from the five most similar employees. Rows with no attrition value are dropped, since that is the outcome being studied.
- **Non-parametric tests.** The pay variables failed the Shapiro-Wilk normality check, so groups are compared with Mann-Whitney U instead of a t-test.
- **Row check.** The columns are cleaned in two halves and joined at the end. Our first version joined some rows to the wrong employees, which hid the overtime effect (p = 0.07). The script now stops if the halves don't match.

---

## 🗃️ Data

The dataset has 2,000 employees and 35 columns. It looks like an extended version of IBM's [HR attrition dataset](https://www.kaggle.com/datasets/pavansubhasht/ibm-hr-analytics-attrition-dataset), which is fictional. It was given out for the module, so it isn't in this repo. [data/README.md](data/README.md) says what the scripts expect.

### ⚠️ Limits

- The tests show which factors go with leaving. They don't show that a factor caused it.
- Each objective looks at its own four variables, so the results don't control for the other twelve.
- The last 530 rows aren't in IBM's file. In those rows income and overtime have no link with leaving, so the effects come from the first 1,470.

---

## 🧰 Tech stack

| Layer | Tools |
|---|---|
| **Cleaning** | tidyverse, `VIM` (k-nearest neighbours) |
| **Statistics** | base R, `rstatix`, `coin`, `broom` |
| **Models** | `caret`, `rpart`, `randomForest`, `themis` (SMOTE), `pROC` |
| **Charts** | `ggplot2`, `ggpubr`, `gridExtra`, `ggridges`, `rpart.plot` |

---

## 🚀 Run it locally

You need R 4.3 or later and the dataset, which isn't included (see [data/README.md](data/README.md)).

```bash
git clone https://github.com/Divansshi/Employee-Attrition-Analysis.git
cd Employee-Attrition-Analysis
Rscript install_packages.R
./run_all.sh
```

Charts are saved to `outputs/figures/` and the printed results to `outputs/`.

<details>
<summary><b>📁 Project structure</b></summary>

<br/>

```
R/
  01_data_cleaning.R   cleans the raw file, run this first
  02_satisfaction.R    objective 1
  03_compensation.R    objective 2
  04_career_growth.R   objective 3
  05_work_demands.R    objective 4
  06_overview_chart.R  the chart at the top of this page
data/                  put the dataset here (git-ignored)
outputs/               charts and printed results
install_packages.R     installs missing packages
run_all.sh             runs everything in order
```

</details>

---

## 👥 Team

Built by Group 11 for the Programming for Data Analysis module at Asia Pacific University.

| Member | Part |
|---|---|
| **Divansshi Mukunthan** ([@Divansshi](https://github.com/Divansshi)) | Compensation analysis, data description, overall discussion and recommendations |
| **Anisha Wong Yu Xin** | Satisfaction analysis, limitations |
| **Mak Wei Lin** | Career growth analysis, data cleaning |
| **Tang Yong Heng** | Work demands analysis, data import and cleaning |

---

## 🔭 What's next

- [ ] Put all 16 variables in one model, to see which still matter together
- [ ] Use cross-validation for every model instead of a single train/test split

---

<p align="center">
  <a href="https://www.linkedin.com/in/divansshiii">LinkedIn</a> · <a href="https://github.com/Divansshi">GitHub</a>
</p>

<p align="center">
  <img src="https://capsule-render.vercel.app/api?type=waving&color=F8A5C2&height=100&section=footer" />
</p>
