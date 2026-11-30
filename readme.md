# Motive inferences of online outrage are biased by partisanship and associated with willingness to have cross-partisan conversations

This repository contains the data and analysis code for the paper "Motive inferences of online outrage are biased by partisanship and associated with willingness to have cross-partisan conversations" by [Chen-Wei Yu](https://chenweifelix.github.io/) and [William Brady](https://williamjbrady.com/).

The repository is organized by study (S1–S4). Within each study folder, there are subfolders for each analsysis. Within each analysis folder, there are subfolder for analytic script (in R or Python), and if applicable, folders for data, figure, and output. 

The folder `meta_pooled_effect` contains code to generate the forest plot that pools the effect sizes of partisan-biased motive inferences for contra-hedonic and behavioral motives across studies.

# Package dependencies

## R (version 4.4.1)

| Package     | Version   |
|-------------|-----------|
| tidyverse   | 2.0.0     |
| psych       | 2.5.6     |
| caret       | 7.0.1     |
| lme4        | 1.1.37    |
| emmeans     | 1.11.1    |
| rstatix     | 0.7.2     |
| hausekeep   | 0.0.0.9003|
| parameters  | 0.26.0    |
| lmerTest    | 3.1.3     |
| huxtable    | 5.6.0     |
| ggpubr      | 0.6.0     |
| brms        | 2.22.0    |
| waldo       | 0.6.1     |
| writexl     | 1.5.4     |

---

## Python (version 3.12.3)

| ImportName        | DistributionName   | Version                |
|-------------------|--------------------|------------------------|
| bertopic          | bertopic           | 0.16.4                 |
| math              | math               | builtin (Python 3.12)  |
| matplotlib        | matplotlib         | 3.9.2                  |
| numpy             | numpy              | 1.26.4                 |
| pandas            | pandas             | 2.2.2                  |