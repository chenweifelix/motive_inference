# Load libraries ----
library(tidyverse)
library(psych)
library(caret)

# Dem ------
df_dem = read_csv("S1/2-validation/data/dem/df_dem_codes.csv")

## ICC 
icc_dem_hedonic = ICC(df_dem %>% select(1:3))$results[2, ]
icc_dem_c_hedonic = ICC(df_dem %>% select(4:6))$results[2, ]
icc_dem_repu = ICC(df_dem %>% select(7:9))$results[2, ]
icc_dem_behav = ICC(df_dem %>% select(10:12))$results[2, ]

## F1 between coder 1 and model
prec_recall_dem_hedonic = confusionMatrix(as.factor(df_dem[[1]]), as.factor(df_dem[[2]]), mode = "prec_recall", positive="1")
prec_recall_dem_c_hedonic = confusionMatrix(as.factor(df_dem[[4]]), as.factor(df_dem[[5]]), mode = "prec_recall", positive="1")
prec_recall_dem_repu = confusionMatrix(as.factor(df_dem[[7]]), as.factor(df_dem[[8]]), mode = "prec_recall", positive="1")
prec_recall_dem_behav = confusionMatrix(as.factor(df_dem[[10]]), as.factor(df_dem[[11]]), mode = "prec_recall", positive="1")

## F1 between coder 2 and model
prec_recall_dem_hedonic_c2 = confusionMatrix(as.factor(df_dem[[3]]), as.factor(df_dem[[2]]), mode = "prec_recall", positive="1")
prec_recall_dem_c_hedonic_c2 = confusionMatrix(as.factor(df_dem[[6]]), as.factor(df_dem[[5]]), mode = "prec_recall", positive="1")
prec_recall_dem_repu_c2 = confusionMatrix(as.factor(df_dem[[9]]), as.factor(df_dem[[8]]), mode = "prec_recall", positive="1")
prec_recall_dem_behav_c2 = confusionMatrix(as.factor(df_dem[[12]]), as.factor(df_dem[[11]]), mode = "prec_recall", positive="1")

# Rep ------
df_rep = read_csv("S1/2-validation/data/rep/df_rep_codes.csv")

## ICC 
icc_rep_hedonic = ICC(df_rep %>% select(1:3))$results[2, ]
icc_rep_c_hedonic = ICC(df_rep %>% select(4:6))$results[2, ]
icc_rep_repu = ICC(df_rep %>% select(7:9))$results[2, ]
icc_rep_behav = ICC(df_rep %>% select(10:12))$results[2, ]

## F1 between coder 1 and model
prec_recall_rep_hedonic = confusionMatrix(as.factor(df_rep[[1]]), as.factor(df_rep[[2]]), mode = "prec_recall", positive="1")
prec_recall_rep_c_hedonic = confusionMatrix(as.factor(df_rep[[4]]), as.factor(df_rep[[5]]), mode = "prec_recall", positive="1")
prec_recall_rep_repu = confusionMatrix(as.factor(df_rep[[7]]), as.factor(df_rep[[8]]), mode = "prec_recall", positive="1")
prec_recall_rep_behav = confusionMatrix(as.factor(df_rep[[10]]), as.factor(df_rep[[11]]), mode = "prec_recall", positive="1")

## F1 between coder 2 and model
prec_recall_rep_hedonic_c2 = confusionMatrix(as.factor(df_rep[[3]]), as.factor(df_rep[[2]]), mode = "prec_recall", positive="1")
prec_recall_rep_c_hedonic_c2 = confusionMatrix(as.factor(df_rep[[6]]), as.factor(df_rep[[5]]), mode = "prec_recall", positive="1")
prec_recall_rep_repu_c2 = confusionMatrix(as.factor(df_rep[[9]]), as.factor(df_rep[[8]]), mode = "prec_recall", positive="1")
prec_recall_rep_behav_c2 = confusionMatrix(as.factor(df_rep[[12]]), as.factor(df_rep[[11]]), mode = "prec_recall", positive="1")

# Self ------
# Due to person issue, coder 2 could not code self data
df_self = read_csv("S1/2-validation/data/self/df_self_codes.csv")

## ICC
icc_self_hedonic = ICC(df_self %>% select(1, 2))$results[2, ]
icc_self_c_hedonic = ICC(df_self %>% select(3, 4))$results[2, ]
icc_self_repu = ICC(df_self %>% select(5, 6))$results[2, ]
icc_self_behav = ICC(df_self %>% select(7, 8))$results[2, ]


## F1 between coder 1 and model
prec_recall_self_hedonic = confusionMatrix(as.factor(df_self[[1]]), as.factor(df_self[[2]]), mode = "prec_recall", positive="1")
prec_recall_self_c_hedonic = confusionMatrix(as.factor(df_self[[3]]), as.factor(df_self[[4]]), mode = "prec_recall", positive="1")
prec_recall_self_repu = confusionMatrix(as.factor(df_self[[5]]), as.factor(df_self[[6]]), mode = "prec_recall", positive="1")
prec_recall_self_behav = confusionMatrix(as.factor(df_self[[7]]), as.factor(df_self[[8]]), mode = "prec_recall", positive="1")


# Overall desc ----

## ICC
cat(
    paste0(
        "\nMean ICC: ", 
        ls() %>% str_subset("icc") %>% map(~get(.x)) %>% map(~.$ICC) %>% unlist() %>% mean() %>% round(3),
        ", SD ICC: ",
        ls() %>% str_subset("icc") %>% map(~get(.x)) %>% map(~.$ICC) %>% unlist() %>% sd() %>% round(3), 
        "; \n"
        ))

## F1 
cat(
    paste0(
        "Mean F1: ", 
         ls() %>% str_subset("prec") %>% map(~get(.x)) %>% map(~.x$byClass["F1"]) %>% unlist() %>% mean(na.rm=TRUE) %>% round(3), 
         ", SD F1: ", 
         ls() %>% str_subset("prec") %>% map(~get(.x)) %>% map(~.x$byClass["F1"]) %>% unlist() %>% sd(na.rm=TRUE) %>% round(3))
         )
