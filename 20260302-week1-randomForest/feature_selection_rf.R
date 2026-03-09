### Library --- 
### 

library(ggplot2)
library(MASS)
library(patchwork)
library(tidymodels)
library(janitor)
library(tidyverse)


set.seed(13597322) 

n_row <- 500                                              # Parameters of data
n_col <- 101
mu <- rep(0, n_col)
Sigma <- matrix(0.02, nrow = n_col, ncol = n_col)
Sigma[1:10, n_col] <- 0.3
Sigma[n_col, 1:10] <- 0.3
diag(Sigma) <- 1

my_data <- mvrnorm(n = n_row,                             # Create data
                   mu = mu,
                   Sigma = Sigma)
my_data <- as.data.frame(my_data)
colnames(my_data) <- paste0("x", 1:n_col)
colnames(my_data)[n_col] <- "y"
my_data <- round(my_data, 2)

round(cor(my_data), 2)                                    # Correlations in data
round(cor(my_data), 2)[ , ncol(my_data)]                  # Correlations with target

summary(lm(y ~ ., data = my_data))                        # Estimate regression model


##### Select predictors using random forest #####



model_rf <- rand_forest(mode = "regression") |> 
    set_engine("randomForest",importance = TRUE) |> 
    fit(y ~ ., data = my_data) 

variable_importance_tbl <- model_rf$fit |> 
    randomForest::importance() |> 
    as_tibble(rownames = 'variables') |> 
    clean_names()



ggp_IncMSE <-variable_importance_tbl |> 
    dplyr::select(variables,percent_inc_mse) |> 
    arrange(desc(percent_inc_mse)) |> 
    head(n = 10) |> 
    mutate(variables = as_factor(variables) |> fct_rev()) |> 
    ggplot(                           # Draw %IncMSE importance
           aes(x = variables,
               y = percent_inc_mse,
               fill = variables)) +
    geom_col() +
    coord_flip() +
    scale_y_discrete() + 

        labs(y = "%IncMSE", x = NULL) +
    theme_minimal(base_size = 14)
    




ggp_IncNodePurity <-variable_importance_tbl |> 
    dplyr::select(variables,inc_node_purity) |> 
    arrange(desc(inc_node_purity)) |> 
    head(n = 10) |> 
    mutate(variables = as_factor(variables) |> fct_rev()) |> 
    ggplot(                           # Draw %IncMSE importance
        aes(x = variables,
            y = inc_node_purity,
            fill = variables)) +
    geom_col() +
    coord_flip() +
    scale_y_discrete() + 
    
    labs(y = "IncNodePurity", x = NULL) +
    theme_minimal(base_size = 14)


(ggp_IncMSE / ggp_IncNodePurity) +                        # Combine plots
    plot_annotation(title = "Random Forest Variable Importance",
                    theme = theme(plot.title = element_text(size = 20)))




##### Select predictors for categorical target variable #####


my_data_cat <- my_data                                    # Duplicate data



my_data_cat$y <- cut(my_data_cat$y,                       
                     breaks = quantile(my_data_cat$y, probs = seq(0, 1, 0.25)),
                     include.lowest = TRUE,
                     labels = c("A", "B", "C", "D"))


my_data_cat |> 
    dplyr::select(y) |> 
    tabyl(y)



model_rf_cat <- rand_forest(mode = "classification") |> 
    set_engine("randomForest",importance = TRUE) |> 
    fit(y ~ ., data = my_data_cat) 



variable_importance_tbl <- model_rf_cat$fit |> 
    randomForest::importance() |> 
    as_tibble(rownames = 'variables') |> 
    clean_names()



ggp_pred_MeanDecreaseAccuracy <-variable_importance_tbl |> 
    dplyr::select(variables,mean_decrease_accuracy) |> 
    arrange(desc(mean_decrease_accuracy)) |> 
    head(n = 10) |> 
    mutate(variables = as_factor(variables) |> fct_rev()) |> 
    ggplot(                           # Draw %IncMSE importance
        aes(x = variables,
            y = mean_decrease_accuracy,
            fill = variables)) +
    geom_col() +
    coord_flip() +
    scale_y_discrete() + 
    
    labs(y = "MeanDecreaseAccuracy", x = NULL) +
    theme_minimal(base_size = 14)





ggp_pred_MeanDecreaseGiniy <-variable_importance_tbl |> 
    dplyr::select(variables,mean_decrease_gini) |> 
    arrange(desc(mean_decrease_gini)) |> 
    head(n = 10) |> 
    mutate(variables = as_factor(variables) |> fct_rev()) |> 
    ggplot(                           # Draw %IncMSE importance
        aes(x = variables,
            y = mean_decrease_gini,
            fill = variables)) +
    geom_col() +
    coord_flip() +
    scale_y_discrete() + 
    
    labs(y = "pred_MeanDecreaseGini", x = NULL) +
    theme_minimal(base_size = 14)


(ggp_pred_MeanDecreaseAccuracy / ggp_pred_MeanDecreaseGiniy) +                        # Combine plots
    plot_annotation(title = "Random Forest Variable Importance",
                    theme = theme(plot.title = element_text(size = 20)))





#### Exercises #### 
#### 
library(fs)

path <- fs_path('data')

my_houses_tbl <- read_csv(path / 'house_prices.csv') |> 
    clean_names()


my_houses_tbl <- my_houses_tbl |> 
    select(-id,-lot_frontage,-mas_vnr_area,-garage_yr_blt)


my_houses_tbl <- my_houses_tbl |> 
    select(where(~ !any(is.na(.)))) |> 
    mutate(across(where(is.character), as.factor))




summary(lm(sale_price ~ ., data = my_houses_tbl)) 



# term             estimate std.error statistic  p.value
# roof_matlWdShngl 726433.   34138.       21.3  3.23e-86
# roof_matlCompShg 648956.   32899.       19.7  8.50e-76
# roof_matlTar&Grv 654192.   37821.       17.3  2.24e-60
# roof_matlWdShake 629042.   36618.       17.2  1.19e-59
# roof_matlRoll    650090.   41487.       15.7  9.68e-51
# roof_matlMembran 735666.   47607.       15.5  1.67e-49
# roof_matlMetal   695568.   47020.       14.8  8.17e-46
# x2nd_flr_sf          70.0      5.24     13.4  2.87e-38
# x1st_flr_sf          55.1      5.32     10.4  3.01e-24
# bsmt_fin_sf1         37.1      4.41      8.41 1.08e-16



model_rf_salePrice <- rand_forest(mode = "regression") |> 
    set_engine("randomForest",importance = TRUE) |> 
    fit(sale_price ~ ., data = my_houses_tbl) 

variable_importance_sale_price_tbl <- model_rf_salePrice$fit |> 
    randomForest::importance() |> 
    as_tibble(rownames = 'variables') |> 
    clean_names()



ggp_IncMSE <-variable_importance_sale_price_tbl |> 
    dplyr::select(variables,percent_inc_mse) |> 
    arrange(desc(percent_inc_mse)) |> 
    head(n = 10) |> 
    mutate(variables = as_factor(variables) |> fct_rev()) |> 
    ggplot(                           # Draw %IncMSE importance
        aes(x = variables,
            y = percent_inc_mse,
            fill = variables)) +
    geom_col() +
    coord_flip() +
    scale_y_discrete() + 
    
    labs(y = "%IncMSE", x = NULL) +
    theme_minimal(base_size = 14)





ggp_IncNodePurity <-variable_importance_sale_price_tbl |> 
    dplyr::select(variables,inc_node_purity) |> 
    arrange(desc(inc_node_purity)) |> 
    head(n = 10) |> 
    mutate(variables = as_factor(variables) |> fct_rev()) |> 
    ggplot(                           # Draw %IncMSE importance
        aes(x = variables,
            y = inc_node_purity,
            fill = variables)) +
    geom_col() +
    coord_flip() +
    scale_y_discrete() + 
    
    labs(y = "IncNodePurity", x = NULL) +
    theme_minimal(base_size = 14)


(ggp_IncMSE / ggp_IncNodePurity) +                        # Combine plots
    plot_annotation(title = "Random Forest Variable Importance",
                    theme = theme(plot.title = element_text(size = 20)))






    