library(tidyplots)
library(pwr)
library(tidyverse)

##### Specify input quantities #####

my_d <- seq(0.1,1,0.1)                                             # Cohen's d effect size
my_sig.level <- 0.05                                    # Significance level
my_power <- 0.8                                # Desired power



##### Conduct power analysis #####

power_analysis <- function(alpha_value){
 power_report <- pwr.t.test(d = alpha_value,                           # Apply pwr.t.test()
               sig.level = my_sig.level,
               power = my_power,
               type = "two.sample",
               alternative = "two.sided")
 
 return(broom::tidy(power_report) |> 
        mutate(alpha = alpha_value)
        ) 
     
    
    
}



my_pa <- purrr::map_df(my_d, power_analysis)


my_pa <- my_pa |> 
    rename(c('n_per_group' = 'n')) |> 
    mutate(alpha  = as_factor(alpha))



my_pa |> 
    tidyplot(x = alpha, y = n_per_group) |> 
    add_sum_bar(dodge_width = 0.5,) |>
    add_data_labels(label = n_per_group |> scales::number(),
                          label_position = "above"
                          ) |> 
    adjust_x_axis_title("Effect Size (Cohen's d)") |>
    adjust_size(overall_width = 200,overall_height = 200) |> 
    adjust_y_axis_title("Required Sample Size per Group") |>
    add_title("Required Sample Size per Group by Effect Size") 




### Exercise -----


my_d <- 0.3                                             
my_sig.level <- 0.05                                    
my_power <- 0.9       

power_analysis_1 <- power_analysis(my_d)



power_analysis_2 <- pwr.t.test(d = 0.5,                           
                     sig.level = 0.1,
                     power = 0.8,
                     type = "two.sample",
                     alternative = "two.sided") |> 
    broom::tidy()


power_analysis_2


pwr.t.test(d = 0.2,                                     # One sample t-test
           sig.level = 0.05,
           power = 0.8,
           type = "one.sample",
           alternative = "two.sided") |> 
    broom::tidy()
