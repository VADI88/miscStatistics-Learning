##### Install & load packages #####

library(ggplot2)
library(tidyplots)

##### Example data #####

data(animals)                                            


##### Scatter plots #####

animals |> 
    tidyplot(x = size , y = speed) |> 
    add_data_points(color = 'green',size = 2, alpha = 0.5 ) |> 
    add_curve_fit(method = 'lm') |> 
    adjust_size(width = 200,height = 200)



animals |> 
    tidyplot(x = size , y = speed,color = family) |> 
    add_data_points(size = 2, alpha = 0.5 ) |> 
    adjust_size(width = 200,height = 200)

### GGPLOT VERSION #### 

animals |> 
    ggplot(aes(x = size , y = speed, color = family)) + 
    geom_point()

##### Bar charts #####


animals |>                                                  
    tidyplot(x = family, y = speed) |> 
    add_mean_bar(alpha = 0.5) |> 
    add_sem_errorbar()


animals |>                                                
    tidyplot(x = family, y = speed, color = family) |> 
    add_mean_bar(alpha = 0.5) |> 
    add_sem_errorbar() |> 
    adjust_size(width = 200,height = 200)



##### Box plots #####


animals |>                                                  
    tidyplot(x = family, y = speed) |> 
    add_boxplot() |> 
    add_test_pvalue(ref.group = 1) |> ### Comparing the test statistics from group 1 
    adjust_size(width = 150,height = 150)




##### Violin plots #####


my_tp <- animals |>                                         
    tidyplot(x = family, y = speed, color = family) |> 
    add_violin() |>
    add_data_points_beeswarm() |> 
    adjust_size(width = 150,height = 150)


my_tp

my_tp |>                                                    # Adjust colors
    adjust_colors(colors_discrete_metro)


#### Exercises #### 
#### 
data("climate")


### 1.0 TREND min_temperature VS max_temperature

climate |> 
    tidyplot(x = min_temperature, y = max_temperature) |> 
    add_data_points() |> 
    adjust_size(width = 150,height = 150)


### 2.0 EXTENDING A TREND With method = "loess", color = "red", and fill = "purple".

climate |> 
    tidyplot(x = min_temperature, y = max_temperature) |> 
    add_data_points() |> 
    add_curve_fit(method = 'loess', color='red', fill='purple') |> 
    adjust_size(width = 150,height = 150)



### 3.0 Boxplot A TREND With avg_temperature per month
### 

climate |> 
    tidyplot(x = month, y = avg_temperature) |> 
    add_boxplot() |> 
    adjust_size(width = 150,height = 150)



### 4.0 Adding ref.group = 8 and lab.size = 1.5 
### 

climate |> 
    tidyplot(x = month, y = avg_temperature) |> 
    add_boxplot() |> 
    add_test_pvalue(ref.group = 8, label.size = 1.5) |> 
    adjust_size(width = 250,height = 150)



### 5.0 Heatmap avg_temperature between month and year 

climate |> 
    tidyplot(x = month, y = year , color = avg_temperature) |> 
    add_heatmap() |> 
    adjust_size(width = 150,height = 100)



### 6.0 Adjusting the colors 
### 


climate |> 
    tidyplot(x = month, y = year , color = avg_temperature) |> 
    add_heatmap( rasterize = TRUE, rasterize_dpi = 300 ) |> 
    adjust_colors(colors_continuous_inferno) |> 
    adjust_size(width = 100,height = 100)


