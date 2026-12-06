For these files, you will need to install and load library tidyverse, which will include dplyr and the functions used for the code. 
The file "run_analysis.R" runs codes that source functions from "Bike_Functions.R," "evaluation_functions.R," and "placement_functions.R" 
to create 4 png/csv files and store them into the "results" folder in this Github repository.

To run the file "run_analysis.R," you will first need to create a folder (in your laptop) named "R Final Project" that stores that contains the files 
"Bike_Functions.R," "evaluation_functions.R," "placement_functions.R", and "run_analysis.R"
Then, run 
> setwd("~/Desktop/R Final Project")
> source("run_analysis.R")
in the console in RStudio. This will generate a results folder (may take some time) that contains the four csv/png files:
"daily_simulation_result.csv," "paired_differences.png," "placement_summary.csv," and "served_request_boxplots.png"


NOTE: Sometimes, a error message may appear: 
Warning message:
In file(filename, "r", encoding = encoding) :
  cannot open file 'Bike_Functions.R': No such file or directory

In that case, go to your "Bike_Functions.R" file and edit the first line of code:

bike<-read.csv("sample_bike.csv")

and replace the file inside the parenthesis with the address of your dataset
