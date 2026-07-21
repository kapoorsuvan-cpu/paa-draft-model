# Week 2
This week, we'll build on our work from Week 1 to find how important each datapoint is for projecting a late-round pick's earnings potential. Unlike in Week 1, this week will require a good bit of consistent communication with the team.

See below for more info on this week's tasking.

## Modeling factor importance

Start by calling the ```build_dataset()``` function from last week's file. This will give us a clean data table with all contract info, college stats, recruiting data, etc. For more details, visit the ```week_1.md``` file. 

After building the datatable, work with the team to loop through every position group and model the correlation between a given data point and career earnings. Do this in a separate function. From there, build a new data table of the top 5 most important factors for every position and their level of correlation. It's up to you to figure out the optimal way to store this data.

For modeling, use ```cor()``` to find the correlation coefficient for each data point, and ```cor.test()``` to find p-values. Filter about correlations that have p-values of over ```.05```.

## Deliverable
The main deliverable for this week is a completed ```find_correlations.r``` file that includes function(s) that generate a table of the top 5 statistics for a correlation to higher earnings for every position. Make sure to work together!