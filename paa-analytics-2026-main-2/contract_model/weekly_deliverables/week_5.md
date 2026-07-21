# Week 5: June 24-30

We're in the final week of ```Stage 2```! Read below for this week's deliverables.

This week is all about making our data interactive. So far, we've developed out second contract likelihood and APY models. Now, it's time to make it possible for users to type in the name of a current college football player and see his projections according to the aforementioned models. This task can be broken into 2 main steps:

## 1. Pull and format college stats
There are 2 subtasks here. The first is to get the player name from user input and format it correctly. Names should be cleaned to all lowercase and all suffixes (i.e. III, Jr. Sr., etc.) should be removed. Next, the program should match the inputted name across the database of current college players, and the player's stats should be returned (scaled per game). Ensure that column names don't change.

## 2. Load the correct model and generate predictions
Based on the position of the given player, load the correct ```.rds``` file from the ```model_outputs``` folder and run the built-in R ```predict()``` function. Convert the output from salary cap output from a percentage to actual dollars using the current salary cap. Hit: R's ```readRDS()``` function will be helpful.

At the end of this week, we'll have a fully interactive model to conclude ```Stage 2```! We're almost at the finished line; keep up the great work!

**Be sure to write your code for this week in ```project.earnings.r```**


