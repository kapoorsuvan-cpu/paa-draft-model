# Week 3: June 10-16

Great job on your work for weeks 1 and 2! I've been very impressed with the progress you all have made. We've officially concluded **Stage 1** of the development process and are moving onto **Stage 2** this week. See below for a reminder of what state entails as well as this week's assignment.

## Timeline update

**Stage 1: Draft Study**: Weeks 1-2

**Stage 2: Modeling**: Weeks 3-5 <-- we are here

**Stage 3: Frontend**: Weeks 6-7

**Stage 4: Presentation**: Weeks 8-9

## Intro to Stage 2
In this stage, we'll turn the data we found in **Stage 1** into a flexible model that can project a given prospect's earnings potential in the NFL. We'll also prepare a report of the 5 most important factors for every position, as found in **Week 2**'s work.

## This week
This week is all about preparing our data to be modeled. We'll create `.rds` files to feed into our model starting next week (Week 4). 

Before beginning the main body of work for this week, we need to develop a report with the top 5 factors for each position group. For the positions you researched, add your findings to the [attached Google Sheet (click to access)](https://docs.google.com/spreadsheets/d/1xjx0hZUD1slqesUFgM11ulkQr9GUqkJwMWMOXLQHBFA/edit?usp=sharing). Fill out the template with the exact names of each category as well as a common language name (i.e. "Yards after Catch" or "Passer Rating").

Once all of those value are in, create vectors in `write_model_inputs.r` with the exact names of each category for every position. One vector per position group. From there, two functions should be developed:

### `verify_features`
This function should verify that the category names in the vectors are exact. It should check against the big dataset we developed in Week 1 (see `build_dataset.r`) to flag any potential misspellings to ensure safety.

### `build_position_file`
Our second function should read in a position abbreviation and build a data table including the performance of every player in a position group in each of the 5 categories we deemed to be important for that position. In addition to the values stored in the 5 columns we deemed to be important for that position, it should store the APY as a percentage of the cap as their second contract as well as whether the player earned a second contract. Thus, 7 columns should be stored for each player in the current position group. 

Note: before beginning the logic to build the table for each position, call `verify_features` to ensure name safety.

### Putting it all together

Once the above functions are complete, loop through each position group and call `build_position_file` on each. Once the data table has been generated, save it in a `.rds` file under the `model_inputs` folder. The naming convention for each file should be `pos_inputs.rds`, where `pos` is replaced by the abbreviation for each position.

## Keep up the great work!
