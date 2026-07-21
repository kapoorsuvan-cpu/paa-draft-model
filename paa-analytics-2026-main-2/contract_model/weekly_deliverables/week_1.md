# Week 1: May 26-June 1
Read below for this week's deliverables.

## Weekly goal
Using R, create a data table for players drafted in Rounds 5-7 from 2015-2020 that includes their college stats, draft information, recruiting information, and contract data. This will require pulling data from multiple R packages and combining it. Write your code in the ```build_dataset.r``` file. See below for more details.

## 1. Clean data
Since we'll be pulling data from multiple sources, naming conventions for players could be different across each source. Design a function to clean the player's name by setting it to all lowercase, removing special characters, removing suffixes, etc. It should look something like:
```r
clean_name <- function(name) {
    #code here
}
```

## 2. Pull draft data
Load all draft picks in Rounds 5-7 from 2015-2020 through the ```nflreadr::load_draft_picks()``` function. Only keep the columns you think are necessary, but at least the name, position, draft year, round, and pick number should be included. Make sure to call ```clean_name()``` on each name.

## 3. Pull contract data
Using the ```nflreadr``` R package, pull every player's inflated contract data (which will keep things consistent across yearly cap increases). Design two functions, one to pull all contract data and one to filter into the inflated APY of the player's second contract. If a player didn't get a second contract, set their inflated APY to $0. The function headers could look something like the following:
```r
get_contracts <- function() {
    #code here, be sure to mutate the data by calling
    #clean_name()
}

get_second_contract_data <- function(contract_data) {
    #code here
}
```

## 4. Pull college stats
Design a function to pull the college stats for each player. As always, be sure to call ```clean_name()``` . We can keep all stat columns for now, but filtering out irrelevant stats for certain positions (like passing yards for DL) could prove helpful down the road. Pull stats from the ```cfbfastR``` package. You'll need to get a free API key to use it.
```r
get_college_stats <- function() {
    #code here
}
```

## 5. Pull high school recruiting data
Again using ```cfbfastR``` , design a function to pull high school recruiting data. Look for ```ranking``` and ```stars``` , as well as any other data that could be helpful. Use ```clean_name()``` to match names across databases. Since we're pulling draft picks from 2015-2020, look for high school recruiting data from 2010-2015.
```r
get_recruiting_data <- function() {
    #code here
}
```

## 6. Put it all together
After designing all the functions, combine them into one dataset. Design a function that takes in a certain position group as a parameter. Add other parameters that you think would be helpful. A sample function header is below.
```r
build_dataset <- function(position, ...) {
    #code here
}
```
# How this will be used
Next week, we'll begin modeling which attributes are most important for projecting a player's financial success in the NFL. Before we do that, however, we need to gather a variety of data points for each player, which is what this week's deliverable accomplishes.