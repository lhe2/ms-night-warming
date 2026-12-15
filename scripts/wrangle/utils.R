# global wrangle util fns

## aka the summary stats fns

# summary stats -----------------------------------------------------------

# standard error
se <- function(x){ 
  sd(na.omit(x))/sqrt(length(na.omit(x)))
}

# standard error of a proportion
## where p = x/n
seprop <- function(p, n){
  sqrt((p*(1-p))/n)
}


# pivoting ----------------------------------------------------------------

# generic pivoting for more condensed plotting of SS
## mostly for dev data, but works for anything with the "avg.*", "se.*, "prop.*" name format

SSToLong <- function(wide_ss){
  wide_ss %>%
    pivot_longer(cols = starts_with(c("avg", "se", "prop")),
                 names_to = c(".value", "response"),
                 names_pattern = "^(avg|se|prop)\\.(.*)")
}


## see wrangle/dev.R for DevToLong() which is more specific for development data