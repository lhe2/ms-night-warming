# tent/reproduction data wrangle functions

## utility fns for grouping + summary stats calcing
## (follows a similar function naming schema as in `wrangle/dev.R`)

# load math utils
source(here("scripts/wrangle/summary.R"))

# wrangle functions -------------------------------------------------------

#' CalcTentCounts():
#' for modeling dfs (#s at the enclosure level) + summary stats for viz (to group by trt later)

CalcTentCounts <- function(raw_df){
  raw_df %>%
    group_by(across(c("year", "enc", starts_with(c("mate", "trt")))), .add = TRUE) %>%
    summarise(
      n.f = sum(f.added),
      n.m = sum(m.added),
      n.coll = sum(eggs.coll),
      n.coll.perf = n.coll/n.f,
      sqrt.coll.perf = sqrt(n.coll.perf),
      
      n.hatch = sum(eggs.hatched),
      n.hatch.perf = n.hatch/n.f,
      sqrt.hatch.perf = sqrt(n.hatch.perf),
      p.hatch.pere = n.hatch/n.coll
    ) %>%
    ungroup()
}

#' CalcTentSS():
#' for mate type combo SS (for viz). 
#' 
#' USAGE:
#' grpd_df: need to run CalcTentCounts beforehand and regroup at the `mate` and `trt` level.

CalcTentSS <- function(grpd_df){
  
  grpd_df %>%
    summarise(
      # grand totals
      n.encs.total = n(),
      n.f.total = sum(n.f),
      n.total.coll = sum(n.coll),
      n.total.hatch = sum(n.hatch),
      
      # eggs collected
      avg.coll.total = mean(n.coll, na.rm = TRUE),
      se.coll.total = se(n.coll),
      avg.coll.perf = mean(n.coll.perf, na.rm = TRUE),
      se.coll.perf = se(n.coll.perf),
      ## transformed
      avg.sqrt.coll.perf = mean(sqrt.coll.perf, na.rm = TRUE),
      se.sqrt.coll.perf = se(sqrt.coll.perf),
      avg.sqrt.hatch.perf = mean(sqrt.hatch.perf, na.rm = TRUE),
      se.sqrt.hatch.perf = se(sqrt.hatch.perf),
      
      # eggs hatched (overall count)
      avg.hatch = mean(n.hatch),
      se.hatch = se(n.hatch),
      
      # eggs hatched (props)
      ## per enclosure for each trt group (sample mean)
      avg.p.hatch.pere = mean(p.hatch.pere, na.rm = TRUE), 
      se.p.hatch.pere = seprop(avg.p.hatch.pere, n.encs.total),
      ## per trt group (population mean)
      avg.p.hatch.pop = n.total.hatch/n.total.coll,
      se.p.hatch.pop = seprop(avg.p.hatch.pop, n.total.coll),
    ) %>% 
    mutate(across(.cols = everything(), 
                  ~ replace(.x, is.nan(.x), NA))) %>% 
    ungroup()
}
