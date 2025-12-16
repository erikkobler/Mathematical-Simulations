library(dplyr)
library(ggplot2)
full_mapping = FALSE

# BASIC FUNCTIONS ---------------------------------------------------------

# create a population with fixed population and growth rate
create_population = function(pop0=0.5 , r = 2) {
  return(data.frame(iteration=0, population = pop0, growth_rate = r))
}

# the logistic map function
logistic_map = function(pop0=1 , r=2) {
  pop1 = r*pop0*(1-pop0)
  return(pop1)
}

# iterate a df_population X times through logistic map
iterate_through_population = function(df , times = 1) {
  #initialize temporary variables
  data_frame = df
  
  n_iteration = max(data_frame[[1]]) +1
  pop_0 = data_frame[nrow(data_frame),2]
  rate = data_frame[1,3]
  pop1 = 0
  new_row = vector(mode="numeric",length=3)
  
  # iterate logistic_map X times and save the results
  for(i in 1:times) {
    pop1 = logistic_map(pop0=pop_0, r=rate)
    
    new_row[1] = n_iteration
    new_row[2] = pop1
    new_row[3] = rate
    
    data_frame = rbind(data_frame,new_row)
    
    n_iteration = n_iteration +1
    pop_0 = pop1
    
  }
  # return the final data frame after X iterations
  return(data_frame)
}

# extract equilibriums of a non-iterated population with fixed population and growth_rate
extract_equilibrium = function(df, precision = 4, min_cutoff=0, min_appearances =1) {
  data_frame = df
  
  data_output = data_frame %>%
    filter(iteration > min_cutoff) %>%
    group_by(growth_rate , starting_population) %>%
    mutate(population = round(population , precision)) %>%
    count(population) %>%
    filter(n >= min_appearances) %>%
    select(growth_rate, starting_population, equilibrium = population, appearances = n) %>%
    ungroup() %>%
    group_by(growth_rate, starting_population) %>%
    mutate(amount_equilibria = n()) %>%
    ungroup()
  
  print(paste("total observations = ", nrow(data_output)))
  return(data_output)
  
}

# simulation with fixed population and variable growth rate. Output is a data frame
vary_growth_rates = function(fix_pop = 0.5, iterations = 100 , min_rate = 1 , max_rate = 3, step = 0.1) {
  
  sequences = seq(from=min_rate, to=max_rate, by=step)
  data_output = data.frame()
  
  for(i in sequences) {
    print(paste("r = ",i))
    
    data_population = iterate_through_population(create_population(fix_pop , i) , times = iterations)
    data_population = data_population %>%
      mutate(starting_population = fix_pop)
    
    data_output = rbind(data_output , data_population)
    
    ##data_equilibrium = rbind(data_equilibrium,
    ##                         extract_equilibrium(data_population,iterations,precision,min_cutoff,min_appearances) )

  }
  

  return(data_output)
  
}

# simulation with variable population and variable growth rate. Output is a data frame
vary_pop_and_rate = function(min_pop=0.4, max_pop=0.6,step_pop=0.1 , iterations=100, min_rate = 1, max_rate = 3, step_rate = 0.1) {
  data_output = data.frame()
  sequences = seq(from = min_pop , to = max_pop , by = step_pop)
  
  for(i in sequences) {
    print(paste("population = ", i))
    data_output = rbind(data_output, vary_growth_rates(
      fix_pop = i , iterations = iterations, min_rate = min_rate, max_rate = max_rate, step = step_rate))
  }
  
  print(paste("total observations = ",nrow(data_output)))
  return(data_output)
  
}

standardize_appearances = function(df_simulation) {
  df = df_simulation
  df = df %>%
    mutate(delta_app = max(appearances)-min(appearances),
           appearances=appearances-min(appearances),
           appearances = appearances/delta_app)
  return(df)
}

vary_populations = function(min_pop=0.4,max_pop=0.6, step_pop=0.1,r=2,iterations=100) {
  data_frame = data.frame()
  sequences = seq(min_pop , max_pop , step_pop)
  
  for(i in sequences) {
  print(paste("population = ",i))
    
  df = create_population(pop0 = i , r=r)
  df = iterate_through_population(df=df , times = iterations)
  # df = df %>%
  #   mutate(starting_population = factor(i))
  
  data_frame = rbind(data_frame , df)
  
  }
  print(paste("total observations = ",nrow(data_frame)))
  return(data_frame)
  
}

factorize_equilibria = function(df) {
  data_frame = df
  data_frame = data_frame %>%
    mutate(growth_rate = factor(growth_rate) , starting_population = factor(starting_population))
  
  return(data_frame)
}


# MAPPING -----------------------------------------------------------------

# FALSE by default, so it does not execute the full mapping when sourcing the script
if(full_mapping == TRUE) {

  
  
#0 to 1
df_map_0.01 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 0,max_rate = 0.01,0.001)
df_map_0.02 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 0.011,max_rate = 0.02,0.001)
df_map_0.03 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 0.021,max_rate = 0.03,0.001)
df_map_0.04 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 0.031,max_rate = 0.04,0.001)
df_map_0.05 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 0.041,max_rate = 0.05,0.001)
df_map_0.06 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 0.051,max_rate = 0.06,0.001)
df_map_0.07 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 0.061,max_rate = 0.07,0.001)
df_map_0.08 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 0.071,max_rate = 0.08,0.001)
df_map_0.09 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 0.081,max_rate = 0.09,0.001)

df_map_0.10 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 0.091,max_rate = 0.10,0.001)
df_map_0.11 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 0.101,max_rate = 0.11,0.001)
df_map_0.12 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 0.111,max_rate = 0.12,0.001)
df_map_0.13 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 0.121,max_rate = 0.13,0.001)
df_map_0.14 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 0.131,max_rate = 0.14,0.001)
df_map_0.15 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 0.141,max_rate = 0.15,0.001)
df_map_0.16 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 0.151,max_rate = 0.16,0.001)
df_map_0.17 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 0.161,max_rate = 0.17,0.001)
df_map_0.18 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 0.171,max_rate = 0.18,0.001)
df_map_0.19 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 0.181,max_rate = 0.19,0.001)

df_map_0.20 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 0.191,max_rate = 0.20,0.001)
df_map_0.21 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 0.201,max_rate = 0.21,0.001)
df_map_0.22 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 0.211,max_rate = 0.22,0.001)
df_map_0.23 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 0.221,max_rate = 0.23,0.001)
df_map_0.24 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 0.231,max_rate = 0.24,0.001)
df_map_0.25 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 0.241,max_rate = 0.25,0.001)
df_map_0.26 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 0.251,max_rate = 0.26,0.001)
df_map_0.27 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 0.261,max_rate = 0.27,0.001)
df_map_0.28 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 0.271,max_rate = 0.28,0.001)
df_map_0.29 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 0.281,max_rate = 0.29,0.001)

df_map_0.30 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 0.291,max_rate = 0.30,0.001)
df_map_0.31 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 0.301,max_rate = 0.31,0.001)
df_map_0.32 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 0.311,max_rate = 0.32,0.001)
df_map_0.33 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 0.321,max_rate = 0.33,0.001)
df_map_0.34 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 0.331,max_rate = 0.34,0.001)
df_map_0.35 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 0.341,max_rate = 0.35,0.001)
df_map_0.36 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 0.351,max_rate = 0.36,0.001)
df_map_0.37 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 0.361,max_rate = 0.37,0.001)
df_map_0.38 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 0.371,max_rate = 0.38,0.001)
df_map_0.39 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 0.381,max_rate = 0.39,0.001)

df_map_0.40 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 0.391,max_rate = 0.40,0.001)
df_map_0.41 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 0.401,max_rate = 0.41,0.001)
df_map_0.42 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 0.411,max_rate = 0.42,0.001)
df_map_0.43 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 0.421,max_rate = 0.43,0.001)
df_map_0.44 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 0.431,max_rate = 0.44,0.001)
df_map_0.45 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 0.441,max_rate = 0.45,0.001)
df_map_0.46 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 0.451,max_rate = 0.46,0.001)
df_map_0.47 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 0.461,max_rate = 0.47,0.001)
df_map_0.48 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 0.471,max_rate = 0.48,0.001)
df_map_0.49 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 0.481,max_rate = 0.49,0.001)

df_map_0.50 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 0.491,max_rate = 0.50,0.001)
df_map_0.51 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 0.501,max_rate = 0.51,0.001)
df_map_0.52 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 0.511,max_rate = 0.52,0.001)
df_map_0.53 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 0.521,max_rate = 0.53,0.001)
df_map_0.54 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 0.531,max_rate = 0.54,0.001)
df_map_0.55 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 0.541,max_rate = 0.55,0.001)
df_map_0.56 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 0.551,max_rate = 0.56,0.001)
df_map_0.57 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 0.561,max_rate = 0.57,0.001)
df_map_0.58 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 0.571,max_rate = 0.58,0.001)
df_map_0.59 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 0.581,max_rate = 0.59,0.001)

df_map_0.60 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 0.591,max_rate = 0.60,0.001)
df_map_0.61 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 0.601,max_rate = 0.61,0.001)
df_map_0.62 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 0.611,max_rate = 0.62,0.001)
df_map_0.63 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 0.621,max_rate = 0.63,0.001)
df_map_0.64 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 0.631,max_rate = 0.64,0.001)
df_map_0.65 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 0.641,max_rate = 0.65,0.001)
df_map_0.66 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 0.651,max_rate = 0.66,0.001)
df_map_0.67 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 0.661,max_rate = 0.67,0.001)
df_map_0.68 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 0.671,max_rate = 0.68,0.001)
df_map_0.69 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 0.681,max_rate = 0.69,0.001)

df_map_0.70 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 0.691,max_rate = 0.70,0.001)
df_map_0.71 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 0.701,max_rate = 0.71,0.001)
df_map_0.72 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 0.711,max_rate = 0.72,0.001)
df_map_0.73 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 0.721,max_rate = 0.73,0.001)
df_map_0.74 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 0.731,max_rate = 0.74,0.001)
df_map_0.75 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 0.741,max_rate = 0.75,0.001)
df_map_0.76 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 0.751,max_rate = 0.76,0.001)
df_map_0.77 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 0.761,max_rate = 0.77,0.001)
df_map_0.78 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 0.771,max_rate = 0.78,0.001)
df_map_0.79 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 0.781,max_rate = 0.79,0.001)

df_map_0.80 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 0.791,max_rate = 0.80,0.001)
df_map_0.81 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 0.801,max_rate = 0.81,0.001)
df_map_0.82 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 0.811,max_rate = 0.82,0.001)
df_map_0.83 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 0.821,max_rate = 0.83,0.001)
df_map_0.84 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 0.831,max_rate = 0.84,0.001)
df_map_0.85 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 0.841,max_rate = 0.85,0.001)
df_map_0.86 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 0.851,max_rate = 0.86,0.001)
df_map_0.87 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 0.861,max_rate = 0.87,0.001)
df_map_0.88 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 0.871,max_rate = 0.88,0.001)
df_map_0.89 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 0.881,max_rate = 0.89,0.001)

df_map_0.90 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 0.891,max_rate = 0.90,0.001)
df_map_0.91 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 0.901,max_rate = 0.91,0.001)
df_map_0.92 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 0.911,max_rate = 0.92,0.001)
df_map_0.93 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 0.921,max_rate = 0.93,0.001)
df_map_0.94 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 0.931,max_rate = 0.94,0.001)
df_map_0.95 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 0.941,max_rate = 0.95,0.001)
df_map_0.96 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 0.951,max_rate = 0.96,0.001)
df_map_0.97 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 0.961,max_rate = 0.97,0.001)
df_map_0.98 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 0.971,max_rate = 0.98,0.001)
df_map_0.99 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 0.981,max_rate = 0.99,0.001)
df_map_1.00 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 0.991,max_rate = 1.00,0.001)



#1 to 2
df_map_1.01 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 1.001,max_rate = 1.01,0.001)
df_map_1.02 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 1.011,max_rate = 1.02,0.001)
df_map_1.03 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 1.021,max_rate = 1.03,0.001)
df_map_1.04 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 1.031,max_rate = 1.04,0.001)
df_map_1.05 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 1.041,max_rate = 1.05,0.001)
df_map_1.06 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 1.051,max_rate = 1.06,0.001)
df_map_1.07 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 1.061,max_rate = 1.07,0.001)
df_map_1.08 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 1.071,max_rate = 1.08,0.001)
df_map_1.09 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 1.081,max_rate = 1.09,0.001)

df_map_1.10 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 1.091,max_rate = 1.10,0.001)
df_map_1.11 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 1.101,max_rate = 1.11,0.001)
df_map_1.12 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 1.111,max_rate = 1.12,0.001)
df_map_1.13 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 1.121,max_rate = 1.13,0.001)
df_map_1.14 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 1.131,max_rate = 1.14,0.001)
df_map_1.15 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 1.141,max_rate = 1.15,0.001)
df_map_1.16 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 1.151,max_rate = 1.16,0.001)
df_map_1.17 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 1.161,max_rate = 1.17,0.001)
df_map_1.18 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 1.171,max_rate = 1.18,0.001)
df_map_1.19 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 1.181,max_rate = 1.19,0.001)

df_map_1.20 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 1.191,max_rate = 1.20,0.001)
df_map_1.21 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 1.201,max_rate = 1.21,0.001)
df_map_1.22 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 1.211,max_rate = 1.22,0.001)
df_map_1.23 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 1.221,max_rate = 1.23,0.001)
df_map_1.24 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 1.231,max_rate = 1.24,0.001)
df_map_1.25 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 1.241,max_rate = 1.25,0.001)
df_map_1.26 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 1.251,max_rate = 1.26,0.001)
df_map_1.27 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 1.261,max_rate = 1.27,0.001)
df_map_1.28 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 1.271,max_rate = 1.28,0.001)
df_map_1.29 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 1.281,max_rate = 1.29,0.001)

df_map_1.30 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 1.291,max_rate = 1.30,0.001)
df_map_1.31 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 1.301,max_rate = 1.31,0.001)
df_map_1.32 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 1.311,max_rate = 1.32,0.001)
df_map_1.33 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 1.321,max_rate = 1.33,0.001)
df_map_1.34 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 1.331,max_rate = 1.34,0.001)
df_map_1.35 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 1.341,max_rate = 1.35,0.001)
df_map_1.36 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 1.351,max_rate = 1.36,0.001)
df_map_1.37 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 1.361,max_rate = 1.37,0.001)
df_map_1.38 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 1.371,max_rate = 1.38,0.001)
df_map_1.39 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 1.381,max_rate = 1.39,0.001)

df_map_1.40 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 1.391,max_rate = 1.40,0.001)
df_map_1.41 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 1.401,max_rate = 1.41,0.001)
df_map_1.42 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 1.411,max_rate = 1.42,0.001)
df_map_1.43 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 1.421,max_rate = 1.43,0.001)
df_map_1.44 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 1.431,max_rate = 1.44,0.001)
df_map_1.45 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 1.441,max_rate = 1.45,0.001)
df_map_1.46 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 1.451,max_rate = 1.46,0.001)
df_map_1.47 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 1.461,max_rate = 1.47,0.001)
df_map_1.48 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 1.471,max_rate = 1.48,0.001)
df_map_1.49 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 1.481,max_rate = 1.49,0.001)

df_map_1.50 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 1.491,max_rate = 1.50,0.001)
df_map_1.51 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 1.501,max_rate = 1.51,0.001)
df_map_1.52 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 1.511,max_rate = 1.52,0.001)
df_map_1.53 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 1.521,max_rate = 1.53,0.001)
df_map_1.54 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 1.531,max_rate = 1.54,0.001)
df_map_1.55 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 1.541,max_rate = 1.55,0.001)
df_map_1.56 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 1.551,max_rate = 1.56,0.001)
df_map_1.57 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 1.561,max_rate = 1.57,0.001)
df_map_1.58 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 1.571,max_rate = 1.58,0.001)
df_map_1.59 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 1.581,max_rate = 1.59,0.001)

df_map_1.60 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 1.591,max_rate = 1.60,0.001)
df_map_1.61 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 1.601,max_rate = 1.61,0.001)
df_map_1.62 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 1.611,max_rate = 1.62,0.001)
df_map_1.63 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 1.621,max_rate = 1.63,0.001)
df_map_1.64 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 1.631,max_rate = 1.64,0.001)
df_map_1.65 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 1.641,max_rate = 1.65,0.001)
df_map_1.66 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 1.651,max_rate = 1.66,0.001)
df_map_1.67 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 1.661,max_rate = 1.67,0.001)
df_map_1.68 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 1.671,max_rate = 1.68,0.001)
df_map_1.69 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 1.681,max_rate = 1.69,0.001)

df_map_1.70 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 1.691,max_rate = 1.70,0.001)
df_map_1.71 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 1.701,max_rate = 1.71,0.001)
df_map_1.72 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 1.711,max_rate = 1.72,0.001)
df_map_1.73 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 1.721,max_rate = 1.73,0.001)
df_map_1.74 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 1.731,max_rate = 1.74,0.001)
df_map_1.75 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 1.741,max_rate = 1.75,0.001)
df_map_1.76 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 1.751,max_rate = 1.76,0.001)
df_map_1.77 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 1.761,max_rate = 1.77,0.001)
df_map_1.78 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 1.771,max_rate = 1.78,0.001)
df_map_1.79 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 1.781,max_rate = 1.79,0.001)

df_map_1.80 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 1.791,max_rate = 1.80,0.001)
df_map_1.81 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 1.801,max_rate = 1.81,0.001)
df_map_1.82 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 1.811,max_rate = 1.82,0.001)
df_map_1.83 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 1.821,max_rate = 1.83,0.001)
df_map_1.84 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 1.831,max_rate = 1.84,0.001)
df_map_1.85 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 1.841,max_rate = 1.85,0.001)
df_map_1.86 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 1.851,max_rate = 1.86,0.001)
df_map_1.87 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 1.861,max_rate = 1.87,0.001)
df_map_1.88 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 1.871,max_rate = 1.88,0.001)
df_map_1.89 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 1.881,max_rate = 1.89,0.001)

df_map_1.90 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 1.891,max_rate = 1.90,0.001)
df_map_1.91 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 1.901,max_rate = 1.91,0.001)
df_map_1.92 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 1.911,max_rate = 1.92,0.001)
df_map_1.93 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 1.921,max_rate = 1.93,0.001)
df_map_1.94 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 1.931,max_rate = 1.94,0.001)
df_map_1.95 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 1.941,max_rate = 1.95,0.001)
df_map_1.96 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 1.951,max_rate = 1.96,0.001)
df_map_1.97 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 1.961,max_rate = 1.97,0.001)
df_map_1.98 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 1.971,max_rate = 1.98,0.001)
df_map_1.99 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 1.981,max_rate = 1.99,0.001)
df_map_2.00 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 1.991,max_rate = 2.00,0.001)

#from 2 to 3
df_map_2.01 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 2.001,max_rate = 2.01,0.001)
df_map_2.02 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 2.011,max_rate = 2.02,0.001)
df_map_2.03 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 2.021,max_rate = 2.03,0.001)
df_map_2.04 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 2.031,max_rate = 2.04,0.001)
df_map_2.05 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 2.041,max_rate = 2.05,0.001)
df_map_2.06 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 2.051,max_rate = 2.06,0.001)
df_map_2.07 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 2.061,max_rate = 2.07,0.001)
df_map_2.08 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 2.071,max_rate = 2.08,0.001)
df_map_2.09 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 2.081,max_rate = 2.09,0.001)

df_map_2.10 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 2.091,max_rate = 2.10,0.001)
df_map_2.11 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 2.101,max_rate = 2.11,0.001)
df_map_2.12 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 2.111,max_rate = 2.12,0.001)
df_map_2.13 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 2.121,max_rate = 2.13,0.001)
df_map_2.14 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 2.131,max_rate = 2.14,0.001)
df_map_2.15 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 2.141,max_rate = 2.15,0.001)
df_map_2.16 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 2.151,max_rate = 2.16,0.001)
df_map_2.17 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 2.161,max_rate = 2.17,0.001)
df_map_2.18 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 2.171,max_rate = 2.18,0.001)
df_map_2.19 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 2.181,max_rate = 2.19,0.001)

df_map_2.20 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 2.191,max_rate = 2.20,0.001)
df_map_2.21 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 2.201,max_rate = 2.21,0.001)
df_map_2.22 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 2.211,max_rate = 2.22,0.001)
df_map_2.23 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 2.221,max_rate = 2.23,0.001)
df_map_2.24 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 2.231,max_rate = 2.24,0.001)
df_map_2.25 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 2.241,max_rate = 2.25,0.001)
df_map_2.26 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 2.251,max_rate = 2.26,0.001)
df_map_2.27 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 2.261,max_rate = 2.27,0.001)
df_map_2.28 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 2.271,max_rate = 2.28,0.001)
df_map_2.29 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 2.281,max_rate = 2.29,0.001)

df_map_2.30 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 2.291,max_rate = 2.30,0.001)
df_map_2.31 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 2.301,max_rate = 2.31,0.001)
df_map_2.32 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 2.311,max_rate = 2.32,0.001)
df_map_2.33 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 2.321,max_rate = 2.33,0.001)
df_map_2.34 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 2.331,max_rate = 2.34,0.001)
df_map_2.35 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 2.341,max_rate = 2.35,0.001)
df_map_2.36 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 2.351,max_rate = 2.36,0.001)
df_map_2.37 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 2.361,max_rate = 2.37,0.001)
df_map_2.38 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 2.371,max_rate = 2.38,0.001)
df_map_2.39 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 2.381,max_rate = 2.39,0.001)

df_map_2.40 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 2.391,max_rate = 2.40,0.001)
df_map_2.41 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 2.401,max_rate = 2.41,0.001)
df_map_2.42 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 2.411,max_rate = 2.42,0.001)
df_map_2.43 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 2.421,max_rate = 2.43,0.001)
df_map_2.44 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 2.431,max_rate = 2.44,0.001)
df_map_2.45 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 2.441,max_rate = 2.45,0.001)
df_map_2.46 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 2.451,max_rate = 2.46,0.001)
df_map_2.47 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 2.461,max_rate = 2.47,0.001)
df_map_2.48 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 2.471,max_rate = 2.48,0.001)
df_map_2.49 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 2.481,max_rate = 2.49,0.001)

df_map_2.50 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 2.491,max_rate = 2.50,0.001)
df_map_2.51 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 2.501,max_rate = 2.51,0.001)
df_map_2.52 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 2.511,max_rate = 2.52,0.001)
df_map_2.53 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 2.521,max_rate = 2.53,0.001)
df_map_2.54 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 2.531,max_rate = 2.54,0.001)
df_map_2.55 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 2.541,max_rate = 2.55,0.001)
df_map_2.56 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 2.551,max_rate = 2.56,0.001)
df_map_2.57 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 2.561,max_rate = 2.57,0.001)
df_map_2.58 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 2.571,max_rate = 2.58,0.001)
df_map_2.59 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 2.581,max_rate = 2.59,0.001)

df_map_2.60 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 2.591,max_rate = 2.60,0.001)
df_map_2.61 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 2.601,max_rate = 2.61,0.001)
df_map_2.62 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 2.611,max_rate = 2.62,0.001)
df_map_2.63 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 2.621,max_rate = 2.63,0.001)
df_map_2.64 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 2.631,max_rate = 2.64,0.001)
df_map_2.65 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 2.641,max_rate = 2.65,0.001)
df_map_2.66 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 2.651,max_rate = 2.66,0.001)
df_map_2.67 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 2.661,max_rate = 2.67,0.001)
df_map_2.68 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 2.671,max_rate = 2.68,0.001)
df_map_2.69 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 2.681,max_rate = 2.69,0.001)

df_map_2.70 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 2.691,max_rate = 2.70,0.001)
df_map_2.71 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 2.701,max_rate = 2.71,0.001)
df_map_2.72 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 2.711,max_rate = 2.72,0.001)
df_map_2.73 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 2.721,max_rate = 2.73,0.001)
df_map_2.74 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 2.731,max_rate = 2.74,0.001)
df_map_2.75 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 2.741,max_rate = 2.75,0.001)
df_map_2.76 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 2.751,max_rate = 2.76,0.001)
df_map_2.77 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 2.761,max_rate = 2.77,0.001)
df_map_2.78 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 2.771,max_rate = 2.78,0.001)
df_map_2.79 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 2.781,max_rate = 2.79,0.001)

df_map_2.80 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 2.791,max_rate = 2.80,0.001)
df_map_2.81 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 2.801,max_rate = 2.81,0.001)
df_map_2.82 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 2.811,max_rate = 2.82,0.001)
df_map_2.83 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 2.821,max_rate = 2.83,0.001)
df_map_2.84 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 2.831,max_rate = 2.84,0.001)
df_map_2.85 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 2.841,max_rate = 2.85,0.001)
df_map_2.86 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 2.851,max_rate = 2.86,0.001)
df_map_2.87 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 2.861,max_rate = 2.87,0.001)
df_map_2.88 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 2.871,max_rate = 2.88,0.001)
df_map_2.89 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 2.881,max_rate = 2.89,0.001)

df_map_2.90 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 2.891,max_rate = 2.90,0.001)
df_map_2.91 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 2.901,max_rate = 2.91,0.001)
df_map_2.92 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 2.911,max_rate = 2.92,0.001)
df_map_2.93 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 2.921,max_rate = 2.93,0.001)
df_map_2.94 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 2.931,max_rate = 2.94,0.001)
df_map_2.95 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 2.941,max_rate = 2.95,0.001)
df_map_2.96 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 2.951,max_rate = 2.96,0.001)
df_map_2.97 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 2.961,max_rate = 2.97,0.001)
df_map_2.98 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 2.971,max_rate = 2.98,0.001)
df_map_2.99 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 2.981,max_rate = 2.99,0.001)
df_map_3.00 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 2.991,max_rate = 3.00,0.001)



#from 3 to 4
df_map_3.01 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 3.001,max_rate = 3.01,0.001)
df_map_3.02 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 3.011,max_rate = 3.02,0.001)
df_map_3.03 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 3.021,max_rate = 3.03,0.001)
df_map_3.04 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 3.031,max_rate = 3.04,0.001)
df_map_3.05 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 3.041,max_rate = 3.05,0.001)
df_map_3.06 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 3.051,max_rate = 3.06,0.001)
df_map_3.07 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 3.061,max_rate = 3.07,0.001)
df_map_3.08 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 3.071,max_rate = 3.08,0.001)
df_map_3.09 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 3.081,max_rate = 3.09,0.001)
df_map_3.10 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 3.091,max_rate = 3.10,0.001)
df_map_3.11 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 3.101,max_rate = 3.11,0.001)

df_map_3.12 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 3.111,max_rate = 3.12,0.001)
df_map_3.13 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 3.121,max_rate = 3.13,0.001)
df_map_3.14 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 3.131,max_rate = 3.14,0.001)
df_map_3.15 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 3.141,max_rate = 3.15,0.001)
df_map_3.16 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 3.151,max_rate = 3.16,0.001)
df_map_3.17 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 3.161,max_rate = 3.17,0.001)
df_map_3.18 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 3.171,max_rate = 3.18,0.001)
df_map_3.19 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 3.181,max_rate = 3.19,0.001)
df_map_3.20 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 3.191,max_rate = 3.20,0.001)
df_map_3.21 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 3.201,max_rate = 3.21,0.001)

df_map_3.22 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 3.211,max_rate = 3.22,0.001)
df_map_3.23 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 3.221,max_rate = 3.23,0.001)
df_map_3.24 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 3.231,max_rate = 3.24,0.001)
df_map_3.25 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 3.241,max_rate = 3.25,0.001)
df_map_3.26 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 3.251,max_rate = 3.26,0.001)
df_map_3.27 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 3.261,max_rate = 3.27,0.001)
df_map_3.28 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 3.271,max_rate = 3.28,0.001)
df_map_3.29 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 3.281,max_rate = 3.29,0.001)
df_map_3.30 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 3.291,max_rate = 3.30,0.001)
df_map_3.31 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 3.301,max_rate = 3.31,0.001)

df_map_3.32 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 3.311,max_rate = 3.32,0.001)
df_map_3.33 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 3.321,max_rate = 3.33,0.001)
df_map_3.34 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 3.331,max_rate = 3.34,0.001)
df_map_3.35 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 3.341,max_rate = 3.35,0.001)
df_map_3.36 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 3.351,max_rate = 3.36,0.001)
df_map_3.37 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 3.361,max_rate = 3.37,0.001)
df_map_3.38 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 3.371,max_rate = 3.38,0.001)
df_map_3.39 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 3.381,max_rate = 3.39,0.001)
df_map_3.40 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 3.391,max_rate = 3.40,0.001)
df_map_3.41 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 3.401,max_rate = 3.41,0.001)

df_map_3.42 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 3.411,max_rate = 3.42,0.001)
df_map_3.43 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 3.421,max_rate = 3.43,0.001)
df_map_3.44 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 3.431,max_rate = 3.44,0.001)
df_map_3.45 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 3.441,max_rate = 3.45,0.001)
df_map_3.46 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 3.451,max_rate = 3.46,0.001)
df_map_3.47 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 3.461,max_rate = 3.47,0.001)
df_map_3.48 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 3.471,max_rate = 3.48,0.001)
df_map_3.49 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 3.481,max_rate = 3.49,0.001)
df_map_3.50 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 3.491,max_rate = 3.50,0.001)
df_map_3.51 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 3.501,max_rate = 3.51,0.001)

df_map_3.52 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 3.511,max_rate = 3.52,0.001)
df_map_3.53 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 3.521,max_rate = 3.53,0.001)
df_map_3.54 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 3.531,max_rate = 3.54,0.001)
df_map_3.55 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 3.541,max_rate = 3.55,0.001)
df_map_3.56 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 3.551,max_rate = 3.56,0.001)
df_map_3.57 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 3.561,max_rate = 3.57,0.001)
df_map_3.58 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 3.571,max_rate = 3.58,0.001)
df_map_3.59 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 3.581,max_rate = 3.59,0.001)
df_map_3.60 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 3.591,max_rate = 3.60,0.001)
df_map_3.61 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 3.601,max_rate = 3.61,0.001)

df_map_3.62 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 3.611,max_rate = 3.62,0.001)
df_map_3.63 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 3.621,max_rate = 3.63,0.001)
df_map_3.64 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 3.631,max_rate = 3.64,0.001)
df_map_3.65 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 3.641,max_rate = 3.65,0.001)
df_map_3.66 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 3.651,max_rate = 3.66,0.001)
df_map_3.67 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 3.661,max_rate = 3.67,0.001)
df_map_3.68 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 3.671,max_rate = 3.68,0.001)
df_map_3.69 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 3.681,max_rate = 3.69,0.001)
df_map_3.70 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 3.691,max_rate = 3.70,0.001)
df_map_3.71 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 3.701,max_rate = 3.71,0.001)

df_map_3.72 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 3.711,max_rate = 3.72,0.001)
df_map_3.73 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 3.721,max_rate = 3.73,0.001)
df_map_3.74 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 3.731,max_rate = 3.74,0.001)
df_map_3.75 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 3.741,max_rate = 3.75,0.001)
df_map_3.76 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 3.751,max_rate = 3.76,0.001)
df_map_3.77 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 3.761,max_rate = 3.77,0.001)
df_map_3.78 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 3.771,max_rate = 3.78,0.001)
df_map_3.79 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 3.781,max_rate = 3.79,0.001)
df_map_3.80 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 3.791,max_rate = 3.80,0.001)
df_map_3.81 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 3.801,max_rate = 3.81,0.001)

df_map_3.82 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 3.811,max_rate = 3.82,0.001)
df_map_3.83 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 3.821,max_rate = 3.83,0.001)
df_map_3.84 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 3.831,max_rate = 3.84,0.001)
df_map_3.85 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 3.841,max_rate = 3.85,0.001)
df_map_3.86 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 3.851,max_rate = 3.86,0.001)
df_map_3.87 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 3.861,max_rate = 3.87,0.001)
df_map_3.88 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 3.871,max_rate = 3.88,0.001)
df_map_3.89 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 3.881,max_rate = 3.89,0.001)
df_map_3.90 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 3.891,max_rate = 3.90,0.001)
df_map_3.91 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 3.901,max_rate = 3.91,0.001)

df_map_3.92 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 3.911,max_rate = 3.92,0.001)
df_map_3.93 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 3.921,max_rate = 3.93,0.001)
df_map_3.94 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 3.931,max_rate = 3.94,0.001)
df_map_3.95 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 3.941,max_rate = 3.95,0.001)
df_map_3.96 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 3.951,max_rate = 3.96,0.001)
df_map_3.97 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 3.961,max_rate = 3.97,0.001)
df_map_3.98 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 3.971,max_rate = 3.98,0.001)
df_map_3.99 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 3.981,max_rate = 3.99,0.001)
df_map_4.00 = vary_pop_and_rate(min_pop = 0, max_pop = 1,step_pop = 0.05,iterations = 2000,min_rate = 3.991,max_rate = 4.00,0.001)

#Bind together the maps into cluster maps
df_map_0_to_1 = rbind(
  df_map_0.01 , df_map_0.02 , df_map_0.03 , df_map_0.04 , df_map_0.05 , df_map_0.06 , df_map_0.07 , df_map_0.08 , df_map_0.09 ,
  df_map_0.10 , df_map_0.11 , df_map_0.12 , df_map_0.13 , df_map_0.14 , df_map_0.15 , df_map_0.16 , df_map_0.17 , df_map_0.18 ,
  df_map_0.19 , df_map_0.20 , df_map_0.21 , df_map_0.22 , df_map_0.23 , df_map_0.24 , df_map_0.25 , df_map_0.26 , df_map_0.27 ,
  df_map_0.28 , df_map_0.29 , df_map_0.30 , df_map_0.31 , df_map_0.32 , df_map_0.33 , df_map_0.34 , df_map_0.35 , df_map_0.36 ,
  df_map_0.37 , df_map_0.38 , df_map_0.39 , df_map_0.40 , df_map_0.41 , df_map_0.42 , df_map_0.43 , df_map_0.44 , df_map_0.45 ,
  df_map_0.46 , df_map_0.47 , df_map_0.48 , df_map_0.49 , df_map_0.50 , df_map_0.51 , df_map_0.52 , df_map_0.53 , df_map_0.54 ,
  df_map_0.55 , df_map_0.56 , df_map_0.57 , df_map_0.58 , df_map_0.59 , df_map_0.60 , df_map_0.61 , df_map_0.62 , df_map_0.63 ,
  df_map_0.64 , df_map_0.65 , df_map_0.66 , df_map_0.67 , df_map_0.68 , df_map_0.69 , df_map_0.70 , df_map_0.71 , df_map_0.72 ,
  df_map_0.73 , df_map_0.74 , df_map_0.75 , df_map_0.76 , df_map_0.77 , df_map_0.78 , df_map_0.79 , df_map_0.80 , df_map_0.81 ,
  df_map_0.82 , df_map_0.83 , df_map_0.84 , df_map_0.85 , df_map_0.86 , df_map_0.87 , df_map_0.88 , df_map_0.89 , df_map_0.90 ,
  df_map_0.91 , df_map_0.92 , df_map_0.93 , df_map_0.94 , df_map_0.95 , df_map_0.96 , df_map_0.97 , df_map_0.98 , df_map_0.99 ,
  df_map_1.00   )

write.csv2(x = df_map_0_to_1,file = "map_0_to_1.csv")



df_map_1_to_2 = rbind(
  df_map_1.01 , df_map_1.02 , df_map_1.03 , df_map_1.04 , df_map_1.05 , df_map_1.06 , df_map_1.07 , df_map_1.08 , df_map_1.09 ,
  df_map_1.10 , df_map_1.11 , df_map_1.12 , df_map_1.13 , df_map_1.14 , df_map_1.15 , df_map_1.16 , df_map_1.17 , df_map_1.18 ,
  df_map_1.19 , df_map_1.20 , df_map_1.21 , df_map_1.22 , df_map_1.23 , df_map_1.24 , df_map_1.25 , df_map_1.26 , df_map_1.27 ,
  df_map_1.28 , df_map_1.29 , df_map_1.30 , df_map_1.31 , df_map_1.32 , df_map_1.33 , df_map_1.34 , df_map_1.35 , df_map_1.36 ,
  df_map_1.37 , df_map_1.38 , df_map_1.39 , df_map_1.40 , df_map_1.41 , df_map_1.42 , df_map_1.43 , df_map_1.44 , df_map_1.45 ,
  df_map_1.46 , df_map_1.47 , df_map_1.48 , df_map_1.49 , df_map_1.50 , df_map_1.51 , df_map_1.52 , df_map_1.53 , df_map_1.54 ,
  df_map_1.55 , df_map_1.56 , df_map_1.57 , df_map_1.58 , df_map_1.59 , df_map_1.60 , df_map_1.61 , df_map_1.62 , df_map_1.63 ,
  df_map_1.64 , df_map_1.65 , df_map_1.66 , df_map_1.67 , df_map_1.68 , df_map_1.69 , df_map_1.70 , df_map_1.71 , df_map_1.72 ,
  df_map_1.73 , df_map_1.74 , df_map_1.75 , df_map_1.76 , df_map_1.77 , df_map_1.78 , df_map_1.79 , df_map_1.80 , df_map_1.81 ,
  df_map_1.82 , df_map_1.83 , df_map_1.84 , df_map_1.85 , df_map_1.86 , df_map_1.87 , df_map_1.88 , df_map_1.89 , df_map_1.90 ,
  df_map_1.91 , df_map_1.92 , df_map_1.93 , df_map_1.94 , df_map_1.95 , df_map_1.96 , df_map_1.97 , df_map_1.98 , df_map_1.99 ,
  df_map_2.00   )

write.csv2(x = df_map_1_to_2,file = "map_1_to_2.csv")



df_map_2_to_3 = rbind(
  df_map_2.01 , df_map_2.02 , df_map_2.03 , df_map_2.04 , df_map_2.05 , df_map_2.06 , df_map_2.07 , df_map_2.08 , df_map_2.09 ,
  df_map_2.10 , df_map_2.11 , df_map_2.12 , df_map_2.13 , df_map_2.14 , df_map_2.15 , df_map_2.16 , df_map_2.17 , df_map_2.18 ,
  df_map_2.19 , df_map_2.20 , df_map_2.21 , df_map_2.22 , df_map_2.23 , df_map_2.24 , df_map_2.25 , df_map_2.26 , df_map_2.27 ,
  df_map_2.28 , df_map_2.29 , df_map_2.30 , df_map_2.31 , df_map_2.32 , df_map_2.33 , df_map_2.34 , df_map_2.35 , df_map_2.36 ,
  df_map_2.37 , df_map_2.38 , df_map_2.39 , df_map_2.40 , df_map_2.41 , df_map_2.42 , df_map_2.43 , df_map_2.44 , df_map_2.45 ,
  df_map_2.46 , df_map_2.47 , df_map_2.48 , df_map_2.49 , df_map_2.50 , df_map_2.51 , df_map_2.52 , df_map_2.53 , df_map_2.54 ,
  df_map_2.55 , df_map_2.56 , df_map_2.57 , df_map_2.58 , df_map_2.59 , df_map_2.60 , df_map_2.61 , df_map_2.62 , df_map_2.63 ,
  df_map_2.64 , df_map_2.65 , df_map_2.66 , df_map_2.67 , df_map_2.68 , df_map_2.69 , df_map_2.70 , df_map_2.71 , df_map_2.72 ,
  df_map_2.73 , df_map_2.74 , df_map_2.75 , df_map_2.76 , df_map_2.77 , df_map_2.78 , df_map_2.79 , df_map_2.80 , df_map_2.81 ,
  df_map_2.82 , df_map_2.83 , df_map_2.84 , df_map_2.85 , df_map_2.86 , df_map_2.87 , df_map_2.88 , df_map_2.89 , df_map_2.90 ,
  df_map_2.91 , df_map_2.92 , df_map_2.93 , df_map_2.94 , df_map_2.95 , df_map_2.96 , df_map_2.97 , df_map_2.98 , df_map_2.99 ,
  df_map_3.00   )

write.csv2(x = df_map_2_to_3,file = "map_2_to_3.csv")



df_map_3_to_4 = rbind(
  df_map_3.01 , df_map_3.02 , df_map_3.03 , df_map_3.04 , df_map_3.05 , df_map_3.06 , df_map_3.07 , df_map_3.08 , df_map_3.09 ,
  df_map_3.10 , df_map_3.11 , df_map_3.12 , df_map_3.13 , df_map_3.14 , df_map_3.15 , df_map_3.16 , df_map_3.17 , df_map_3.18 ,
  df_map_3.19 , df_map_3.20 , df_map_3.21 , df_map_3.22 , df_map_3.23 , df_map_3.24 , df_map_3.25 , df_map_3.26 , df_map_3.27 ,
  df_map_3.28 , df_map_3.29 , df_map_3.30 , df_map_3.31 , df_map_3.32 , df_map_3.33 , df_map_3.34 , df_map_3.35 , df_map_3.36 ,
  df_map_3.37 , df_map_3.38 , df_map_3.39 , df_map_3.40 , df_map_3.41 , df_map_3.42 , df_map_3.43 , df_map_3.44 , df_map_3.45 ,
  df_map_3.46 , df_map_3.47 , df_map_3.48 , df_map_3.49 , df_map_3.50 , df_map_3.51 , df_map_3.52 , df_map_3.53 , df_map_3.54 ,
  df_map_3.55 , df_map_3.56 , df_map_3.57 , df_map_3.58 , df_map_3.59 , df_map_3.60 , df_map_3.61 , df_map_3.62 , df_map_3.63 ,
  df_map_3.64 , df_map_3.65 , df_map_3.66 , df_map_3.67 , df_map_3.68 , df_map_3.69 , df_map_3.70 , df_map_3.71 , df_map_3.72 ,
  df_map_3.73 , df_map_3.74 , df_map_3.75 , df_map_3.76 , df_map_3.77 , df_map_3.78 , df_map_3.79 , df_map_3.80 , df_map_3.81 ,
  df_map_3.82 , df_map_3.83 , df_map_3.84 , df_map_3.85 , df_map_3.86 , df_map_3.87 , df_map_3.88 , df_map_3.89 , df_map_3.90 ,
  df_map_3.91 , df_map_3.92 , df_map_3.93 , df_map_3.94 , df_map_3.95 , df_map_3.96 , df_map_3.97 , df_map_3.98 , df_map_3.99 ,
  df_map_4.00   )

write.csv2(x = df_map_3_to_4,file = "map_3_to_4.csv")

rm(list = ls())

#bind rows to one complete mapping
df1 = read.csv2("map_0_to_1.csv")
df2 = read.csv2("map_1_to_2.csv")
df3 = read.csv2("map_2_to_3.csv")
df4 = read.csv2("map_3_to_4.csv")



df_full_mapping = rbind(df1,df2,df3,df4)

df_full_mapping = df_full_mapping %>%
  arrange(starting_population,growth_rate)

write.csv2(x = df_full_mapping,file = "map_total.csv")

work_df = df_full_mapping %>%
  filter(starting_population == 0.1 | starting_population==0.3 | starting_population==0.5 , growth_rate>2) %>%
  mutate(population = as.numeric(population))

write.csv2(work_df , "map_total_reduced.csv")


# close if condition (full_mapping condition)
}




# TESTING ----------------------------------------------------


work_df = read.csv2("data/map_total_reduced.csv")

work_df2 = extract_equilibrium(df = work_df,precision = 4,min_cutoff = 0,min_appearances = 1)

plot1 = work_df2 %>%
  ggplot(aes(growth_rate , equilibrium, alpha=appearances, color=starting_population)) +
  geom_point(shape=1, size=0.1,alpha=0.3) + facet_wrap(facets=vars(starting_population))  +
  theme_minimal()

plot1

ggsave("plots/logistic_map_for_varying_pop.jpg",plot = plot1,device = "jpeg",width = 40,height=20)

plot2 = work_df2 %>%
  filter(starting_population==0.3) %>%
  ggplot(aes(growth_rate , equilibrium, alpha=appearances)) +
  geom_point(shape=1, size=0.1) +
  theme_minimal()

ggsave("plots/logistic_map.jpg",plot = plot2,device = "jpeg",width = 20,height=10)



# DEMO --------------------------------------------------------------------

temp = vary_pop_and_rate(min_pop = 0.4 , max_pop = 0.4 , step_pop = 0.1, 
                         iterations = 500, min_rate = 3.4, max_rate = 4, step_rate = 0.001)

#temp = vary_pop_and_rate(min_pop = 0.4 , max_pop = 0.4 , step_pop = 0.1, 
#                         iterations = 500, min_rate = 3.572720, max_rate = 3.572775, step_rate = 0.00000001)

temp2 = extract_equilibrium(temp,precision = 4,min_cutoff = 0,min_appearances = 2)

temp2 = temp2 %>%
  filter(equilibrium <=0.56 & equilibrium>=0.40)

plot3=ggplot(temp2,aes(growth_rate,equilibrium,alpha=appearances,color=starting_population)) +
  geom_point(shape=1,size=0.01) + theme_minimal()

ggsave("plots/logistic_map_hotzone.jpg",plot = plot3,device = "jpeg",width=8,height=4)












