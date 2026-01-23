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

if (full_mapping==TRUE) {
  mappings = list()
  
  
  
  
}


# MAPPING -----------------------------------------------------------------

# FALSE by default, so it does not execute the full mapping when sourcing the script
if(full_mapping == TRUE) {
  GLOBAL_STEPSIZE = 0.01
  LOCAL_STEPSIZE = 0.001
  MAX_r = 4.00
  min_r = 0.00
  max_r = min_r + GLOBAL_STEPSIZE
  df_list = list()
  counter=0
  
  while(max_r <= MAX_r   ) {
    print(paste0("-------From ",min_r," to ",max_r,"--------"))
    counter = counter +1
    df = vary_pop_and_rate(min_pop = 0,
                           max_pop = 1,
                           step_pop = 0.05,
                           iterations = 2000,
                           min_rate = min_r,
                           max_rate = max_r,
                           step_rate = LOCAL_STEPSIZE)
    
    df_list[[counter]] <- df
    min_r = max_r + LOCAL_STEPSIZE
    max_r = min_r + GLOBAL_STEPSIZE - LOCAL_STEPSIZE
  }
  df_final = dplyr::bind_rows(df_list)
  
  df_final = df_final %>%
    arrange(starting_population,growth_rate)
  
  write.csv2(x = df_final,file = "map_total.csv")
  
  work_df = df_final %>%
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












