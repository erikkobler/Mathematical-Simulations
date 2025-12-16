library(ggplot2)
library(dplyr)


# FUNCTIONS ---------------------------------------------------------------
create_sequence = function(n=100) {
  vec = rep.int(0,n)
  return(vec)
}

simple_step = function(vec) {
  steps = sample(c(-1,1),length(vec),replace = T)
  vec = vec + steps
  return(vec)
} 

iterate_steps = function(vec,n=100,time_control=NA,time_max=NA,
                         time_display_interval=NA) {
  seq = vec
  if(!is.na(time_control) & !is.na(time_max) & !is.na(time_display_interval)) {
    time_counter= trunc(time_control/time_display_interval) 
  }
  
  for(i in 1:n) {
    seq = simple_step(seq)
    
    if(!is.na(time_control) & !is.na(time_max) & !is.na(time_display_interval)) {
      time_control=time_control+1*length(seq)
      if(trunc(time_control/time_display_interval) > time_counter) {
        time_counter= time_counter +1
        print(paste("time control: ",round((time_control/time_max)*100,2),"%",sep=""))
      }
    }
    
  }
  return(seq)
}

simulate_sequence = function(n_integers,iterations,time_control=NA,time_max=NA,
                             time_display_interval=NA) {
  
  seq = create_sequence(n_integers)
  seq = iterate_steps(seq,iterations,time_control,time_max,time_display_interval)
  
  return(seq)
  
}

run_n_simulations = function(runs=10,n_integers=100,iterations=100,time_control=NA,time_max=NA,
                             time_display_interval=NA) {
  index=0
  df = data.frame(index=vector(mode = "integer",length=0) , sequence=vector(mode = "integer",length=0),
                  sample_size =vector(mode = "integer",length=0),
                  iterations= vector(mode = "integer",length=0))
  
  
  for(i in 1:runs) {
    index = rep(i,n_integers)
    sample_size = rep(n_integers,n_integers)

    seq = simulate_sequence(n_integers = n_integers,iterations = iterations,
                            time_control=time_control,time_max=time_max,
                            time_display_interval=time_display_interval)
    
    temp = data.frame(index=index,sequence=seq,sample_size)
    df = rbind(df,temp)
    
    if(!is.na(time_control) & !is.na(time_max) & !is.na(time_display_interval)) {
      time_control = time_control + n_integers*iterations

    }
  }
  
  df$index = as.factor(df$index)
  df$sample_size = n_integers
  df$iterations = iterations
  
  
  
  return(df)
}

run_each_n_different_simulations = function(runs=1, n_integers=100 ,
                                            iteration_vec=seq(100,1000,by=100),
                                            time_display_interval=NA) {
  
  df = data.frame(index=vector(mode = "integer",length=0) ,
                  sequence=vector(mode = "integer",length=0),
                  sample_size=vector(mode = "integer",length=0),
                  iterations= vector(mode = "integer",length=0))
  
  time_control = 0
  time_max = runs*sum(n_integers)*sum(iteration_vec)
  
  if(time_display_interval==0 | is.na(time_display_interval)) {
    time_display_interval = time_max*0.01
  } else if(time_display_interval<1 & time_display_interval>0) {
    time_display_interval=time_max*time_display_interval
  } else {}
  
  for(j in n_integers) {
    for(i in iteration_vec) {
      df = rbind(df,run_n_simulations(runs,n_integers = j , iterations = i,
                                    time_control=time_control,time_max = time_max,
                                    time_display_interval=time_display_interval))
    
      time_control = time_control + runs*j*i
    
    
    }
  }

  
  df$iterations = as.factor(df$iterations)
  df$sample_size=as.factor(df$sample_size)
  
  df = df %>%
    relocate(sample_size,iterations,.before = index)
  
  return(df)
  
}

calculate_distribution = function(simulation_seq) {
  summary = simulation_seq %>%
    group_by(sample_size,iterations,index) %>%
    summarise(mean = mean(sequence),
              sd = sd(sequence))
  
  simulation_seq = right_join(simulation_seq,summary,by=c("sample_size","iterations","index"))
  simulation_seq = simulation_seq %>%
    mutate(standardized_sequence = (sequence-mean)/sd ,
           sd_category = factor(trunc(standardized_sequence))) %>%
    ungroup()
  return(simulation_seq)
}

summarise_distribution = function(distribution) {
  counts = distribution %>%
    group_by(sample_size,iterations,index) %>%
    count(sd_category)
  
  summary = distribution %>%
    group_by(sample_size,iterations,index) %>%
    summarise(mean = mean(mean),
              sd = mean(sd))
  
  total = left_join(summary,counts,by=c("sample_size","iterations","index")) %>%
    group_by(sample_size,iterations,index) %>%
    mutate(proportion = n/sum(n),
           prop_perc =  round(proportion*100,2) )
  
  return(total)
}


# SIMULATION --------------------------------------------------------------

#simulate a normal distribution
simulation = run_each_n_different_simulations(runs=1000,
                                              n_integers = c(100,200),
                                              iteration_vec = c(100,200),
                                              time_display_interval = 0.05)

distribution = calculate_distribution(simulation)


summary = summarise_distribution(distribution)


# PLOTS -------------------------------------------------------------------

#plots by sample size and number of iterations. Multiple runs are taken together.
plot1=ggplot(distribution,aes(standardized_sequence))  + geom_histogram(aes(y=after_stat(density)),bins=100) +
  geom_line(aes(y=dnorm(standardized_sequence)),color="blue",linewidth=0.8) +
  geom_vline(xintercept = seq(-3,3,by=1),col="red")+
  facet_grid(iterations~sample_size)

plot2=distribution %>%
  filter(sample_size==last(sample_size) & iterations==last(iterations)) %>%
  ggplot(aes(standardized_sequence))  + geom_histogram(aes(y=after_stat(density)),bins=100) +
  geom_line(aes(y=dnorm(standardized_sequence)),color="blue",linewidth=0.8) +
  geom_vline(xintercept = seq(-3,3,by=1),col="red")



plot3=ggplot(summary,aes(sd_category,proportion)) + geom_col() + facet_grid(iterations~sample_size)


ggsave("plots/moivre_laplace_faceted.jpg",plot1,device="jpeg",height=8,width=6)
ggsave("plots/moivre_laplace_total.jpg",plot2,device="jpeg",height=8,width=6)
ggsave("plots/moivre_laplace_grouoped_sd.jpg",plot3,device="jpeg",height=8,width=6)


# PLAYGROUND --------------------------------------------------------------

temp=summary %>%
  group_by(sample_size,iterations,sd_category) %>%
  summarise(mean_prop = mean(proportion))


# CREATE A NORMAL DISTRIBUTION CURVE --------------------------------------------
x=distribution$standardized_sequence
density=dnorm(x)
normal_dist = geom_line(aes(x,density),color="blue",linewidth=1)
ggplot() + normal_dist

