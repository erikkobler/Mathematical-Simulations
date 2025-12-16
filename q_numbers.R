library(dplyr)
library(ggplot2)

qn_calculate_q_number = function(n) {
  if(n<=0) {
    return(NULL)
  }
  else if(n==1 | n==2) {
    return(1)
  }
  else if(n>=3){
    return(qn_calculate_q_number(n - qn_calculate_q_number(n-1)) +
             qn_calculate_q_number(n - qn_calculate_q_number(n-2)))
  } else{return(NULL)}
  
  
}

qn_calculate_q_series = function(vector = 1:20) {
  output = vector(mode="integer",length = length(vector))
  for(i in 1:length(vector)) {
    message(paste("Processing n =",vector[i]))
    output[i] = qn_calculate_q_number(vector[i])
  }
  output = data.frame(Sequence=vector,Q_numbers=output)
  
  
  return(output)
}

qn_search_q_series = function(n , df) {
  if("Sequence" %in% colnames(df) & "Q_numbers" %in% colnames(df)) {
    temp = which(df$Sequence == n)
    if(length(temp) == 0) {
      return(NULL)
    } else if(length(temp==1)) {
      return(df$Q_numbers[temp])
    } else {
      warning("ERROR in function: qn_search_q_series -> multiple entries")
      return(NULL)
    }
    
  }
  else {
    warning("df has false format")
    return(NULL)
  }
  
  
}

qn_smart_calculate_q_series_up_to = function(max.out = 30 , predefined_df=NULL) {
  
  if(is.data.frame(predefined_df)) {
    df = predefined_df
    sequence=(1+max(df$Sequence)):max.out
  } else {
    df = data.frame(Sequence=1:2,Q_numbers=c(1,1))
    sequence=3:max.out
  }
  
  qn1 = 0
  qn2 = 0
  qn11 = 0
  qn21 = 0

    
  for(n in sequence) {
    
    qn1 = qn_search_q_series(n-1,df)
    if(is.null(qn1)) {
      warning("qn1 equals NULL")
      qn1 = qn_calculate_q_number(n-1)
    } else { }
    
    qn2 = qn_search_q_series(n-2,df)
    if(is.null(qn2)) {
      warning("qn2 equals NULL")
      qn2 = qn_calculate_q_number(n-2)
    }  else { }
    
    
    qn11 = qn_search_q_series(n-qn1 , df)
    if(is.null(qn11)) {
      warning("qn11 equals NULL")
      qn11 = qn_calculate_q_number(n-qn1)
    }  else { }
    
    qn21 = qn_search_q_series(n-qn2 , df)
    if(is.null(qn21)) {
      warning("qn21 equals NULL")
      qn21 = qn_calculate_q_number(n-qn2)
    }  else { }
    
    q_number = qn11 + qn21
    temp= data.frame(Sequence=n , Q_numbers=q_number)
    df = rbind(df,temp)
    
  }
  
    return(df)
  
}

qn_cut_q_series = function(cut_by_column="Sequence",lower = 1 , upper = 50, df) {
  if(cut_by_column=="Sequence") {
    temp = df[which(df[[1]]>=lower & df[[1]]<=upper),]
  } else if(cut_by_column=="Q_numbers") {
    temp = df[which(df[[2]]>=lower & df[[2]]<=upper),]
  } else {
    warning("column not found")
    temp=df
  }
  
  return(temp)
}

qn_expand_q_series = function(df,increase_vec=c(10,1000)) {
  #smart-expanding the q-series in batches
  for(i in 1:increase_vec[1]) {
    print(paste(i,"/",increase_vec[1],": ","increasing Q-numbers by ",increase_vec[2],sep=""))
    df = qn_smart_calculate_q_series_up_to(max(df$Sequence)+increase_vec[2],df)
  }
  print(paste("total increase:",increase_vec[1]*increase_vec[2],"Q-numbers",sep=" "))
  print(paste("total Q-numbers after expanding:",nrow(df)))
  return(df)
}

qn_thin_q_series = function(df , keep_every = 10) {
  df = df[which(df$Sequence %% keep_every == 0),]
  message("Q-series thinned. No expansion possible anymore. Only recommended for plotting long series.")
  return(df)
}



df= qn_smart_calculate_q_series_up_to(1000)
df=qn_expand_q_series(df,c(10,5000))

plot1=df %>%
 ggplot(aes(Sequence,Q_numbers)) + geom_line()+theme_minimal()
ggsave("plots/q_numbers.jpg",plot1,device="jpeg",width=20,height=10)


df2 = qn_thin_q_series(df,keep_every = 10) 
#df2 = qn_thin_q_series(df,keep_every = 200)
plot2=df2 %>%
  ggplot(aes(Sequence,Q_numbers)) + geom_line() + theme_minimal()

ggsave("plots/q_numbers_thin.jpg",plot2,device="jpeg",width=20,height=10)

write.csv2(df,file="data/q_numbers.csv")


