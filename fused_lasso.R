


library("genlasso")



packages <- c("readxl", "tidyr", "dplyr", "tibble", "sf", "ggplot2", "scales", 
              "stringr")

lapply(packages, library, character.only = TRUE)

source("functions_plotting.R")



##########################################################################
#---Basic example
##########################################################################

set.seed(0)
#---Create graph
edges = c(1,2,2,3,3,4,4,5,5,6,6,7,7,8)
gr = graph(edges=edges,directed=FALSE)
#---Plot graph
plot(gr)
#---Create data
y = c(1,1,0,1,1,0,0,0) + rnorm(8,0,0.05)
print(y)

#---Compute fused lasso
a1 = fusedlasso(y,graph=gr)

plot(a1,numbers=TRUE)


#---Extract 5 fused fits
a = coef(a1,nlam=5)



#---Create tibble with the fused lasso (for easy plotting)
df_beta <- NULL
for (j in 1:ncol(a$beta)) {
  df <- tibble(node_idx=1:length(y), beta=a$beta[,j], lambda=a$lambda[j], fuse_idx=j)
  df_beta <- bind_rows(df_beta, df)
}

df_data <- tibble(node_idx=1:length(y), y=y)

#---Plot data
plot_scatter_lines(df_data, "node_idx", "y")



#---First fuse fit
df_current <- df_beta %>% filter(fuse_idx==1) #select first fuse fit
number_of_groups <- length(unique(df_current$beta)) #number of groups in first fuse fit
title <- sprintf("number of groups: %d", number_of_groups) 
plot_scatter_lines(df_current %>% mutate(lambda=as.factor(lambda)), 
                   "node_idx", "beta", "lambda",
                   title=title)



#---Second fuse fit
df_current <- df_beta %>% filter(fuse_idx==2) #select this fuse fit
number_of_groups <- length(unique(df_current$beta)) #number of groups in this fuse fit
title <- sprintf("number of groups: %d", number_of_groups)
plot_scatter_lines(df_current %>% mutate(lambda=as.factor(lambda)), 
                   "node_idx", "beta", "lambda",
                   title=title) #plot this fuse fit, each unique value on the y-axis corresponds to one group

unique_values <- unique(df_current$beta) #unique values that define each group in the this fuse fit
for (j in 1:number_of_groups) {
  cat('----------------\n')
  cat('----------------\n')
  cat(sprintf('group idx: %d\n', j)) #group idx
  
  nodes_in_group <- which(df_current$beta==unique_values[j]) #nodes that belong to current group idx
  cat('nodes in group:\n')
  cat(nodes_in_group, '\n')
}



#---Third fuse fit
df_current <- df_beta %>% filter(fuse_idx==3) #select third fuse fit
number_of_groups <- length(unique(df_current$beta)) #number of groups in this fuse fit
title <- sprintf("number of groups: %d", number_of_groups)
plot_scatter_lines(df_current %>% mutate(lambda=as.factor(lambda)), 
                   "node_idx", "beta", "lambda",
                   title=title) #plot this fuse fit, each unique value on the y-axis corresponds to one group

unique_values <- unique(df_current$beta) #unique values that define each group in the this fuse fit
for (j in 1:number_of_groups) {
  cat('----------------\n')
  cat('----------------\n')
  cat(sprintf('group idx: %d\n', j)) #group idx
  
  nodes_in_group <- which(df_current$beta==unique_values[j]) #nodes that belong to current group idx
  cat('nodes in group:\n')
  cat(nodes_in_group, '\n')
}



#---Fourth fuse fit
df_current <- df_beta %>% filter(fuse_idx==4) #select fourth fuse fit
number_of_groups <- length(unique(df_current$beta)) #number of groups in this fuse fit
title <- sprintf("number of groups: %d", number_of_groups)
plot_scatter_lines(df_current %>% mutate(lambda=as.factor(lambda)), 
                   "node_idx", "beta", "lambda",
                   title=title) #plot this fuse fit, each unique value on the y-axis corresponds to one group

unique_values <- unique(df_current$beta) #unique values that define each group in this fuse fit
for (j in 1:number_of_groups) {
  cat('----------------\n')
  cat('----------------\n')
  cat(sprintf('group idx: %d\n', j)) #group idx
  
  nodes_in_group <- which(df_current$beta==unique_values[j]) #nodes that belong to current group idx
  cat('nodes in group:\n')
  cat(nodes_in_group, '\n')
}









##########################################################################
#---Sentiment data
##########################################################################

out <- load("climate_sentiment.RData")
df

#---Check data
data_check <- df %>% mutate(data_ratio = ifelse(TTw > 0, NTw / TTw, 1),
                                        data_rel_ratio = ifelse(TTw > 0, NTw / E_input, 1),
                                        data_raw_residual = NTw - E_input,
                                        data_pearson_residual = ifelse(TTw > 0, data_raw_residual / sqrt(E_input), 0))

#---Residuals and TTw, average over weeks and countries
data_summ <- data_check %>% group_by(week_idx, country) %>% 
  summarise(data_pearson_residual.mean_per_week_per_country=mean(data_pearson_residual),
            TTw.sum_per_week_per_country=sum(TTw))

#---Plot data residuals per week and per country (all in one plot)
plot_scatter_lines(data_summ,
                   "week_idx", "data_pearson_residual.mean_per_week_per_country", "country")


#---Select only Spain
df_y <- data_summ %>% filter(country=="Spain") %>%
  select(week_idx, data_pearson_residual.mean_per_week_per_country) %>% 
  rename(y=data_pearson_residual.mean_per_week_per_country)
# df_y <- data_summ %>% filter(country=="Spain") %>%
#   select(week_idx, TTw.sum_per_week_per_country) %>% 
#   rename(y=TTw.sum_per_week_per_country)
#---Renumber week_idx
df_y$week_idx <- match(df_y$week_idx, sort(unique(df_y$week_idx)))


#---Plot data for Spain
plot_scatter_lines(df_y, "week_idx", "y")


n <- nrow(df_y)
edges <- NULL
for (j in 1:(n-1)) {
  edges <- c(edges, j, j+1)
}
gr <- graph(edges=edges, directed=FALSE)
# plot(gr)

a1 <- fusedlasso(df_y$y,graph=gr,gamma = 0)

plot(a1,numbers=TRUE)


a <- coef(a1,nlam=12)



df_beta <- NULL
for (j in 1:ncol(a$beta)) {
  df <- tibble(week_idx=1:n, beta=a$beta[,j], lambda=a$lambda[j], fuse_idx=j)
  df_beta <- bind_rows(df_beta, df)
}



#---Plot data for Spain
plot_scatter_lines(df_y, "week_idx", "y")





#---First fuse fit
df_current <- df_beta %>% filter(fuse_idx==1) #select first fuse fit
number_of_groups <- length(unique(df_current$beta)) #number of groups in first fuse fit
title <- sprintf("number of groups: %d", number_of_groups) 
plot_scatter_lines(df_current %>% mutate(lambda=as.factor(lambda)), 
                   "week_idx", "beta", "lambda",
                   title=title)





#---Second fuse fit
df_current <- df_beta %>% filter(fuse_idx==2) #select second fuse fit
number_of_groups <- length(unique(df_current$beta)) #number of groups in this fuse fit
title <- sprintf("number of groups: %d", number_of_groups)
plot_scatter_lines(df_current %>% mutate(lambda=as.factor(lambda)), 
                   "week_idx", "beta", "lambda",
                   title=title) #plot this fuse fit, each unique value on the y-axis corresponds to one group

unique_values <- unique(df_current$beta) #unique values that define each group in the this fuse fit
for (j in 1:number_of_groups) {
  cat('----------------\n')
  cat('----------------\n')
  cat(sprintf('group idx: %d\n', j)) #group idx
  
  nodes_in_group <- which(df_current$beta==unique_values[j]) #nodes that belong to current group idx
  cat('nodes in group:\n')
  cat(nodes_in_group, '\n')
}

df_current_with_data <- bind_rows(df_current %>% mutate(type="fuse"), 
                                  df_y %>% rename(beta=y) %>% select(week_idx, beta) %>% 
                                    mutate(type="data")) %>% mutate(type=as.factor(type))
plot_scatter_lines(df_current_with_data, "week_idx", "beta", "type", 
                   palette_idx=1) #plot fuse and data together





#---5th fuse fit
df_current <- df_beta %>% filter(fuse_idx==5) #select fifth fuse fit
number_of_groups <- length(unique(df_current$beta)) #number of groups in this fuse fit
title <- sprintf("number of groups: %d", number_of_groups)
plot_scatter_lines(df_current %>% mutate(lambda=as.factor(lambda)), 
                   "week_idx", "beta", "lambda",
                   title=title) #plot this fuse fit, each unique value on the y-axis corresponds to one group

unique_values <- unique(df_current$beta) #unique values that define each group in the this fuse fit
for (j in 1:number_of_groups) {
  cat('----------------\n')
  cat('----------------\n')
  cat(sprintf('group idx: %d\n', j)) #group idx
  
  nodes_in_group <- which(df_current$beta==unique_values[j]) #nodes that belong to current group idx
  cat('nodes in group:\n')
  cat(nodes_in_group, '\n')
}

df_current_with_data <- bind_rows(df_current %>% mutate(type="fuse"), 
                                  df_y %>% rename(beta=y) %>% select(week_idx, beta) %>% 
                                    mutate(type="data")) %>% mutate(type=as.factor(type))
plot_scatter_lines(df_current_with_data, "week_idx", "beta", "type", 
                   palette_idx=1) #plot fuse and data together





#---10th fuse fit
df_current <- df_beta %>% filter(fuse_idx==10) #select 10th fuse fit
number_of_groups <- length(unique(df_current$beta)) #number of groups in this fuse fit
title <- sprintf("number of groups: %d", number_of_groups)
plot_scatter_lines(df_current %>% mutate(lambda=as.factor(lambda)), 
                   "week_idx", "beta", "lambda",
                   title=title) #plot this fuse fit, each unique value on the y-axis corresponds to one group

unique_values <- unique(df_current$beta) #unique values that define each group in this fuse fit
for (j in 1:number_of_groups) {
  cat('----------------\n')
  cat('----------------\n')
  cat(sprintf('group idx: %d\n', j)) #group idx
  
  nodes_in_group <- which(df_current$beta==unique_values[j]) #nodes that belong to current group idx
  cat('nodes in group:\n')
  cat(nodes_in_group, '\n')
}

df_current_with_data <- bind_rows(df_current %>% mutate(type="fuse"), 
                                  df_y %>% rename(beta=y) %>% select(week_idx, beta) %>% 
                                    mutate(type="data")) %>% mutate(type=as.factor(type))
plot_scatter_lines(df_current_with_data, "week_idx", "beta", "type", 
                   palette_idx=1) #plot fuse and data together





