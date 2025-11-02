set.seed(611);

person_arrival = runif(1000, min = 0, max = 60)
person_arrival
bus_arrival = c(0, 4, 8, 20, 24, 36, 40, 44, 48, 60)

waiting_time = numeric(length(person_arrival)) #initialized this to store waiting times

#This loop checks in which interval the person has come and calculates
#the waiting time accordingly
for (i in 1:length(person_arrival))
{
  for (j in 1:(length(bus_arrival)-1))
  {
    if(person_arrival[i] == 0){waiting_time[i] = 0}
    else if(person_arrival[i] > bus_arrival[j] & person_arrival[i] <= bus_arrival[j+1]){
      waiting_time[i] = bus_arrival[j+1] - person_arrival[i]
    }
  }
}
waiting_time
mean(waiting_time)
#Plotted to check the waiting_time and Person_arrival distribution
hist(waiting_time, breaks = seq(0, max(waiting_time) + 4, by = 4))
hist(person_arrival, breaks = seq(0, max(person_arrival) + 4, by = 4))


#-------------------------------------------------------------------------------
# Arrival vs departure curve

# Calculate departure time
departure_time = person_arrival + waiting_time
# Plot arrival vs departure curve
plot(sort(person_arrival), 
     departure_time[order(person_arrival)], 
     type = "l",
     col = "blue", 
     lwd = 2,
     xlab = "Person Arrival Time (minutes)", 
     ylab = "Departure Time (minutes)",
     main = "Arrival vs Departure Curve",
     xaxt = "n")          # suppressing default x-axis

# Added custom x-axis every 4 minutes to make it look good
axis(1, at = seq(0, 60, by = 4))
#-------------------------------------------------------------------------------

# Ploting person arrival vs waiting time
plot(sort(person_arrival), 
     waiting_time[order(person_arrival)], 
     type = "l",         
     col = "red", 
     lwd = 2,
     xlab = "Person Arrival Time (minutes)", 
     ylab = "Waiting Time (minutes)",
     main = "Arrival Time vs Waiting Time",
     xaxt = "n")          # suppressed default x-axis

# Added custom x-axis every 4 minutes
axis(1, at = seq(0, 60, by = 4))

#-------------------------------------------------------------------------------




hist(person_arrival)

#-------------------------------------------------------------------------------

#Checking how increasing the no of samples influences the average waitng time
set_Of_mean = numeric(100000)
converged_at = 0;
for (X in 2:100000)
{
  person_arrival = runif(X, min = 0, max = 60);
  waiting_time = numeric(length(person_arrival));
  
  for (i in 1:length(person_arrival))
  {
    for (j in 1:(length(bus_arrival)-1))
    {
      if(person_arrival[i] == 0){waiting_time[i] = 0}
      else if(person_arrival[i] > bus_arrival[j] & person_arrival[i] <= bus_arrival[j+1]){
        waiting_time[i] = bus_arrival[j+1] - person_arrival[i];
      }
    }
  }
  
  set_Of_mean[X] = mean(waiting_time);
  converged_at = converged_at + 1;
  if(abs(set_Of_mean[X] - set_Of_mean[X-1]) < 0.001){break;}
}

set_Of_mean = set_Of_mean[set_Of_mean > 0]
set_Of_mean
converged_at
plot(set_Of_mean)
