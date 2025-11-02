set.seed(611)
bus_arrival_gap = rexp(1000,0.1) # since the gaps are exponentially distributed
bus_arrival_time = numeric(1000) # initialzed the arrival times of buses

for (i in 2:1000){ # used the gaps to calculate time of arrivals of buses
  bus_arrival_time[i] = bus_arrival_time[i-1] + bus_arrival_gap[i-1];
}

hist(bus_arrival_gap)
hist(bus_arrival_time)

#Assuming that no person arrives after the last bus
#Assuming that arrival of person is uniformly distributed
person_arrival = runif(1000, min = 0, max = max(bus_arrival_time))

mean(bus_arrival_gap)

waiting_time = numeric(length(person_arrival))

for (i in 1:length(person_arrival))
{
  for (j in 1:(length(bus_arrival_gap)-1))
  {
    if(person_arrival[i] == 0){waiting_time[i] = 0}
    else if(person_arrival[i] > bus_arrival_time[j] & person_arrival[i] <= bus_arrival_time[j+1]){
      waiting_time[i] = bus_arrival_time[j+1] - person_arrival[i]
    }
  }
}
waiting_time
mean(waiting_time)

hist(person_arrival)
hist(bus_arrival_gap)
hist(waiting_time)

