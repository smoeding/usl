# print.R --- Test function print

library(usl)

dfr <- data.frame(load=c(1, 2, 4, 6, 8, 10), 
                  tput=c(1, 2, 4, 6, 8, 10))

u <- usl(tput ~ load, dfr)

options(digits=3)

print(u)

