# ---------- Group Project for Computational Ecology I ---------
# Topic     : The temporal dynamics of infectious diseases 
# Supervisor: Max Schmid
# Authors   : Adrian Bernhardt, Samuel Hehn

# ----- Define functions for simulation -----

# function to initialize matrix for population N0
# input : N0: number of individuals in starting population
# output: matrix containing population N0, all in 'susceptible' state
init_pop <- function(N0) {
    pop_matrix <- matrix(data=c(rep("susceptible", N0)),
                         nrow=N0,
                         ncol=1,
                         dimnames=list(NULL, "state")
                        )
    return (pop_matrix)
}

# function to initialize statistics object for starting population N0
# input : pop_matrix: matrix of individuals in a population
# output: statistics object containing initial statistics for day 0
init_statistics <- function(pop_matrix) {
    statistics <- matrix(data=c(0, sum(pop_matrix[,"state"] == "susceptible"), sum(pop_matrix[,"state"] == "infected"), sum(pop_matrix[,"state"] == "recovered")),
                         nrow=1,
                         ncol=4,
                         dimnames=list(NULL, c("day", "susceptible", "infected", "recovered"))
                        )
    return (statistics)
}

# function to initially infect population with disease
# input : pop_matrix: matrix of individuals in a population
#                 Ni: number of individuals to be infected
# output: population matrix with updated infection states
init_disease <- function(pop_matrix, Ni) {
    # randomly sample N individuals in population to infect with disease
    pop_sample <- sample(seq_len(nrow(pop_matrix)), Ni)
    pop_matrix[pop_sample, "state"] = "infected"

    return (pop_matrix)
}

# function to recover infected individuals by chance
# input : pop_matrix: matrix of individuals in a population
#                  y: probability of recovery
# output: population matrix with updated recovery states
recovery <- function(pop_matrix, y) {
    # check if y is in range 0 to 1
    if (y < 0 || y > 1) {
        stop(paste0("Invalid value for y: ", y, ". Value is a probability and must lie between 0 and 1"))
    }

    # loop through infected individuals and check if one recovers
    for (i in which(pop_matrix[,"state"] == "infected")) {
        r <- runif(n=1, min=0, max=1)
        if (r <= y) {
            pop_matrix[i,"state"] <- "recovered"
        }
    }
    return (pop_matrix)
}

# function for infected individuals to infect susceptible individuals by chance
# input : pop_matrix: matrix of individuals in a population
#                  c: number of "potentially infectious contacts" per day
#                  a: probability of infection of susceptible, if in contact with infected individual
# output: population matrix with updated infection states
infection <- function(pop_matrix, c, a) {
    # check if c and a are in range 0 to 1
    if (c < 0 || a < 0 || a > 1) {
            stop(paste0("Invalid values in a: ", a, " or c: ", c, ". a is a probability and must lie between 0 and 1. c is the number of contacts per day and must be greater or equal to 0"))
        }
    
    # loop through every infected individual and extract contacts c
    for (i in which(pop_matrix[,"state"] == "infected")) {
        contacts <- sample(setdiff(seq_len(nrow(pop_matrix)), i), c)
        
        # loop through contacts with susceptible individuals and check if infection happens
        for (j in contacts) {
            r <- runif(n=1, min=0, max=1)
            if (pop_matrix[j, "state"] == "susceptible" && r <= a) {
                pop_matrix[j,"state"] <- "infected"
            }
        }
    }
    return (pop_matrix)
}

# function initializing population and statistics and run the simulation on given parameters
# input : days: number of days the simulation should be run 
#           N0: number of individuals in starting population
#           Ni: number of individuals to be infected at the beginning
#            y: probability of recovery
#            c: number of "potentially infectious contacts" per day
#            a: probability of infection of susceptible, if in contact with infected individual 
# output: list of final population matrix and statistics object
simulate <- function(days, N0, Ni, y, c, a) {
    # check if N0 and days are valid
    if (N0 <= 0 || days <= 0) {
        stop(paste0("Invalied values in N0: ", N0, " or days: ", days , ". Values must be natural numbers greater than 0"))
    }

    # initialize population, introdcue disease and initialize statistics
    pop <- init_pop(N0)
    pop <- init_disease(pop, Ni)
    stats <- init_statistics(pop)
    
    # simulate daily events
    for (t in 1:days) {
        # update population matrix
        pop <- recovery(pop, y)
        pop <- infection(pop, c, a)

        # update statistics
        stats <- rbind(stats,
                       c(t, sum(pop[,"state"] == "susceptible"), sum(pop[,"state"] == "infected"), sum(pop[,"state"] == "recovered"))
                      )
    }
    return (list(population=pop, statistics=stats))
}

# function to plot the change over time in a population in a statistics object
# input : outname: name of resulting pdf to save
#      statistics: non-empty statistics object with at least two columns. First column is always on the x-axis
# output:
plot_statistics <- function(outname, statistics) {
    # extract statistics columns and generate n different colors
    stat_cols <- colnames(statistics[,-1])
    colors <- rainbow(length(stat_cols))

    # generate plot with all columns included
    pdf(paste0(outname, ".pdf"))
    # loop over all columns to create plot
    for (i in 1:length(stat_cols)) {
        if (i == 1) {
            plot(x=statistics[,1],
                 y=statistics[,i+1],
                 ylim=c(0, max(statistics)),
                 xlab="days",
                 ylab="number of individuals",
                 type="l",
                 lwd=2,
                 col=colors[i]
                )
        } else {
            points(x=statistics[,1],
                   y=statistics[,i+1],
                   type="l",
                   lwd=2,
                   col=colors[i]
                  )
        }
    }
    legend("topright",
           legend=stat_cols,
           col=colors,
           lty=1,
           bg="white"
          )
    invisible(dev.off)
}

# ----- Perform simulation and gather statistics ----- 


# study dynamics for a, y and c
#simulate(days, N0, Ni, y, c, a)
days <- 60
N0   <- 10000
Ni   <- N0*0.01

# ------------------------------ #
# check dynamics for alpha of 0-1, Set N0=10.000, Ni=100, y=0.1, c=5
trans_stats <- matrix(data=1:days,
                      nrow=days,
                      ncol=1,
                      dimnames=list(NULL, "day")
                     )
# check dynamics for gamma of 0-1, Set N0=10.000, Ni=100, a=0.1, c=5
rec_stats <- matrix(data=1:days,
                    nrow=days,
                    ncol=1,
                    dimnames=list(NULL, "day")
                   )
# check dynamics for contacts in range 0 to 50 (steps of 5), Set N0=10.000, Ni=100, a=0.1, y=0.1
con_stats <- matrix(data=1:days,
                    nrow=days,
                    ncol=1,
                    dimnames=list(NULL, "day")
                   )
# run loop for all three parameters
for (a in 0:10) {
    cat("run simulation over parameter range of transmissability a with a:",a*0.1,"\n")
    sim_run <- simulate(days=days,
                        N0=N0,
                        Ni=Ni,
                        y=0.1,
                        c=5, 
                        a=(a * 0.1)
                       )
    # collect infected population over n days
    trans_stats <- cbind(trans_stats, sim_run$statistics[, "infected"])
    colnames(trans_stats)[ncol(trans_stats)] <- paste0("a=", a * 0.1)

    cat("run simulation over parameter range of recovery y with y:",y*0.1,"\n")
    sim_run <- simulate(days=days,
                        N0=N0,
                        Ni=Ni,
                        y=(y * 0.1),
                        c=5, 
                        a=0.1
                       )
    # collect infected population over n days
    rec_stats <- cbind(rec_stats, sim_run$statistics[, "infected"])
    colnames(rec_stats)[ncol(rec_stats)] <- paste0("y=", y * 0.1)

    cat("run simulation for contacts in range 0 to 50 (steps of 5) with c:",c*5,"\n")
    sim_run <- simulate(days=days,
                        N0=N0,
                        Ni=Ni,
                        y=0.1,
                        c=c*5, 
                        a=0.1
                       )
    # collect infected population over n days
    con_stats <- cbind(con_stats, sim_run$statistics[, "infected"])
    colnames(con_stats)[ncol(con_stats)] <- paste0("c=", c * 5)
}
# plot infected pop progression over a parameter space for transmissability
plot_statistics("results/transmissability_plot", trans_stats)
# plot infected pop progression over a parameter space for recovery
plot_statistics("results/recovery_plot", rec_stats)
# plot infected pop progression over a parameter space for contacts
plot_statistics("results/contact_plot", con_stats)

