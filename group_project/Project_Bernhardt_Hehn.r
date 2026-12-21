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

# function collecting statistics about a run
# input : statistics: a per-run summary derived from sim_run$statistics
# output: data fram containing: peak_concurrent_infected, total_ever_infected, extinction_day
summarize_run <- function(statistics) {
    infected <- statistics[, "infected"]
    susceptible <- statistics[, "susceptible"]
    extinction_rows <- which(infected == 0)

    data.frame(
        peak_concurrent_infected = max(infected),
        total_ever_infected = infected[1] + sum(pmax(0, -diff(susceptible))),
        extinct = length(extinction_rows) > 0,
        extinction_day = if (length(extinction_rows)) {
            unname(statistics[extinction_rows[1], "day"])
        } else {
            NA_integer_
        }
    )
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

rzero <- function(c, a, y) {
    (c * a * (1-y)) / y
}

# function to plot the metrics against the parameter change
# input :   outname: name of resulting pdf to save
#              data: The dataframe containing the metrics
#         parameter: The parameter to map against
#     [description]: The parameters description (defaults to empty)
# [legend_position]: Position of the legend (defaults to topright)
# output: 
plot_metrics <- function(outname, data, parameter, description="", legend_position="topright") {
    pdf(paste0(outname, ".pdf"))
    par(mar = c(5,4,4,5) + 0.1)
    on.exit(dev.off())

    colors <- c("blue", "red", "green")

    x <- data[[parameter]]
    peak <- data[["peak_concurrent_infected"]]
    total <- data[["total_ever_infected"]]
    extinction <- data[["extinction_day"]]

    # Left axis: infection measures
    left_y <- c(peak, total)
    left_ylim <- range(left_y, na.rm = TRUE)
    if (left_ylim[1] > 0) left_ylim[1] <- 0

    plot(
         x = x,
         y = peak,
         xlab = paste(description, parameter),
         ylab = "individuals",
         ylim = left_ylim,
         type="l",
         lwd=2,
         col=colors[1]
    )
    lines(
        x = x,
        y = total,
        lwd = 2,
        col = colors[2]
    )

    # Right axis: extinction day
    right_ylim <- range(extinction, na.rm = TRUE)
    if (!all(is.finite(right_ylim))) right_ylim <- c(0, 1)
    if (right_ylim[1] == right_ylim[2]) right_ylim <- right_ylim + c(-0.5, 0.5)

    valid_days <- extinction[is.finite(extinction)]

    if (length(valid_days)) {
        day_min <- floor(min(valid_days))
        day_max <- ceiling(max(valid_days))

        # Give the axis a nonzero range if all observed days are the same.
        if (day_min == day_max) {
            day_min <- day_min - 1
            day_max <- day_max + 1
        }

        par(new = TRUE)
        plot(
            x, extinction,
            type = "b",
            lwd = 2,
            col = colors[3],
            axes = FALSE,
            xlab = "",
            ylab = "",
            ylim = c(day_min, day_max)
        )

        axis(4, at = seq(day_min, day_max, by = 1))
        mtext("Extinction day", side = 4, line = 3)
    }

    legend(legend_position,
           legend = c("Peak concurrent infected individuals",
                    "Total ever infected",
                    "Extinction day"),
           col = colors,
           lty = 1,
           lwd = 2,
           bg = "white"
    )
}

# ----- Perform simulation and gather statistics ----- 

# study dynamics for a, y and c
#simulate(days, N0, Ni, y, c, a)
# days <- 60
# N0   <- 10000
# Ni   <- N0*0.01
days <- 60
N0   <- 10000
Ni   <- N0*0.01

# set range for iteration
rosabluemchen <- 6
set_range <- seq(from=0, to=1, length.out=rosabluemchen)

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
trans_summary <- data.frame()
rec_summary <- data.frame()
con_summary <- data.frame()
rzero_summary <- data.frame()

# run loop for all three parameters
for (x in set_range) {
    cat("run simulation over parameter range of transmissability a with a:",x,"\n")
    sim_run <- simulate(days=days,
                        N0=N0,
                        Ni=Ni,
                        y=0.1,
                        c=5, 
                        a=x
                       )
    # collect infected population over n days
    run_summary <- summarize_run(sim_run$statistics)
    run_summary$a <- x
    trans_summary <- rbind(trans_summary, run_summary)
    trans_stats <- cbind(trans_stats, sim_run$statistics[, "infected"])

    colnames(trans_stats)[ncol(trans_stats)] <- paste0("a=", x)
    rzero_summary <- rbind(rzero_summary, data.frame("rzero" = rzero(c=5, a=x, y=0.1),
                                                     "peak" = trans_summary[["peak_concurrent_infected"]][length(trans_summary[["peak_concurrent_infected"]])],
                                                     "total" = trans_summary[["total_ever_infected"]][length(trans_summary[["total_ever_infected"]])],
                                                     "extinction" = trans_summary[["extinction_day"]][length(trans_summary[["extinction_day"]])]))


    cat("run simulation over parameter range of recovery y with y:",x,"\n")
    sim_run <- simulate(days=days,
                        N0=N0,
                        Ni=Ni,
                        y=x,
                        c=5, 
                        a=0.1
                       )
    # collect infected population over n days
    run_summary <- summarize_run(sim_run$statistics)
    run_summary$y <- x
    rec_summary <- rbind(rec_summary, run_summary)
    rec_stats <- cbind(rec_stats, sim_run$statistics[, "infected"])

    colnames(rec_stats)[ncol(rec_stats)] <- paste0("y=", x)
    rzero_summary <- rbind(rzero_summary, data.frame("rzero" = rzero(c=5, a=0.1, y=x),
                                                     "peak" = rec_summary[["peak_concurrent_infected"]][length(rec_summary[["peak_concurrent_infected"]])],
                                                     "total" = rec_summary[["total_ever_infected"]][length(rec_summary[["total_ever_infected"]])],
                                                     "extinction" = rec_summary[["extinction_day"]][length(rec_summary[["extinction_day"]])]))

    cat("run simulation for contacts in range 0 to 50 (steps of 10) with c:",x* rosabluemchen * 10,"\n")
    sim_run <- simulate(days=days,
                        N0=N0,
                        Ni=Ni,
                        y=0.1,
                        c=(x * rosabluemchen * 10), 
                        a=0.1
                       )
    # collect infected population over n days
    run_summary <- summarize_run(sim_run$statistics)
    run_summary$c <- x * rosabluemchen * 10
    con_summary <- rbind(con_summary, run_summary)
    con_stats <- cbind(con_stats, sim_run$statistics[, "infected"])

    colnames(con_stats)[ncol(con_stats)] <- paste0("c=", x * rosabluemchen * 10)
    rzero_summary <- rbind(rzero_summary, data.frame("rzero" = rzero(c=(x  * rosabluemchen* 10), a=0.1, y=0.1),
                                                     "peak" = con_summary[["peak_concurrent_infected"]][length(con_summary[["peak_concurrent_infected"]])],
                                                     "total" = con_summary[["total_ever_infected"]][length(con_summary[["total_ever_infected"]])],
                                                     "extinction" = con_summary[["extinction_day"]][length(con_summary[["extinction_day"]])]))
}
# plot infected pop progression over a parameter space for transmissability
plot_statistics("results/transmissability_plot", trans_stats)
# plot infected pop progression over a parameter space for recovery
plot_statistics("results/recovery_plot", rec_stats)
# plot infected pop progression over a parameter space for contacts
plot_statistics("results/contact_plot", con_stats)

# plot metrics
plot_metrics("results/vary_a", trans_summary, "a", "probability of infection on contact", "bottomright")
plot_metrics("results/vary_y", rec_summary, "y", "probability of recovery")
plot_metrics("results/vary_c", con_summary, "c", "number of 'potentially infectious contacts' per day", "bottomright")

print(rzero_summary)

pdf("results/scatterplot.pdf")
plot(
    x = rzero_summary[["rzero"]],
    y = rzero_summary[["peak"]],
    log = "xy"
)
points(
    x = rzero_summary[["rzero"]],
    y = rzero_summary[["total"]],
    col = "green"
)
points(
    x = rzero_summary[["rzero"]],
    y = rzero_summary[["extinction"]],
    col = "red"
)
abline(
    v = 1
)
invisible(dev.off())
