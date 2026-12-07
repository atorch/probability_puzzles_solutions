## Three men (A, B, and C) fight a duel, taking turns to shoot: A goes first, then B, then C, and so on
## A fires at B, B fires at C, and C fires at A; if you hit your target, you fire at the next person on your next turn
## A and C hit their targets with probability 0.5, B hits with probability 0.75
## What's the probability that A wins the duel?

## A reader pointed out that A can do better by deliberately missing (firing in the air)
## as long as B and C are both still standing -- let's check both versions of the duel

set.seed(112233)

pr_hit <- c(A=0.5, B=0.75, C=0.5)

get_next_alive <- function(person, alive) {
    ## Note: turns go A, B, C, A, B, C, ... skipping anyone who has been shot
    duelists <- names(alive)
    idx <- match(person, duelists)
    for(offset in seq_len(length(duelists) - 1)) {
        candidate <- duelists[(idx + offset - 1) %% length(duelists) + 1]
        if(alive[candidate]) return(candidate)
    }
}

get_winner <- function(a_fires_in_the_air=FALSE) {
    alive <- c(A=TRUE, B=TRUE, C=TRUE)
    shooter <- "A"

    while(sum(alive) > 1) {
        ## Note: your target is always the next person (who is still alive) in the turn order
        target <- get_next_alive(shooter, alive)

        ## Note: A only misses on purpose while all three are standing -- once it's a two-person duel, he shoots to kill
        deliberate_miss <- a_fires_in_the_air && shooter == "A" && all(alive)

        if(!deliberate_miss && runif(1) < pr_hit[[shooter]]) {
            alive[target] <- FALSE
        }

        shooter <- get_next_alive(shooter, alive)
    }

    return(names(alive)[alive])
}

## Pen and paper solution: start with the two-person duels (see the hint)
## The duel restarts whenever both shooters miss
pr_first_shooter_wins <- function(pr_hit_first, pr_hit_second) {
    return(pr_hit_first / (1 - (1 - pr_hit_first) * (1 - pr_hit_second)))
}

## If A hits B, it's C's turn to shoot at A
pr_a_wins_vs_c <- (1 - pr_hit[["C"]]) * pr_first_shooter_wins(pr_hit[["A"]], pr_hit[["C"]])  # 1/3

## If B hits C, it's A's turn to shoot at B
pr_a_wins_vs_b <- pr_first_shooter_wins(pr_hit[["A"]], pr_hit[["B"]])  # 4/7

## The three-person duel restarts if A, B, and C all miss
pr_all_miss <- prod(1 - pr_hit)  # 1/16

## A shoots at B: p = (1/2)*(1/3) + (1/2)*(3/4)*(4/7) + (1/16)*p
correct_answer <- 128/315
(pr_hit[["A"]] * pr_a_wins_vs_c + (1 - pr_hit[["A"]]) * pr_hit[["B"]] * pr_a_wins_vs_b) / (1 - pr_all_miss)

## A fires in the air: p = (3/4)*(4/7) + (1/4)*(1/2)*p
correct_answer_a_fires_in_the_air <- 24/49
(pr_hit[["B"]] * pr_a_wins_vs_b) / (1 - (1 - pr_hit[["B"]]) * (1 - pr_hit[["C"]]))

n_simulations <- 10^5

simulations <- replicate(n_simulations, get_winner())
table(simulations) / n_simulations  # A wins 128/315, B wins 8/35, C wins 23/63
t.test(simulations == "A", mu=correct_answer)

simulations_a_fires_in_the_air <- replicate(n_simulations, get_winner(a_fires_in_the_air=TRUE))
table(simulations_a_fires_in_the_air) / n_simulations  # A wins 24/49, B wins 24/49, C wins 1/49
t.test(simulations_a_fires_in_the_air == "A", mu=correct_answer_a_fires_in_the_air)

## Firing in the air is better for A: 24/49 is around 0.49, compared to 128/315 which is around 0.41
## Intuition: if A misses on purpose, the first person to be shot is either C (by B) or A (by C),
## and if C is the one who goes down, A gets the first shot in a two-person duel against B
