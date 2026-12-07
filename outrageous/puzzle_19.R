## Sequel to getting_serious/puzzle_11.R -- a proposed new puzzle, see https://github.com/atorch/probability_puzzles/issues/51
## Same duel: A, B, and C take turns in that order, and each fires at the next person who is still standing
## A and C hit their targets with probability 0.5, B hits with probability 0.75
## New rule: while all three are standing, a duelist may fire into the air instead
## Also new: an asteroid is coming -- before every shot, with probability delta, it hits and kills everyone (nobody wins)
## Each duelist wants to be the sole survivor, and decides (possibly at random) based only on who is standing and whose turn it is
## It turns out that in equilibrium all three duelists randomize
## As delta goes to zero, what's the probability that the asteroid kills everyone?

## Without the asteroid, the only equilibrium of this kind is the degenerate one where everyone fires into the air forever
## The asteroid makes delay costly, which is why the existence of an equilibrium is guaranteed (Fink 1964, Takahashi 1964)

set.seed(191919)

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

## Note: pr_shoot is each duelist's probability of shooting (instead of firing into the air) while all three are standing
get_winner <- function(pr_shoot, delta) {
    alive <- c(A=TRUE, B=TRUE, C=TRUE)
    shooter <- "A"

    while(sum(alive) > 1) {
        if(runif(1) < delta) return("asteroid")

        target <- get_next_alive(shooter, alive)

        ## Note: in a two-person duel, nobody fires into the air (it only gives your opponent a free shot)
        shoots <- !all(alive) || runif(1) < pr_shoot[[shooter]]

        if(shoots && runif(1) < pr_hit[[shooter]]) {
            alive[target] <- FALSE
        }

        shooter <- get_next_alive(shooter, alive)
    }

    return(names(alive)[alive])
}

## Two-person duels: probability that the first shooter wins, and that the second shooter wins
## The duel restarts if the asteroid misses twice and both shooters miss
pr_duel_wins <- function(pr_hit_first, pr_hit_second, delta) {
    r <- 1 - delta
    denominator <- 1 - r^2 * (1 - pr_hit_first) * (1 - pr_hit_second)
    return(c(first=r * pr_hit_first / denominator, second=r^2 * (1 - pr_hit_first) * pr_hit_second / denominator))
}

get_equilibrium <- function(delta) {
    r <- 1 - delta

    ## If A hits B, it's C's turn to shoot at A
    after_a_hits_b <- pr_duel_wins(pr_hit[["C"]], pr_hit[["A"]], delta)
    a_A <- after_a_hits_b[["second"]]
    a_C <- after_a_hits_b[["first"]]

    ## If B hits C, it's A's turn to shoot at B
    after_b_hits_c <- pr_duel_wins(pr_hit[["A"]], pr_hit[["B"]], delta)
    b_A <- after_b_hits_c[["first"]]
    b_B <- after_b_hits_c[["second"]]

    ## If C hits A, it's B's turn to shoot at C
    after_c_hits_a <- pr_duel_wins(pr_hit[["B"]], pr_hit[["C"]], delta)
    c_B <- after_c_hits_a[["first"]]
    c_C <- after_c_hits_a[["second"]]

    ## A duelist who randomizes must be indifferent between shooting and firing into the air
    ## If A fires into the air, it's B's turn; if A hits B, A's chance of winning becomes a_A
    ## So A's chance of winning at the start of B's turn must equal a_A, and at the start of his own turn it's r * a_A
    ## At the start of B's turn: either B hits C (then A wins with probability b_A), or B and C both miss and it's A's turn again
    ## That gives a_A = r * h_B * b_A + r^3 * (1 - h_B) * (1 - h_C) * a_A, where h is the probability of shooting *and* hitting
    ## Similarly for B and C:
    ## b_B = r * h_C * c_B + r^3 * (1 - h_C) * (1 - h_A) * b_B
    ## c_C = r * h_A * a_C + r^3 * (1 - h_A) * (1 - h_B) * c_C
    ## Each condition is linear in each h, so B's indifference pins down h_C given h_A,
    ## A's indifference pins down h_B given h_C, and C's indifference pins down h_A given h_B
    get_h_C <- function(h_A) b_B * (1 - r^3 * (1 - h_A)) / (r * c_B - r^3 * (1 - h_A) * b_B)
    get_h_B <- function(h_C) a_A * (1 - r^3 * (1 - h_C)) / (r * b_A - r^3 * (1 - h_C) * a_A)
    get_h_A <- function(h_B) c_C * (1 - r^3 * (1 - h_B)) / (r * a_C - r^3 * (1 - h_B) * c_C)

    ## Going around the circle (A to C to B and back to A) has to bring us back to the same h_A
    h_A <- uniroot(function(h_A) get_h_A(get_h_B(get_h_C(h_A))) - h_A, c(0, 1), tol=1e-15)$root
    h_C <- get_h_C(h_A)
    h_B <- get_h_B(h_C)
    pr_shoot <- c(A=h_A, B=h_B, C=h_C) / pr_hit

    ## Everyone must be randomizing for the indifference conditions to apply
    stopifnot(all(pr_shoot > 0 & pr_shoot < 1))

    ## Note: we never need pr_shoot to get A's and C's chances of winning, only for B's
    pr_win <- c(A=r * a_A, B=r^2 * (1 - h_A) * b_B, C=c_C)

    return(list(pr_shoot=pr_shoot, pr_win=c(pr_win, asteroid=1 - sum(pr_win))))
}

## Let's check the equilibrium via simulation at a fixed (smallish) delta
delta <- 0.01
equilibrium <- get_equilibrium(delta)
equilibrium

n_simulations <- 10^5
simulations <- replicate(n_simulations, get_winner(equilibrium$pr_shoot, delta))
table(simulations) / n_simulations  # Compare to equilibrium$pr_win
t.test(simulations == "A", mu=equilibrium$pr_win[["A"]])
t.test(simulations == "asteroid", mu=equilibrium$pr_win[["asteroid"]])

## A is indifferent: his chance of winning is unchanged if he always shoots, or always fires into the air
simulations_a_always_shoots <- replicate(n_simulations, get_winner(replace(equilibrium$pr_shoot, "A", 1), delta))
t.test(simulations_a_always_shoots == "A", mu=equilibrium$pr_win[["A"]])

simulations_a_always_fires_in_the_air <- replicate(n_simulations, get_winner(replace(equilibrium$pr_shoot, "A", 0), delta))
t.test(simulations_a_always_fires_in_the_air == "A", mu=equilibrium$pr_win[["A"]])

## As delta goes to zero, the duelists shoot less and less often (roughly 10, 21, and 16 times delta for A, B, and C)
## Their chances of winning approach their chances right after hitting their targets in the original duel:
## 1/3 for A (C shoots first), 3/7 for B (A shoots first), and 1/7 for C (B shoots first)
## So the asteroid -- which almost never hits on any given turn -- kills everyone with probability 1 - 1/3 - 3/7 - 1/7 = 2/21
correct_answer <- 2/21
deltas <- setNames(10^-(1:6), paste0("delta=", 10^-(1:6)))
sapply(deltas, function(delta) get_equilibrium(delta)$pr_shoot / delta)
sapply(deltas, function(delta) get_equilibrium(delta)$pr_win)
c(A=1/3, B=3/7, C=1/7, asteroid=correct_answer)
