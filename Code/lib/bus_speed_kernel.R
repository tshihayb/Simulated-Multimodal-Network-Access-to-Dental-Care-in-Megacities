# bus_speed_kernel.R: the bus ride rule's moving times, as used by Supplementary Appendix Figure 9 (functions only; sourced by
#   Code/14_bus_speed_figure.R). The same rule as Code/lib/bus_ride_rule.R, written as two small functions for one hop or one
#   segment at a time (metres, m/s, seconds):
#   every bus speeds up and brakes at a steady 1.0 m/s2, from rest at each stop or station it passes and between lane pieces of
#   different top speeds.
#
# std_hops_time(L, V): the moving seconds of standard-bus hops of lengths L (m) at top speed V (m/s), summed: a hop at least V^2
#   long reaches V (L / V + V); a shorter one speeds up and brakes without reaching it (2 sqrt(L)).
# seg_time(L, Vt): the moving seconds of one rapid-bus segment given as its lane pieces in order, lengths L (m) and top speeds
#   Vt (m/s): a forward pass (speeding up) and a backward pass (braking) give the speed where two pieces meet; the segment starts
#   and ends at rest; each piece's time follows exactly from its start, end and top speeds.

std_hops_time <- function(L, V) sum(ifelse(L >= V^2, L / V + V, 2 * sqrt(L)))

seg_time <- function(L, Vt) {   # pieces in order; boundary speeds by the forward and backward passes; exact piece times
  n <- length(L); f <- numeric(n + 1L); g <- numeric(n + 1L)
  for (j in seq_len(n)) f[j + 1L] <- min(Vt[j], sqrt(min(f[j], Vt[j])^2 + 2 * L[j]))
  for (j in n:1) g[j] <- min(Vt[j], sqrt(min(g[j + 1L], Vt[j])^2 + 2 * L[j]))
  s <- pmin(f, g); s[1] <- 0; s[n + 1L] <- 0; t <- 0
  for (j in seq_len(n)) { u <- s[j]; w <- s[j + 1L]; V <- Vt[j]; p <- sqrt(L[j] + (u^2 + w^2) / 2)
    t <- t + if (p >= V) (V - u) + (L[j] - (V^2 - u^2) / 2 - (V^2 - w^2) / 2) / V + (V - w) else 2 * p - u - w }
  t }
