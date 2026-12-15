# routing.R: the transfer rules of the transit graph (functions only; sourced by the route search, 08_route_search.R).
#
# A route may not begin or end with a transfer other than a metro line change or a change of bus route at the same stop, and no two
# transfers follow each other. To search only such routes, each node of the transit graph is split by its transfer state and the least
# route is searched on the split graph (the state graph):
#   @2   the start (no ride yet);
#   @0   after a ride;
#   @1m  after a metro line change, or after a change that may end a route (a change of bus route at the same stop);
#   @1f  after any other transfer.
# A ride may follow any state; a line change (or a change that may end a route) only the start or a ride; any other transfer only a ride.

suppressWarnings(suppressMessages({ library(igraph) }))
MM_TR <- "metro_metro_transfer"; FORB <- c("bus_bus_exact", "metro_bus", "metro_bus_manual", "bus_bus_proximity", "bus_bus_standard")
ENDOK <- "bus_bus_exact"; RIDES <- c("metro_line", "bus_route")

# the state graph of transit graph gr: endok, the changes that may end a route (and start one, at no extra state);
# end_free (not used by the route search): a metro line change taken from the start state weighs 0, and a line change after a ride can
# also lead, at 0, into an end-only state @1e (no link leaves it)
build_valid_variant <- function(gr, endok, end_free = FALSE) {
  ETx <- as.character(E(gr)$edge_type); EWx <- E(gr)$weight; el <- as_edgelist(gr, names = TRUE); u <- el[, 1]; w <- el[, 2]
  is_mmc <- ETx == MM_TR | ETx %in% endok; is_forb <- (ETx %in% FORB) & !(ETx %in% endok); is_trav <- !(is_mmc | is_forb)
  ti <- which(is_trav); mi <- which(is_mmc); fi <- which(is_forb); st <- c("@2", "@0", "@1m", "@1f")
  mw <- rep(EWx[mi], 2L); if (end_free) mw[seq_along(mi)][ETx[mi] == MM_TR] <- 0          # the copies from the start state come first
  edf <- rbind(data.frame(from = paste0(rep(u[ti], times = 4L), rep(st, each = length(ti))), to = paste0(rep(w[ti], times = 4L), "@0"), weight = rep(EWx[ti], 4L), orig_eid = rep(ti, 4L)),
               data.frame(from = paste0(rep(u[mi], times = 2L), rep(c("@2", "@0"), each = length(mi))), to = paste0(rep(w[mi], times = 2L), "@1m"), weight = mw, orig_eid = rep(mi, 2L)),
               data.frame(from = paste0(u[fi], "@0"), to = paste0(w[fi], "@1f"), weight = EWx[fi], orig_eid = fi))
  if (end_free) { mt <- which(ETx == MM_TR); edf <- rbind(edf, data.frame(from = paste0(u[mt], "@0"), to = paste0(w[mt], "@1e"), weight = 0, orig_eid = mt)); st <- c(st, "@1e") }
  vdf <- data.frame(name = as.vector(t(outer(V(gr)$name, st, paste0))))
  gvv <- graph_from_data_frame(edf, directed = TRUE, vertices = vdf); E(gvv)$weight <- edf$weight; E(gvv)$orig_eid <- edf$orig_eid; gvv }
