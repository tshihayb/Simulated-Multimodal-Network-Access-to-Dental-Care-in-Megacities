# 06_stop_walks.R: the walk between every two bus stops, for the model's walk-or-ride rule.
#
# For every trip whose first and last stops differ, 12 times the walk between them is compared with the chosen ride's route-choice
# score; the trip walks if that is less (the route search applies the rule; this script measures the walks).
# The walk is measured on the walking network (data record, networks/walk/; its open arcs), from the first stop's own joins (its kerb
# place to the pavement, or a rapid-bus stop's platform point: full_m in stop_joins.csv) to the last stop's, the least over their join
# points; two stops joined to the same line are walked along it directly (consecutive join rows of a stop with the same stretch and
# different points make a line). Every pair is searched in full.
# Check: the walk between the facing stop pairs measured on their own (networks/transit/facing_stop_pairs.csv) is never longer here.
# Inputs (data record): networks/walk/manifest.json, the arrays it lists, stop_joins.csv; networks/transit/facing_stop_pairs.csv
# Output (output folder): stop_walks.rds (walk_dm: from-stop rows x to-stop columns, integer decimetres, NA = no walk; stops; note)
# Run from the repository's top folder:
#   Rscript Code/06_stop_walks.R               (about 15 minutes)
#   Rscript Code/06_stop_walks.R --stops 64    (a test: the walks from the first 64 stops only)
source("Code/paths.R")
suppressMessages({ library(data.table); library(igraph) }); options(warn = 1, width = 250)
ARGS <- commandArgs(trailingOnly = TRUE); NSTOPS <- if ("--stops" %in% ARGS) as.integer(ARGS[match("--stops", ARGS) + 1L]) else NA_integer_
XO <- drec("networks", "walk")
P <- function(...) { s <- sprintf(...); cat(s, "\n", sep = ""); flush.console() }
fm <- function(x, d = 0) formatC(x, format = "f", digits = d, big.mark = ",")
t0 <- Sys.time(); fmin <- function() as.numeric(Sys.time() - t0, units = "mins")
MAN <- jsonlite::fromJSON(need(file.path(XO, "manifest.json"), "4e7232e8"))
rb <- function(name, what, size, signed = TRUE) { m <- MAN[[name]]; p <- need(file.path(XO, name), m$md5)
  v <- readBin(p, what, n = m$n + 1L, size = size, endian = "little", signed = signed); stopifnot(length(v) == m$n); v }
n <- MAN$n_nodes
AU <- rb("adj_u.i32", "integer", 4) + 1L; AV <- rb("adj_v.i32", "integer", 4) + 1L; AW <- rb("adj_w.f64", "double", 8); AP <- rb("adj_phase.u8", "integer", 1, signed = FALSE)
op <- AP == 1L
FSJ <- need(file.path(XO, "stop_joins.csv"), MAN[["stop_joins.csv"]]$md5)
SJ <- fread(FSJ, colClasses = c(code = "character")); SCODE <- unique(SJ$code); ns <- length(SCODE); SJ[, si := match(code, SCODE)]
ROWS <- if (is.na(NSTOPS)) seq_len(ns) else seq_len(min(NSTOPS, ns))   # the stops walked from (all, unless a test)
P("06_stop_walks.R run %s; walking network: points %s, open arcs %s; stops %s, join rows %s%s", format(Sys.time(), "%d %b %Y %H:%M"), fm(n), fm(sum(op)), fm(ns), fm(nrow(SJ)),
  if (is.na(NSTOPS)) "" else sprintf("; TEST: the walks from the first %d stops", length(ROWS)))
# ---- (1) every stop to every stop through the network: each stop a source joined to its join points at full_m, read at every
#      stop's join points plus full_m, the least over them ----
g <- make_graph(as.vector(rbind(c(AU[op], n + SJ$si), c(AV[op], SJ$node))), n = n + ns, directed = TRUE); w <- c(AW[op], SJ$full_m)
TG <- sort(unique(SJ$node)); jc <- match(SJ$node, TG)
WM <- matrix(NA_real_, ns, ns, dimnames = list(SCODE, SCODE)); done <- 0L; t1 <- Sys.time()
for (ch in split(ROWS, ceiling(ROWS / 32))) {
  Dm <- distances(g, v = n + ch, to = TG, mode = "out", weights = w, algorithm = "dijkstra")
  V <- Dm[, jc, drop = FALSE] + rep(SJ$full_m, each = length(ch)); M <- matrix(Inf, length(ch), ns)
  for (r in seq_len(nrow(SJ))) { j <- SJ$si[r]; M[, j] <- pmin(M[, j], V[, r]) }
  WM[ch, ] <- M; done <- done + length(ch)
  if (done %% 320 == 0 || done == length(ROWS)) { el <- as.numeric(difftime(Sys.time(), t1, units = "secs")); cat(sprintf("   %d of %d stops searched (%.0f s; about %.0f s to go)\n", done, length(ROWS), el, el / done * (length(ROWS) - done))); flush.console() }
}
rm(g, w); invisible(gc())
# ---- (2) two stops joined to the same line: walked along it directly ----
LN <- SJ[, { a <- node[-.N]; b <- node[-1]; ea <- full_m[-.N]; eb <- full_m[-1]; da <- stretch_m[-.N]; db <- stretch_m[-1]; k <- abs(da - db) < 1e-9 & a != b
  list(key = paste(pmin(a, b)[k], pmax(a, b)[k]), ta = ifelse(a < b, ea - da, eb - db)[k], da = da[k]) }, by = .(code, si)]
LN <- unique(LN, by = c("si", "key"), fromLast = TRUE)   # a stop's line kept once, by its last join row
SL <- merge(LN[, .(s = si, key, tb = ta, db = da)], LN[, .(e = si, key, ta, da)], by = "key", allow.cartesian = TRUE)[s != e]
SL[, direct := abs(ta - tb) + da + db]; SL <- SL[, .(direct = min(direct)), by = .(s, e)]
cur <- WM[cbind(SL$s, SL$e)]; better <- !is.finite(cur) | SL$direct < cur
WM[cbind(SL$s[better], SL$e[better])] <- SL$direct[better]
diag(WM) <- 0
WM[!is.finite(WM)] <- NA; WI <- matrix(as.integer(round(WM * 10)), ns, ns, dimnames = list(SCODE, SCODE))
WI <- WI[ROWS, , drop = FALSE]
P("searches done (%.1f min); stop pairs joined to the same line: %s (walked along it directly, shorter than through the network for %s); pairs with a walk %s of %s",
  fmin(), fm(nrow(SL)), fm(sum(better)), fm(sum(!is.na(WI)) - length(ROWS)), fm(length(ROWS) * (ns - 1)))
# ---- (3) check: never longer than the facing stop pairs' own walks ----
F2 <- fread(need(drec("networks", "transit", "facing_stop_pairs.csv"), "3e2dcf55"), colClasses = list(character = c("a", "b"))); F2 <- F2[!is.na(walk_m)]
F2 <- F2[a %chin% rownames(WI) & b %chin% rownames(WI)]   # both directions searched (all pairs, unless a test)
F2[, ab := WI[cbind(match(a, rownames(WI)), match(b, SCODE))] / 10]; F2[, ba := WI[cbind(match(b, rownames(WI)), match(a, SCODE))] / 10]
F2[, d2 := pmin(ab, ba) - walk_m]
P("CHECK (the facing stop pairs with a walk across, measured on their own): %s; the same to 0.1 m %s; longer here %d; shorter here %d (largest %s m)",
  fm(nrow(F2)), fm(sum(abs(F2$d2) < 0.051)), sum(F2$d2 > 0.051), sum(F2$d2 < -0.051), if (any(F2$d2 < -0.051)) fm(-min(F2$d2), 1) else "0")
stopifnot(all(F2$d2 <= 0.051))
asym <- abs(WI[, ROWS, drop = FALSE] - t(WI[, ROWS, drop = FALSE])); P("walks that differ by direction by more than 1 m: %s pairs (one-way corners: the walk is measured from the first stop to the last)", fm(sum(asym > 10, na.rm = TRUE) / 2))
F_OUT <- outp("stop_walks.rds")
saveRDS(list(walk_dm = WI, stops = SJ[match(SCODE, code), .(code, name, kind)], note = c(
  "The walk between every two bus stops on the walking network (data record, networks/walk/).",
  "walk_dm: rows the stop walked from, columns the stop walked to (stop_joins.csv order), integer decimetres, NA = no walk; from the first stop's kerb place (or rapid-bus platform point) to the last stop's, the least over their join points, on the open arcs; two stops joined to the same line walked along it directly; every pair searched in full.")), F_OUT)
P("written stop_walks.rds (%s MB, MD5 %s); done in %.1f min", fm(file.size(F_OUT) / 1e6, 1), md5_8(F_OUT), fmin())
