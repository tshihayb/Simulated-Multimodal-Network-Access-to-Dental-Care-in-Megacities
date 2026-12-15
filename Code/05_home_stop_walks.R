# 05_home_stop_walks.R: every home's walk on the walking network to every bus stop and every metro entrance.
#
# A trip that starts on foot takes the stop or the metro entrance nearest on foot (among the stops a trip can usefully start from, as the
# route search decides); this step measures the walks it chooses from.
# The walks are measured as 02_walk_distances.R measures a facility's walk to a stop or an entrance, on the same network with the same joins
# (Code/lib/walk_network.R), but each search runs from the stop or the entrance: a stop is reached where it joins the pavement (its own short
# join, from the kerb place to the pavement, is not counted), an entrance at its door or where it joins the pavement, whichever is nearer on
# foot. A home is reached at its walking join (the step from its building to the line is not counted); a home on the stop's or entrance's own
# line goes the direct way along it. The pavements of private streets only at a walk's start or end: each search runs on the open arcs and
# every arc into a point outside the open piece(s) its source touches.
# Checks (printed; the run stops if one fails): (1) the same searches, read at the 766 facilities, give step 02's walks from the facilities
# to these stops and entrances (walk_clinic_stops_s1.rds): every pair, so the walk is the same both ways; (2) three facilities used as
# sources in the same way give step 02's walks from every home to them (walk_distances_s1.rds).
# Storage: integer decimetres (divide by 10 for metres), NA = no walk.
# Inputs: as 02_walk_distances.R (data record: networks/walk/, points/facility_centres.csv, points/homes_uniform_s1.csv); for the checks,
#   walk_clinic_stops_s1.rds and walk_distances_s1.rds (step 02; output folder, else the data record's checkpoints/)
# Output (output folder): home_stop_walks_s1.rds: home_stop_dm (homes x stops) and home_entrance_dm (homes x entrances); homes (id and the
#   outcome of its join); stops (code, name, kind); entrances (codes); note
# Run from the repository's top folder:
#   Rscript Code/05_home_stop_walks.R 1                                         (about 35 minutes)
#   Rscript Code/05_home_stop_walks.R 1 --homes 200 --stops 64 --entrances 16   (a test: 200 homes spread over the sample, the walks to
#                                                                                 the first 64 stops and the first 16 entrances)
# Another sample of homes can be run with its number, from points/homes_s<n>.csv (id, x, y in UTM zone 38N).
source("Code/paths.R")
suppressMessages({ library(data.table); library(igraph) }); options(warn = 1)
ARGS <- commandArgs(TRUE); SAMPLE <- if (length(ARGS) && !startsWith(ARGS[1], "--")) as.integer(ARGS[1]) else 1L
opt <- function(name) if (name %in% ARGS) as.integer(ARGS[match(name, ARGS) + 1L]) else NA_integer_
NHOMES <- opt("--homes"); NSTOPS <- opt("--stops"); NENTR <- opt("--entrances")
stopifnot(!is.na(SAMPLE), is.na(NHOMES) || NHOMES >= 1L, is.na(NSTOPS) || NSTOPS >= 0L, is.na(NENTR) || NENTR >= 0L)
F_HOMES <- if (SAMPLE == 1L) drec("points", "homes_uniform_s1.csv") else drec("points", sprintf("homes_s%d.csv", SAMPLE))
F_OUT <- outp(sprintf("home_stop_walks_s%d.rds", SAMPLE))
T0 <- Sys.time(); say <- function(...) { m <- paste0(...); cat(sprintf("[%5.0f s] ", as.numeric(difftime(Sys.time(), T0, units = "secs"))), m, "\n", sep = ""); flush.console() }
tick <- function(...) { cat(sprintf("[%5.0f s] ", as.numeric(difftime(Sys.time(), T0, units = "secs"))), ..., "\n", sep = ""); flush.console() }
fm <- function(x) format(x, big.mark = ",", scientific = FALSE, trim = TRUE)
toi <- function(x) { y <- round(x * 10); y[!is.finite(y)] <- NA; storage.mode(y) <- "integer"; y }
STEP <- "start"
run <- function() {
  say("05_home_stop_walks.R, sample ", SAMPLE, if (!is.na(NHOMES) || !is.na(NSTOPS) || !is.na(NENTR)) sprintf(" (test: homes %s, stops %s, entrances %s)",
      if (is.na(NHOMES)) "all" else NHOMES, if (is.na(NSTOPS)) "all" else NSTOPS, if (is.na(NENTR)) "all" else NENTR) else "", ", run of ", format(Sys.time(), "%d %b %Y, %H:%M"))
  source("Code/lib/walk_network.R", local = TRUE)   # the network; the joins of the facilities (FC), stops (SJ), entrances (EJ) and homes (H, HJ)
  STEP <<- "the homes' stops and entrances"
  nH <- nrow(H); hsa <- hsb <- rep(NA_integer_, nH); hw <- ht <- rep(NA_real_, nH)
  hsa[hl] <- LB$sa[hk[hl]]; hsb[hl] <- LB$sb[hk[hl]]; hw[hl] <- LB$sw[hk[hl]]; ht[hl] <- HJ$t[hl]
  fa_ <- LB$sa[FC$ck]; fb_ <- LB$sb[FC$ck]; fw_ <- LB$sw[FC$ck]; ft_ <- FC$ct
  TGT <- unique(c(hsa[hl], hsb[hl], fa_, fb_)); ma <- match(hsa, TGT); mb <- match(hsb, TGT); mfa <- match(fa_, TGT); mfb <- match(fb_, TGT)
  US <- if (is.na(NSTOPS)) SCODE else head(SCODE, NSTOPS); UE <- if (is.na(NENTR)) ECODE else head(ECODE, NENTR)   # every stop and every entrance (a test: the first ones)
  MS <- matrix(NA_integer_, nrow(H), length(US), dimnames = list(H$id, US)); ME <- matrix(NA_integer_, nrow(H), length(UE), dimnames = list(H$id, UE)); HA <- which(hl)
  FCHK <- head(which(cf == cf[1]), 3)   # three facilities as sources, for check 2
  SRC <- rbind(rbindlist(lapply(US, function(s) { ix <- SIDX[[s]]; data.table(kind = "stop", code = s, node = SJ$node[ix], w = SJ$full_m[ix] - SJ$stretch_m[ix]) })),
               rbindlist(lapply(UE, function(e) { ip <- EPI[[e]]
                 data.table(kind = "entrance", code = e, node = c(ED$door_node[match(e, ECODE)], EP$a[ip], EP$b[ip]), w = c(0, EP$t[ip] * EP$w[ip], (1 - EP$t[ip]) * EP$w[ip])) })),
               rbindlist(lapply(FCHK, function(f) data.table(kind = "facility", code = as.character(FC$id[f]), node = c(fa_[f], fb_[f]), w = c(ft_[f] * fw_[f], (1 - ft_[f]) * fw_[f])))))
  stopifnot(all(SRC$w >= -1e-9), !anyNA(SRC$node))
  SRC[, src := paste(kind, code)]; S1 <- unique(SRC[, .(src, kind, code)]); SRC[, sid := match(src, S1$src)]
  SK <- SRC[, .(key = paste(sort(unique(comp[node])), collapse = " ")), by = sid]; S1[, key := SK$key[match(seq_len(.N), SK$sid)]]   # each source's open piece(s)
  say(sprintf("stops %s and entrances %s (one search from each, and from 3 facilities for check 2); the open pieces they touch: %s", fm(length(US)), fm(length(UE)),
              paste(sprintf("piece %s: %d", names(table(S1$key)), as.integer(table(S1$key))), collapse = "; ")))
  same_stop <- function(s, a, b, t, w) {   # a stop joined to the line (a, b) of the home or facility: the direct way along it (Inf if none)
    out <- rep(Inf, length(a)); ix <- SIDX[[s]]; nd <- SJ$node[ix]
    for (j in which(a %in% nd & b %in% nd)) { ra <- ix[nd == a[j]]; rb <- ix[nd == b[j]]
      for (ra_ in ra) for (rb_ in rb) { s_ <- SJ$stretch_m[ra_]
        if (abs(SJ$stretch_m[rb_] - s_) < 1e-9 && abs((SJ$full_m[ra_] - s_) + (SJ$full_m[rb_] - s_) - w[j]) < 1e-6) out[j] <- min(out[j], abs((SJ$full_m[ra_] - s_) - t[j] * w[j])) } }
    out }
  same_ent <- function(e, a, b, t, w) {   # an entrance joined to the line (a, b): the direct way along it (Inf if none)
    out <- rep(Inf, length(a)); for (q in EPI[[e]]) { j <- which(a == EP$a[q] & b == EP$b[q] & abs(w - EP$w[q]) < 1e-6); if (length(j)) out[j] <- pmin(out[j], abs(EP$t[q] - t[j]) * w[j]) }
    out }
  CS <- readRDS(ckpt(sprintf("walk_clinic_stops_s%d.rds", SAMPLE), if (SAMPLE == 1L) "4a0e31b8"))
  stopifnot(identical(rownames(CS$stop_join), as.character(FC$id)), identical(rownames(CS$entrance_join), as.character(FC$id)))
  G1 <- list(n = 0L, same = 0L, one = 0L, worse = 0L, reach = 0L, gap = 0); WHC <- list()
  STEP <<- "the walks"
  t2 <- Sys.time(); done <- 0L
  for (key in unique(S1$key)) {
    P <- as.integer(strsplit(key, " ")[[1]]); keep <- OPEN | !(comp[VV] %in% P)   # every open arc, and every arc into a point outside the open piece(s) the source touches
    si <- which(S1$key == key); nv <- length(si); A <- SRC[sid %in% si]; li <- match(A$sid, si)
    g <- make_graph(as.vector(rbind(c(UU[keep], nB + li), c(VV[keep], A$node))), n = nB + nv, directed = TRUE); wg <- c(WW[keep], A$w)
    for (ch in split(seq_len(nv), ceiling(seq_len(nv) / 32))) {
      Dm <- distances(g, v = nB + ch, to = TGT, mode = "out", weights = wg, algorithm = "dijkstra")
      for (r in seq_along(ch)) {
        z <- si[ch[r]]; d <- Dm[r, ]; kd <- S1$kind[z]; cd <- S1$code[z]
        if (kd == "facility") { f <- match(cd, as.character(FC$id)); v <- pmin(d[ma] + ht * hw, d[mb] + (1 - ht) * hw)
          sl <- which(hl & hk == FC$ck[f]); if (length(sl)) v[sl] <- pmin(v[sl], abs(ht[sl] - FC$ct[f]) * hw[sl])
          WHC[[cd]] <- toi(v); next }
        va <- pmin(d[ma[HA]] + ht[HA] * hw[HA], d[mb[HA]] + (1 - ht[HA]) * hw[HA])   # read at every home with a join
        va <- pmin(va, if (kd == "stop") same_stop(cd, hsa[HA], hsb[HA], ht[HA], hw[HA]) else same_ent(cd, hsa[HA], hsb[HA], ht[HA], hw[HA]))
        if (kd == "stop") MS[HA, match(cd, US)] <- toi(va) else ME[HA, match(cd, UE)] <- toi(va)
        vf <- pmin(d[mfa] + ft_ * fw_, d[mfb] + (1 - ft_) * fw_)   # check 1: read at the facilities
        vf <- pmin(vf, if (kd == "stop") same_stop(cd, fa_, fb_, ft_, fw_) else same_ent(cd, fa_, fb_, ft_, fw_)); a <- toi(vf)
        b <- if (kd == "stop") CS$stop_join[, cd] else CS$entrance_join[, cd]
        G1$n <- G1$n + length(a); G1$reach <- G1$reach + sum(is.na(a) != is.na(b)); ok <- !is.na(a) & !is.na(b); dd <- abs(a[ok] - b[ok])
        G1$same <- G1$same + sum(dd == 0L); G1$one <- G1$one + sum(dd == 1L); G1$worse <- G1$worse + sum(dd > 1L); if (length(dd)) G1$gap <- max(G1$gap, max(dd) / 10)
      }
      done <- done + length(ch); el <- as.numeric(difftime(Sys.time(), t2, units = "secs"))
      tick(sprintf("   searches done %d of %d (%.0f s; about %.0f s to go)", done, nrow(S1), el, el / done * (nrow(S1) - done)))
    }
    rm(g, wg, keep); gc(verbose = FALSE)
  }
  say(sprintf("searches from %s sources done (%.0f s)", fm(nrow(S1)), as.numeric(difftime(Sys.time(), t2, units = "secs"))))
  STEP <<- "the summaries"
  mainp <- as.character(cf[1]); OS <- S1[kind != "facility" & key != mainp]
  say(sprintf("   stops and entrances not on the main walking network (the facilities' open piece): %d stops; %d entrances", sum(OS$kind == "stop"), sum(OS$kind == "entrance")))
  STEP <<- "the checks"
  say(sprintf("CHECK 1: the searches from the stops and entrances, read at the 766 facilities, against step 02's walks from the facilities to them: pairs %s; reach differs %s; the same to 0.1 m %s; 0.1 m apart (rounding) %s; farther apart %s; largest gap %.1f m",
              fm(G1$n), fm(G1$reach), fm(G1$same), fm(G1$one), fm(G1$worse), G1$gap))
  stopifnot(G1$reach == 0L, G1$worse == 0L)
  WHS <- readRDS(ckpt(sprintf("walk_distances_s%d.rds", SAMPLE)))$walk_home_facility_dm; WHS <- WHS[match(H$id, rownames(WHS)), , drop = FALSE]; stopifnot(!anyNA(rownames(WHS)))
  for (cd in names(WHC)) { a <- WHC[[cd]]; b <- WHS[, cd]; ok <- !is.na(a) & !is.na(b); dd <- abs(a[ok] - b[ok])
    say(sprintf("CHECK 2, facility %s as a source: its walks to every home against step 02's walks from it: homes %s; reach differs %s; the same to 0.1 m %s; largest gap %.1f m",
                cd, fm(length(a)), fm(sum(is.na(a) != is.na(b))), fm(sum(dd == 0L)), if (length(dd)) max(dd) / 10 else 0))
    stopifnot(sum(is.na(a) != is.na(b)) == 0L, all(dd <= 1L)) }
  rm(WHS)
  STEP <<- "the files"
  nst <- rowSums(!is.na(MS)); nen <- rowSums(!is.na(ME))
  say(sprintf("homes with a walk to at least one stop %s, to every stop %s; to at least one entrance %s; homes x stops with a walk %s of %s; homes x entrances %s of %s",
              fm(sum(nst > 0)), fm(sum(nst == ncol(MS))), fm(sum(nen > 0)), fm(sum(!is.na(MS))), fm(length(MS)), fm(sum(!is.na(ME))), fm(length(ME))))
  saveRDS(list(home_stop_dm = MS, home_entrance_dm = ME, homes = data.table(id = H$id, outcome = HJ$out), stops = data.table(code = US, name = SNAME[match(US, SCODE)], kind = SKIND[match(US, SCODE)]),
               entrances = UE, note = c("The walk from every home to every bus stop and every metro entrance on the walking network (05_home_stop_walks.R).",
               "home_stop_dm, home_entrance_dm: the walk from where the home joins the walking network to where the stop (or entrance) joins it, integer decimetres, NA = no walk; the stop's own short join and the home's step to its line are not counted (as in the walks of 02_walk_distances.R).",
               if (SAMPLE == 1L) "Sample 1 (uniform homes)." else sprintf("Sample %d.", SAMPLE))), F_OUT)
  say(sprintf("written %s (%s MB, MD5 %s)", basename(F_OUT), fm(round(file.size(F_OUT) / 1e6, 1)), unname(tools::md5sum(F_OUT))))
}
tryCatch(run(), error = function(e) { cat("STOPPED at step:", STEP, ":", conditionMessage(e), "\n"); quit(status = 1) })
