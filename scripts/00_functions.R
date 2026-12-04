# =====================================================================
# 00_functions.R  —  বারবার লাগে এমন function
# ---------------------------------------------------------------------
# এটা 00_config.R নিজেই source করে। আপনাকে আলাদা করে কিছু করতে হবে না।
# প্রতিটা function কী করে, ঠিক উপরে বাংলায় লেখা আছে।
# =====================================================================

`%||%` <- function(a, b) if (is.null(a)) b else a

# ---------------------------------------------------------------------
# OSM রাস্তা (sf LINESTRING) থেকে routing network বানায়।
# OSM-এ দুই রাস্তা যেখানে মেলে সেখানে একই node থাকে, তাই একই coordinate
# = একই vertex। প্রতিটা পাশাপাশি দুই বিন্দুর মাঝের অংশ = একটা edge।
# one-way রাস্তায় শুধু এক দিকের edge থাকে।
# Return: list(edges = data.frame, vertices = data.frame)
# ---------------------------------------------------------------------
build_network <- function(roads_m) {
  roads_m <- st_cast(roads_m, "LINESTRING", warn = FALSE)
  xy <- st_coordinates(roads_m)                       # X, Y, L1
  key <- paste(round(xy[, "X"], 2), round(xy[, "Y"], 2))
  vkey <- unique(key)
  vid  <- match(key, vkey)
  vertices <- data.frame(
    vid = seq_along(vkey),
    x = xy[match(vkey, key), "X"],
    y = xy[match(vkey, key), "Y"]
  )

  line <- xy[, "L1"]
  n <- nrow(xy)
  same_line <- line[-1] == line[-n]
  i1 <- which(same_line); i2 <- i1 + 1
  li <- line[i1]                                      # কোন রাস্তার অংশ

  ow <- tolower(as.character(roads_m$oneway))[li]
  ow[is.na(ow)] <- "no"
  hw <- as.character(roads_m$highway)[li]
  jn <- if ("junction" %in% names(roads_m)) tolower(as.character(roads_m$junction))[li] else rep(NA, length(li))
  fwd_only <- ow %in% c("yes", "true", "1") | hw %in% c("motorway") | jn %in% c("roundabout")
  rev_only <- ow %in% c("-1", "reverse")

  base <- data.frame(
    from = vid[i1], to = vid[i2],
    x1 = xy[i1, "X"], y1 = xy[i1, "Y"], x2 = xy[i2, "X"], y2 = xy[i2, "Y"],
    way_id = as.character(roads_m$osm_id)[li],
    highway = hw,
    name = if ("name" %in% names(roads_m)) as.character(roads_m$name)[li] else NA_character_,
    bridge = if ("bridge" %in% names(roads_m)) as.character(roads_m$bridge)[li] else NA_character_
  )
  base$len_m <- sqrt((base$x2 - base$x1)^2 + (base$y2 - base$y1)^2)

  fwd <- base[!rev_only, ]
  bwd <- base[!fwd_only, ]
  bwd[, c("from", "to", "x1", "y1", "x2", "y2")] <- bwd[, c("to", "from", "x2", "y2", "x1", "y1")]
  edges <- rbind(fwd, bwd)
  edges <- edges[edges$len_m > 0 & edges$from != edges$to, ]
  edges$mid_x <- (edges$x1 + edges$x2) / 2
  edges$mid_y <- (edges$y1 + edges$y2) / 2
  # একই রাস্তার দুই দিককে একসাথে চেনার জন্য (undirected segment id)
  a <- pmin(edges$from, edges$to); b <- pmax(edges$from, edges$to)
  edges$seg_id <- match(paste(a, b), unique(paste(a, b)))
  rownames(edges) <- NULL
  edges$eid <- seq_len(nrow(edges))

  # সবচেয়ে বড় strongly connected অংশ রাখি: এর ভেতরে যেকোনো বিন্দু থেকে
  # যেকোনো বিন্দুতে যাওয়া যায়। ছোট বিচ্ছিন্ন টুকরো (ভুল tag, private
  # রাস্তা) বাদ পড়ে।
  g <- igraph::make_graph(rbind(edges$from, edges$to), n = nrow(vertices), directed = TRUE)
  comp <- igraph::components(g, mode = "strong")
  big <- which.max(comp$csize)
  vertices$in_net <- comp$membership == big
  keep <- vertices$in_net[edges$from] & vertices$in_net[edges$to]
  # [Revision, Nov 2026] SCC-র বাইরে বাদ পড়া edge-গুলোও রাখা হয় (13-এ রিপোর্টের জন্য)
  edges_all <- edges
  edges <- edges[keep, ]
  edges$eid <- seq_len(nrow(edges))
  list(edges = edges, vertices = vertices, edges_all = edges_all)
}

# ---------------------------------------------------------------------
# প্রতিটা edge-এর travel time (সেকেন্ড) = দৈর্ঘ্য / speed
# speed_factor: 0.6 = ভিড়, 1 = সাধারণ, 1.5 = রাত/ambulance
# slow: TRUE/FALSE vector; TRUE হলে সেই edge-এর speed slow_factor গুণ হয়
# ---------------------------------------------------------------------
edge_time_s <- function(edges, speed_factor = 1, slow = NULL, slow_factor = 1) {
  v <- SPEED_KMH[edges$highway]
  v[is.na(v)] <- 10
  v <- v * speed_factor
  if (!is.null(slow)) v[slow] <- v[slow] * slow_factor
  edges$len_m / (v / 3.6)
}

# ---------------------------------------------------------------------
# igraph network বানায়। closed = TRUE/FALSE vector (TRUE = রাস্তা বন্ধ)।
# বন্ধ edge মুছে ফেলা হয় কিন্তু vertex নম্বর একই থাকে, তাই origin আর
# hospital-এর vertex নম্বর সব scenario-তে একই।
# ---------------------------------------------------------------------
make_graph <- function(net, time_s, closed = NULL) {
  e <- net$edges
  g <- igraph::make_graph(rbind(e$from, e$to), n = nrow(net$vertices), directed = TRUE)
  igraph::E(g)$weight <- time_s
  if (!is.null(closed) && any(closed)) g <- igraph::delete_edges(g, which(closed))
  g
}

# ---------------------------------------------------------------------
# প্রতিটা origin থেকে নিকটতম target (hospital) পর্যন্ত সময় (মিনিট)।
# কৌশল: সব hospital থেকে একটা কাল্পনিক "super node"-এ 0 সময়ের edge
# জুড়ে দিই। তখন একবার Dijkstra চালালেই সব origin-এর নিকটতম hospital-এর
# সময় পাওয়া যায়। খুব দ্রুত (এক সেকেন্ডের কম)।
# রাস্তা না থাকলে Inf আসে = cut off।
# ---------------------------------------------------------------------
add_super_sink <- function(g, target_v) {
  n <- igraph::vcount(g)
  g2 <- igraph::add_vertices(g, 1)
  t <- unique(target_v)
  g2 <- igraph::add_edges(g2, as.vector(rbind(t, n + 1)), attr = list(weight = rep(0, length(t))))
  list(g = g2, sink = n + 1)
}

time_to_nearest <- function(g, origin_v, target_v) {
  s <- add_super_sink(g, target_v)
  uo <- unique(origin_v)
  d <- igraph::distances(s$g, v = s$sink, to = uo, mode = "in", algorithm = "dijkstra")
  as.numeric(d[1, match(origin_v, uo)]) / 60
}

# ---------------------------------------------------------------------
# প্রতিটা origin থেকে threshold মিনিটের মধ্যে কয়টা hospital পৌঁছানো যায়
# Return: matrix (origin x threshold)
# ---------------------------------------------------------------------
count_within <- function(g, origin_v, target_v, thresholds = TIME_THRESHOLDS_MIN) {
  uo <- unique(origin_v); ut <- unique(target_v)
  d <- igraph::distances(g, v = ut, to = uo, mode = "in", algorithm = "dijkstra") / 60
  out <- sapply(thresholds, function(th) colSums(d <= th))
  out <- matrix(out, ncol = length(thresholds))
  colnames(out) <- paste0("n_", thresholds, "min")
  out[match(origin_v, uo), , drop = FALSE]
}

# ---------------------------------------------------------------------
# Dry network-এ প্রতিটা origin-এর নিকটতম hospital-এ যাওয়ার পথে কোন কোন
# edge পড়ে, আর তাতে কত মানুষ (population) যায়। Critical link বাছাইয়ে লাগে।
# ---------------------------------------------------------------------
edge_pop_flow <- function(g, origin_v, target_v, pop) {
  s <- add_super_sink(g, target_v)
  m <- igraph::ecount(g)
  agg <- tapply(pop, origin_v, sum)
  uo <- as.integer(names(agg))
  sp <- suppressWarnings(igraph::shortest_paths(s$g, from = s$sink, to = uo,
                                                mode = "in", output = "epath")$epath)
  flow <- numeric(m)
  for (k in seq_along(sp)) {
    e <- as.integer(sp[[k]])
    e <- e[e <= m]
    flow[e] <- flow[e] + agg[k]
  }
  flow
}

# ---------------------------------------------------------------------
# বিন্দু (sf) থেকে network-এর নিকটতম vertex খোঁজে।
# Return: data.frame(vid, snap_m)
# ---------------------------------------------------------------------
snap_to_network <- function(points_m, net) {
  v <- net$vertices[net$vertices$in_net, ]
  vs <- st_as_sf(v, coords = c("x", "y"), crs = CRS_M)
  idx <- st_nearest_feature(points_m, vs)
  pc <- st_coordinates(points_m)
  data.frame(vid = v$vid[idx],
             snap_m = sqrt((pc[, 1] - v$x[idx])^2 + (pc[, 2] - v$y[idx])^2))
}

# ---------------------------------------------------------------------
# Population-weighted Gini coefficient আর Lorenz curve
# ---------------------------------------------------------------------
weighted_gini <- function(x, w) {
  ok <- is.finite(x) & is.finite(w) & w > 0
  x <- x[ok]; w <- w[ok]
  o <- order(x); x <- x[o]; w <- w[o]
  p <- cumsum(w) / sum(w)
  L <- cumsum(w * x) / sum(w * x)
  p0 <- c(0, p[-length(p)]); L0 <- c(0, L[-length(L)])
  1 - sum((p - p0) * (L + L0))
}
lorenz_df <- function(x, w, label) {
  ok <- is.finite(x) & is.finite(w) & w > 0
  x <- x[ok]; w <- w[ok]
  o <- order(x); x <- x[o]; w <- w[o]
  data.frame(scenario = label,
             pop_share = c(0, cumsum(w) / sum(w)),
             time_share = c(0, cumsum(w * x) / sum(w * x)))
}

# ---------------------------------------------------------------------
# Edge গুলোকে map-এ আঁকার জন্য sf line বানায়
# ---------------------------------------------------------------------
edges_to_sf <- function(edges) {
  wkt <- sprintf("LINESTRING(%.2f %.2f, %.2f %.2f)", edges$x1, edges$y1, edges$x2, edges$y2)
  st_sf(edges, geometry = st_as_sfc(wkt, crs = CRS_M))
}

# ---------------------------------------------------------------------
# [Revision 2, Dec 2026] বিকল্প access node (barrier-aware)
# প্রতিটা hexagon কেন্দ্র থেকে radius-এর মধ্যের network node-গুলো তালিকা করে।
# barrier_lines দিলে (নদী/খাল, বা ডোবা রাস্তা) কেন্দ্র থেকে node পর্যন্ত সোজা
# রেখা যেগুলো সেই রেখা পার হয়, সেই node বাদ যায়।
# Return: data.frame(hi = hexagon-এর row নম্বর, vid = node)
# ---------------------------------------------------------------------
alt_node_table <- function(cent_sf, hex_idx, net, radius, barrier_lines = NULL) {
  vin <- net$vertices[net$vertices$in_net, ]
  if (length(hex_idx) == 0) return(data.frame(hi = integer(), vid = integer()))
  vs <- st_as_sf(vin, coords = c("x", "y"), crs = CRS_M)
  cg <- st_geometry(cent_sf)
  nb <- st_is_within_distance(cg[hex_idx], vs, dist = radius)
  hi <- rep(hex_idx, lengths(nb)); vi <- unlist(nb)
  out <- data.frame(hi = hi, vid = vin$vid[vi])
  if (!is.null(barrier_lines) && length(barrier_lines) > 0 && nrow(out) > 0) {
    c0 <- st_coordinates(cg)[hi, 1:2, drop = FALSE]
    dx <- vin$x[vi] - c0[, 1]; dy <- vin$y[vi] - c0[, 2]
    # শূন্য দৈর্ঘ্যের রেখা এড়াতে খুব সামান্য সরানো
    zero <- abs(dx) + abs(dy) < 0.01
    wkt <- sprintf("LINESTRING(%.2f %.2f, %.2f %.2f)", c0[, 1], c0[, 2],
                   vin$x[vi] + ifelse(zero, 0.05, 0), vin$y[vi])
    con <- st_as_sfc(wkt, crs = CRS_M)
    hit <- lengths(st_intersects(con, st_geometry(barrier_lines))) > 0
    out <- out[!hit | zero, ]
  }
  out
}

# সব vertex পর্যন্ত (super sink থেকে, mode = "in") সময়, মিনিটে। vertex নম্বর অনুযায়ী vector।
time_all_vertices <- function(g_sink, sink) {
  as.numeric(igraph::distances(g_sink, v = sink, mode = "in", algorithm = "dijkstra")[1, ]) / 60
}

# বিকল্প-node নিয়মে কোন hexagon (row নম্বর) এখনো পৌঁছাতে পারে
alt_reach <- function(d_all, alt_tab, n_hex) {
  r <- logical(n_hex)
  if (nrow(alt_tab) == 0) return(r)
  f <- is.finite(d_all[alt_tab$vid])
  r[unique(alt_tab$hi[f])] <- TRUE
  r
}
