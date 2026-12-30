# Checks of the classification code. Run from the app folder with:
#   Rscript tests/run_tests.R
if (!file.exists("app.R")) stop("Run this from the ShinyFPZ folder.")
for (f in list.files("R", pattern = "\\.R$", full.names = TRUE)) source(f)

n_ok <- 0
check <- function(what, ok) {
  if (!isTRUE(ok)) stop("FAILED: ", what, call. = FALSE)
  n_ok <<- n_ok + 1
  cat("ok  ", what, "\n")
}
near <- function(a, b, tol = 1e-8) all(abs(a - b) < tol)

# Reading ---------------------------------------------------------------------
example <- list.files("example_data", pattern = "\\.zip$", full.names = TRUE)[1]
d <- read_openres(example)
check("example loads as lines", d$geom == "line" && nrow(d$sf) > 100)
check("VBW is present and VFW is not", "VBW" %in% names(d$sf) && !"VFW" %in% names(d$sf))
check("RAT is VW / VBW", max(abs(d$sf$VW / d$sf$VBW - d$sf$RAT)) < 0.1)

old <- d$sf
old$.fpz_id <- NULL
names(old)[names(old) == "VBW"] <- "VFW"
old <- clean_openres(old)
check("VFW from older OpenRES outputs becomes VBW",
      identical(old$sf$VBW, d$sf$VBW) && !"VFW" %in% names(old$sf) && any(grepl("VFW was renamed", old$issues)))
both <- d$sf
both$VFW <- 1
check("VBW is never overwritten by VFW", identical(clean_openres(both)$sf$VBW, d$sf$VBW))
belt <- d$sf
belt$CBW <- belt$VBW / 2
belt$CBS <- belt$SIN
check("channel belt variables are used when present",
      all(c("CBW", "CBS") %in% intersect(DEFAULT_VARS, numeric_columns(belt))))

# Classification ----------------------------------------------------------------
vars <- intersect(DEFAULT_VARS, numeric_columns(d$sf))
prep <- prepare_fpz_data(d$sf, vars, "GEO")
base <- run_fpz_base(prep, c(2, 8))
cu <- cut_fpz(base, "k", 5, order_by = prep$X$ELE)
g <- cu$fpz
dm <- as.matrix(base$d)
n <- nrow(prep$X)
check("Gower distances lie between 0 and 1", min(dm) >= 0 && max(dm) <= 1)
by_hand <- mean(c(vapply(vars, function(v) abs(prep$X[[v]][1] - prep$X[[v]][2]) / diff(range(prep$X[[v]])), 1),
                  prep$X$GEO[1] != prep$X$GEO[2]))
check("Gower distance matches a hand calculation", near(dm[1, 2], by_hand))
check("FPZs are numbered from high to low elevation",
      !is.unsorted(-tapply(prep$X$ELE, g, median)))
no_geo <- run_fpz_base(prep, c(2, 3), geo_weight = 0)
check("weight 0 equals leaving geology out",
      near(no_geo$d, gower_dist(prep$X[vars])))

check("silhouette wording follows its limits", identical(
  vapply(c(0.51, 0.5, 0.26, 0.25, 0.11, 0.1, -0.1), separation_label, character(1)),
  c("Strong separation", rep("Reasonable separation", 2), rep("Weak separation", 2),
    rep("No substantial clusters", 2))))
check("borderline segments are those below 0",
      sum(fpz_summary(g, cu$sil_width, paste("FPZ", 1:5))$borderline) == sum(cu$sil_width < 0))

# Flexible UPGMA ----------------------------------------------------------------
flex <- run_fpz_base(prep, c(2, 8), linkage = "flexible")
ref <- stats::as.hclust(cluster::agnes(base$d, method = "gaverage", par.method = FLEXIBLE_BETA))
check("flexible UPGMA heights match cluster::agnes", near(flex$hc$height, ref$height))
check("flexible UPGMA groups match cluster::agnes", all(vapply(2:30, function(k)
  adjusted_rand(stats::cutree(flex$hc, k), stats::cutree(ref, k)) == 1, logical(1))))
check("beta 0 is plain UPGMA",
      near(flexible_tree(base$d, 0)$height, stats::hclust(base$d, "average")$height))
check("the flexible tree is a valid hclust object",
      identical(sort(flex$hc$order), seq_len(nrow(prep$X))) &&
        inherits(stats::as.dendrogram(flex$hc), "dendrogram"))
check("Ward stays the default", identical(base$linkage, "ward") && identical(base$hc$method, "ward.D2"))
check("dissimilarity explained: distances and Ward heights agree",
      near(explained_from_distances(base$hc, 2:8, base$d), explained_by_k(base$hc, 2:8)))
set.seed(7)
ties <- data.frame(a = sample(1:3, 80, TRUE), b = sample(1:3, 80, TRUE))
tied <- flexible_tree(gower_dist(ties))
check("identical segments are handled", !is.unsorted(tied$height) && length(tied$order) == 80)

# Support -----------------------------------------------------------------------
ss <- function(i) sum(dm[i, i]^2) / (2 * length(i))
direct <- 1 - sum(vapply(split(seq_len(n), g), ss, 1)) / ss(seq_len(n))
check("dissimilarity explained matches sums of squares", near(explained_by_k(base$hc, 5), direct))
low <- lower.tri(dm)
r <- rank(dm[low])
same <- outer(g, g, "==")[low]
check("ANOSIM R matches its definition",
      near(anosim_r(base$ranks, g), (mean(r[!same]) - mean(r[same])) / (length(r) / 2)))
if (requireNamespace("vegan", quietly = TRUE)) {
  check("ANOSIM R matches vegan",
        near(anosim_r(base$ranks, g), vegan::anosim(base$d, g, permutations = 0)$statistic))
}
sep <- variable_separation(prep$X, g)
check("variable parts add up to the mean distance between FPZs", near(mean(sep$between), mean(dm[low][!same])))
check("variable parts add up to the mean distance within FPZs", near(mean(sep$within), mean(dm[low][same])))
check("adjusted Rand is 1 for the same groups, whatever their numbers",
      adjusted_rand(g, 6 - g) == 1)
set.seed(42)
before <- .Random.seed
flex_st <- run_stability(prep$X, base$weights, 2:6, reps = 2, linkage = "flexible")
check("the stability check uses the chosen linkage",
      !identical(flex_st, run_stability(prep$X, base$weights, 2:6, reps = 2)))
set.seed(42)
before <- .Random.seed
st1 <- run_stability(prep$X, base$weights, 2:6, reps = 4)
check("the stability check leaves the random seed alone", identical(before, .Random.seed))
st2 <- run_stability(prep$X, base$weights, 2:6, reps = 4)
check("the stability check is reproducible", identical(st1, st2))
jac <- stability_by_fpz(st1, g, 5)
check("Jaccard values lie between 0 and 1", length(jac) == 5 && all(jac > 0 & jac <= 1))

# Network structure ---------------------------------------------------------------
line <- function(...) sf::st_linestring(matrix(c(...), ncol = 2, byrow = TRUE))
toy <- sf::st_sf(.fpz_id = 1:5, geometry = sf::st_sfc(
  line(0, 0, 1000, 0), line(1000, 0, 2000, 0), line(2000, 0, 3000, 0),
  line(3000, 0, 5000, 0), line(9000, 0, 9500, 0), crs = 32610))
s <- fpz_structure(network_links(toy), 1:5, c(1, 1, 2, 1, 2), c("a", "b"))
check("patch counts", identical(s$table$patches, c(2L, 2L)))
check("patch lengths", near(s$table$length_km, c(4, 1.5)) && near(s$table$longest_patch_km, c(2, 1)))
check("contacts between FPZs", s$contacts[1, 2] == 2 && s$network[["contacts"]] == 2)
check("diversity and evenness", near(shannon(c(1, 1, 1, 1)), c(log(4), 1)))
real <- fpz_structure(network_links(d$sf), prep$ids, g, paste("FPZ", 1:5))
check("FPZ lengths add up to the network",
      near(sum(real$table$length_km), sum(as.numeric(sf::st_length(to_metres(d$sf)))) / 1000, 1e-6))
nm <- suggest_names(prep$X, g, 5)
check("suggested names are unique", length(unique(nm)) == 5 && !anyNA(nm))
check("suggested names use only upland and lowland",
      all(grepl("^(Upland|Lowland) (constrained|open valley|floodplain)", nm)))
zones <- data.frame(ELE = c(9, 9, 1, 1, 1, 9), VW = c(80, 59, 82, 23, 46, 160),
                    VBW = c(10, 10, 10, 10, 20, 20))
zones$RAT <- zones$VW / zones$VBW
check("names follow the width ratio, then width",
      identical(suggest_names(zones, 1:6, 6),
                c("Upland constrained, narrow valley", "Upland open valley", "Lowland constrained",
                  "Lowland floodplain, narrow bottom", "Lowland floodplain, wide bottom",
                  "Upland constrained, wide valley")))
check("the ratio is worked out when RAT is not used",
      identical(suggest_names(zones, 1:6, 6), suggest_names(zones[c("ELE", "VW", "VBW")], 1:6, 6)))
check("more than three alike are numbered",
      identical(suggest_names(data.frame(ELE = 1, RAT = 9, VW = 1:4), 1:4, 4), paste("Lowland constrained", 1:4)))
check("names fall back to FPZ numbers", identical(suggest_names(data.frame(SIN = 1:2), 1:2, 2), c("FPZ 1", "FPZ 2")))
cat("    ", paste(nm, collapse = " | "), "\n")
cat(sprintf("\nAll %d checks passed.\n", n_ok))
