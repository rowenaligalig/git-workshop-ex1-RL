################################################################################
# CHAPTER 2 -- PREEMPTIVE SBW harvest, COMPLETE-CONTROL version (v3, Dec 2026)
#
# Builds, for each seed, LANDIS-II folders that start from exactly the same
# landscape (same initial communities, BDA outbreak schedule, ForCS, maps, seed):
#
#   C   control     Chapter 1 harvest (CPRS 0.45%, CPI-CP 0.243%), Biomass
#                   Harvest chooses the stands itself. No Magic Harvest.
#   N   null        Magic Harvest picks the stands with the SAME rules as
#                   Biomass Harvest, but no hotspots and no planting. N must
#                   reproduce C: it shows the new machinery itself does not
#                   change the harvest. P0 is then compared with N (and C).
#   P0  preemptive  same targets, CPRS takes hotspot stands first, then spills
#                   to the rest; CPI-CP stays outside the hotspots.
#   P1  preemptive  as P0, and CPRS stands in the hotspots are planted
#       + planting  (PINU.STR and ACER.RUB, alternating between stands).
#
# Magic Harvest DECIDES (magic_harvest_stand_picker.R): hotspots, eligibility,
# ranking, picking, harvest history, planting. It reads the cohorts from the
# ForCS log (log_BiomassC.csv), so no extra output extension is needed and the
# scenario files are the same as in the previous runs (plus Magic Harvest). Biomass Harvest only CUTS the
# stands coded 10 (CPRS), 11.. (CPRS + planting) and 20 (CPI-CP), at 100%.
# Because the script keeps its own harvest history, the yearly reload of
# Biomass Harvest no longer causes repeat cuts.
#
# The rules the script uses (rank tables, minimum age, return time, removal
# rules, area targets) are READ FROM YOUR CONTROL HARVEST FILE here, and the
# complete-control harvest file is GENERATED from it, so both always match.
#
# This PREPARES simulation folders; it DOES NOT run LANDIS-II.
################################################################################

rm(list = ls())
if (!requireNamespace("raster", quietly = TRUE)) stop("install.packages('raster')")

# =============================================================================
# 1. PATHS & DESIGN -- edit these
# =============================================================================
base_dir <- "C:/Users/rligalig/Thesis/DATA-main/CHAP2/Chap2_runs/Chap2_test"
inputDir <- "C:/Users/rligalig/Thesis/DATA-main/CHAP1/Landis-II-BDA_model-main/inputsLandis"

areaName    <- "mixedwood-042-51"
scenario    <- "baseline"
simDuration <- 10L #change to much faster simduration
t0          <- 2020L
seeds       <- c(1001L)

cropped          <- TRUE # TRUE = small test area
smoothAgeClasses <- TRUE
wind             <- TRUE
BDA              <- TRUE
fire             <- FALSE   # FALSE = fire not simulated at all
harvest          <- TRUE

forcsDMFile <- paste0("ForCS_DM_", areaName, "_baseline.txt")

# Files you put in inputDir
pickerScript     <- "magic_harvest_stand_picker.R"   # the new script
magicHarvestFile <- "magic-harvest-planting.txt"     # your Magic Harvest file
bhControl        <- "biomass-harvest_control.txt"    # your control harvest file
oldScripts       <- c("post_disturbance_planting.R", "preemptive_targeting.R")

srdMonitorName <- "srdmonitor"
srdMonitorFile <- "Base-BDA_srdmonitor.txt"

# ---- scenarios ----------------------------------------------------------------
includeNull     <- TRUE
includePlanting <- TRUE

# ---- picker settings ------------------------------------------------------------
CPRS_NAME   <- "CPRS"
CPICP_NAME  <- "CPI-CP"
HOTSPOT_SHARE  <- 0.10        # hotspot zone = top 10% of the managed area
RADIUS_M       <- 2000        # 2 km moving window
REFRESH_FIRST  <- 2L          # first hotspot year (uses the year-1 SRD map)
REFRESH_EVERY  <- 5L          # then every 5 years: 2, 7, 12, ...
CPICP_OUTSIDE_HOTSPOTS <- TRUE
TARGET_MODE    <- "area"      # "area" (control %) or "biomass" (set targets below)
BIOMASS_TARGET_CPRS  <- NA    # Mg per year, only if TARGET_MODE = "biomass"
BIOMASS_TARGET_CPICP <- NA

PLANT_SPECIES  <- c("PINU.STR", "ACER.RUB")
PLANT_WHERE    <- "hotspot"   # "hotspot" = CPRS stands in hotspots; "all" = every CPRS stand
PLANT_SHARE    <- 1.0         # share of those stands planted

CODE_CPRS        <- 10L
CODE_PLANT_FIRST <- 11L       # 11 = first planting species, 12 = second, ...
CODE_CPICP       <- 20L

wwd <- file.path(base_dir, format(Sys.time(), "%Y-%m-%d"))

designs <- data.frame(id = "C", strategy = "control", stringsAsFactors = FALSE)
if (includeNull)     designs <- rbind(designs, data.frame(id = "N",  strategy = "null"))
designs <- rbind(designs, data.frame(id = "P0", strategy = "preemptive"))
if (includePlanting) designs <- rbind(designs, data.frame(id = "P1", strategy = "preemptive_planting"))

picker_files <- c("magic_harvest.txt", pickerScript, "picker_config.csv", "harvest_rules.csv",
                  "harvest_ranks.csv", "harvest_removal.csv", "picker_management.tif")

# =============================================================================
# 2. HELPERS
# =============================================================================
source_path <- function(f) file.path(inputDir, f)
copy_required <- function(from, to) {
  if (!file.exists(from)) stop("Missing required input: ", from)
  dir.create(dirname(to), showWarnings = FALSE, recursive = TRUE)
  if (!isTRUE(file.copy(from, to, overwrite = TRUE))) stop("Failed to copy: ", from)
  invisible(to)
}
copy_in <- function(src, d, dst) copy_required(source_path(src), file.path(d, dst))
clean <- function(x) trimws(sub("(>>|<<).*$", "", x))          # strip LANDIS comments
noncomment <- function(lines) { y <- clean(lines); y[nzchar(y)] }
first_tok <- function(x) sub("\\s.*$", "", clean(x))

files_in <- function(d) { r <- list.files(d, recursive = TRUE, all.files = TRUE, no.. = TRUE)
r[!dir.exists(file.path(d, r))] }
differs <- function(a, b) {
  all_f <- union(files_in(a), files_in(b))
  bad <- vapply(all_f, function(f) {
    pa <- file.path(a, f); pb <- file.path(b, f)
    !file.exists(pa) || !file.exists(pb) || unname(tools::md5sum(pa)) != unname(tools::md5sum(pb))
  }, logical(1))
  unname(all_f[bad])
}
get_const <- function(rs, name) {
  pat <- paste0("^", name, "\\s*<-\\s*(.+?)\\s*(#.*)?$")
  hit <- grep(pat, rs, value = TRUE, perl = TRUE)
  if (length(hit) != 1L) stop("Expected one '", name, " <-' line in ", pickerScript)
  gsub('^"|"$', "", trimws(sub(pat, "\\1", hit, perl = TRUE)))
}

check_non_salvage_dm <- function(path) {
  cl <- noncomment(readLines(path, warn = FALSE)); current <- ""
  for (line in cl) {
    if (grepl("^Disturb(Fire|Other)Transfer(DOM|Biomass)\\b", line, ignore.case = TRUE)) {
      current <- sub("\\s.*$", "", line); next }
    tok <- strsplit(line, "\\s+")[[1]]
    if (length(tok) < 5L || tolower(tok[1]) != "bda") next
    if (!grepl("^DisturbOtherTransfer", current, ignore.case = TRUE)) next
    fps <- if (grepl("Biomass$", current, ignore.case = TRUE)) suppressWarnings(as.numeric(tok[4]))
    else suppressWarnings(as.numeric(tok[5]))
    if (is.finite(fps) && fps > 0) stop("ForCS matrix has a BDA-to-FPS (salvage) rule: ", line)
  }
  invisible(TRUE)
}

# ---- control harvest file ----------------------------------------------------------
KW_RANK_END <- c("MinimumAge", "MaximumAge", "StandAdjacency", "AdjacencyType", "AdjacencyNeighborSetAside",
                 "TimeSinceLastFire", "TimeSinceLastWind", "MinimumTimeSinceLastHarvest",
                 "ForestTypeTable", "SiteSelection", "CohortsRemoved", "PreventEstablishment",
                 "Plant", "SingleRepeat", "MultipleRepeat")
OUT_KW <- "^(PrescriptionMaps|BiomassMaps|EventLog|SummaryLog|HarvestEventLog)\\b"

block_range <- function(lines, name) {
  ft <- clean(lines)
  s <- grep(paste0("^Prescription\\s+", gsub("([.\\-])", "\\\\\\1", name), "$"), ft)
  if (length(s) != 1L) stop(bhControl, ": expected exactly one 'Prescription ", name, "'")
  e <- grep("^(Prescription\\s|HarvestImplementations$)", ft); e <- e[e > s]
  s:(if (length(e)) e[1] - 1L else length(lines))
}

read_impl <- function(lines) {
  nc <- noncomment(lines)
  h <- grep("^HarvestImplementations$", nc)
  if (length(h) != 1L) stop("Expected one HarvestImplementations line")
  rows <- character(0)
  for (l in nc[-seq_len(h)]) { if (grepl(OUT_KW, l)) break; rows <- c(rows, l) }
  tok <- strsplit(rows, "\\s+")
  data.frame(ma = as.integer(vapply(tok, `[`, "", 1L)), presc = vapply(tok, `[`, "", 2L),
             pct = as.numeric(sub("%$", "", vapply(tok, `[`, "", 3L))),
             has_times = vapply(tok, length, 1L) > 3L, stringsAsFactors = FALSE)
}

parse_selection <- function(token, where) {
  if (toupper(token) == "ALL") return(c(1, 99999, 1))
  m <- regmatches(token, regexec("^(\\d+)(-(\\d+))?(\\((\\d+(\\.\\d+)?)%\\))?$", token))[[1]]
  if (!length(m)) stop(where, ": cohort selection '", token, "' is not supported by the picker ",
                       "(use age ranges such as 1-10(33%) or 11-999)")
  a <- as.numeric(m[2]); b <- if (nzchar(m[4])) as.numeric(m[4]) else a
  f <- if (nzchar(m[6])) as.numeric(m[6]) / 100 else 1
  c(a, b, f)
}

# Reads one prescription block into rules, rank table and removal table
parse_prescription <- function(lines, name, species) {
  b <- noncomment(lines[block_range(lines, name)])[-1]
  ft <- sub("\\s.*$", "", b)
  where <- paste0(bhControl, " / ", name)
  for (bad in c("ForestTypeTable", "StandAdjacency", "Plant", "SingleRepeat", "MultipleRepeat",
                "PreventEstablishment"))
    if (bad %in% ft) stop(where, ": '", bad, "' is not supported in this design")
  sr <- which(ft == "StandRanking")
  if (length(sr) != 1L || sub("^StandRanking\\s+", "", b[sr]) != "Economic")
    stop(where, ": StandRanking must be Economic (the picker copies that formula)")
  ranks <- list(); i <- sr + 1L
  while (i <= length(b) && !ft[i] %in% KW_RANK_END) {
    tok <- strsplit(b[i], "\\s+")[[1]]
    if (length(tok) != 3L || anyNA(suppressWarnings(as.numeric(tok[2:3]))))
      stop(where, ": unexpected ranking row: ", b[i])
    ranks[[length(ranks) + 1L]] <- data.frame(prescription = name, species = tok[1],
                                              rank = as.numeric(tok[2]), min_age = as.numeric(tok[3]))
    i <- i + 1L
  }
  val <- function(k) { j <- which(ft == k); if (!length(j)) 0 else as.numeric(sub("^\\S+\\s+", "", b[j[1]])) }
  ss <- which(ft == "SiteSelection")
  cr <- which(ft == "CohortsRemoved")
  if (length(cr) != 1L) stop(where, ": expected one CohortsRemoved line")
  how <- sub("^CohortsRemoved\\s+", "", b[cr])
  rem <- list()
  if (how == "ClearCut") {
    rem <- lapply(species, function(s) data.frame(prescription = name, species = s,
                                                  age_min = 1, age_max = 99999, fraction = 1))
  } else if (how == "SpeciesList") {
    for (l in b[seq_along(b) > cr]) {
      tok <- strsplit(l, "\\s+")[[1]]
      if (tok[1] %in% KW_RANK_END) break
      for (s in tok[-1]) {
        v <- parse_selection(s, where)
        rem[[length(rem) + 1L]] <- data.frame(prescription = name, species = tok[1],
                                              age_min = v[1], age_max = v[2], fraction = v[3])
      }
    }
  } else stop(where, ": CohortsRemoved must be SpeciesList or ClearCut")
  list(ranks = do.call(rbind, ranks), removal = do.call(rbind, rem),
       min_age = val("MinimumAge"), max_age = val("MaximumAge"),
       min_time = val("MinimumTimeSinceLastHarvest"),
       site_selection = if (length(ss)) sub("^SiteSelection\\s+", "", b[ss[1]]) else NA)
}

# Complete-control harvest file generated from the control file
make_bh_picker <- function(lines, plant_species) {
  x <- lines
  im <- grep("^ManagementAreas\\b", clean(x))
  if (length(im) != 1L) stop(bhControl, ": expected one ManagementAreas line")
  x[im] <- "ManagementAreas   picker_management.tif   << rewritten every year by Magic Harvest"
  edit_block <- function(x, name) {
    r <- block_range(x, name); ft <- first_tok(x[r])
    x[r[ft == "SiteSelection"]] <- "    SiteSelection   Complete   << whole stands picked by Magic Harvest"
    drop <- r[ft == "MinimumTimeSinceLastHarvest"]
    if (length(drop)) x[drop] <- "    >> MinimumTimeSinceLastHarvest removed: Magic Harvest keeps the history"
    x
  }
  x <- edit_block(x, CPRS_NAME); x <- edit_block(x, CPICP_NAME)
  new_blocks <- character(0); rows <- sprintf("    %-6d %-22s 100%%", CODE_CPRS, CPRS_NAME)
  cprs_block <- x[block_range(x, CPRS_NAME)]
  while (length(cprs_block) && !nzchar(trimws(cprs_block[length(cprs_block)])))
    cprs_block <- cprs_block[-length(cprs_block)]
  for (k in seq_along(plant_species)) {
    nm <- planting_name(plant_species[k])
    blk <- cprs_block
    blk[1] <- paste0("Prescription ", nm, "   << same cut as ", CPRS_NAME, ", then planting")
    new_blocks <- c(new_blocks, blk, paste0("    Plant  ", plant_species[k]), "", "")
    rows <- c(rows, sprintf("    %-6d %-22s 100%%", CODE_PLANT_FIRST + k - 1L, nm))
  }
  rows <- c(rows, sprintf("    %-6d %-22s 100%%", CODE_CPICP, CPICP_NAME))
  h <- grep("^HarvestImplementations$", clean(x))
  after <- seq(h + 1L, length(x)); out <- grep(OUT_KW, clean(x[after]))
  end <- if (length(out)) after[out[1]] - 1L else length(x)
  impl <- c(x[h],
            ">>  Codes written by Magic Harvest in picker_management.tif; 100% = cut every picked stand.",
            ">>  MgmtArea  Prescription           HarvestArea", rows, "")
  c(">> COMPLETE-CONTROL harvest file generated by prep_chapter2_preemptive_v3.R from",
    paste0(">> ", bhControl, ". Magic Harvest picks the stands; Biomass Harvest only cuts them."),
    x[seq_len(h - 1L)], new_blocks, impl, if (end < length(x)) x[(end + 1L):length(x)])
}
planting_name <- function(sp) paste0(CPRS_NAME, "_P_", gsub("[^A-Za-z0-9]", "", sp))

# ForCS: give each planting prescription the same harvest transfer rows as CPRS
dm_with_planting <- function(lines, plant_species) {
  ft <- first_tok(lines); hit <- which(ft == CPRS_NAME)
  if (!length(hit)) return(list(lines = lines, n = 0L))
  out <- character(0); last <- 0L
  for (i in hit) {
    add <- vapply(plant_species, function(sp)
      sub(paste0("^(\\s*)", gsub("([.\\-])", "\\\\\\1", CPRS_NAME), "(\\s)"),
          paste0("\\1", planting_name(sp), "\\2"), lines[i]), "")
    out <- c(out, lines[(last + 1L):i], unname(add)); last <- i
  }
  if (last < length(lines)) out <- c(out, lines[(last + 1L):length(lines)])
  list(lines = out, n = length(hit))
}

make_monitor_agent <- function(lines, name, end_year) {
  set_param <- function(x, key, value) {
    i <- grep(paste0("^\\s*", key, "\\s+\\S"), x)
    if (length(i) != 1L) stop("SRD monitor: expected one '", key, "' line in Base-BDA_budworm.txt")
    x[i] <- paste(key, value); x
  }
  x <- lines
  x <- set_param(x, "BDAAgentName", name); x <- set_param(x, "BDPCalibrator", 0)
  x <- set_param(x, "StartYear", 1);       x <- set_param(x, "EndYear", end_year)
  x <- set_param(x, "TemporalType", "pulse")
  x <- set_param(x, "MinROS", 1); x <- set_param(x, "MaxROS", 1)
  x <- set_param(x, "Dispersal", "no"); x <- set_param(x, "NeighborFlag", "no")
  h <- grep("^\\s*BDASpeciesParameters\\b", x)
  if (length(h) != 1L) stop("SRD monitor: no BDASpeciesParameters table found")
  n_rows <- 0L
  for (i in seq_len(length(x) - h) + h) {
    if (grepl("^\\s*(>>|$)", x[i])) next
    tok <- strsplit(trimws(x[i]), "\\s+")[[1]]
    if (length(tok) != 14L) break
    tok[c(9L, 11L, 13L)] <- "0"                      # no mortality: maps SRD only
    x[i] <- paste(tok, collapse = " "); n_rows <- n_rows + 1L
  }
  if (!n_rows) stop("SRD monitor: the host table has no species row")
  x
}

check_bda_maps <- function(path, template, monitor) {
  l <- noncomment(readLines(path, warn = FALSE))
  norm <- function(x) sub("^\\./", "", gsub("\\\\", "/", gsub('"', "", x)))
  i <- grep("^SRDMapNames\\b", l, ignore.case = TRUE)
  if (length(i) != 1L) stop(basename(path), " needs one SRDMapNames line (with {agentName})")
  srd <- gsub("{agentName}", monitor, trimws(sub("^SRDMapNames\\s+", "", l[i], ignore.case = TRUE)), fixed = TRUE)
  if (!identical(norm(srd), norm(template)))
    stop("The monitor's SRD map is written as '", srd, "' but ", pickerScript, " reads '", template, "'")
  invisible(TRUE)
}

check_scenario_order <- function(lines, filename = "scenario.txt") {
  a <- noncomment(lines)
  d <- grep("^Duration\\s+", a); sp <- grep("^Species\\s+", a); seed <- grep("^RandomNumberSeed\\s+", a)
  if (length(d) != 1L || length(sp) != 1L || length(seed) != 1L)
    stop(filename, ": expected one Duration, Species and RandomNumberSeed")
  if (sp != d + 1L || seed != length(a)) stop(filename, ": wrong parameter order")
  invisible(TRUE)
}

copy_simulation_tree <- function(from, to) {
  if (dir.exists(to)) stop("Refusing to overwrite: ", to)
  dir.create(to, recursive = TRUE, showWarnings = FALSE)
  for (rel in list.files(from, recursive = TRUE, include.dirs = TRUE, all.files = TRUE, no.. = TRUE)) {
    src <- file.path(from, rel); dst <- file.path(to, rel)
    if (dir.exists(src)) dir.create(dst, recursive = TRUE, showWarnings = FALSE) else copy_required(src, dst)
  }
}

# Magic Harvest file for N, P0, P1: the ProcessArguments line is always
# rewritten to call the stand picker, whatever script it named before.
magic_for_run <- function() {
  x <- readLines(source_path(magicHarvestFile), warn = FALSE)
  pa <- grep("^\\s*ProcessArguments\\b", x)
  if (length(pa) != 1L) stop(magicHarvestFile, ": expected one ProcessArguments line")
  x[pa] <- paste0('ProcessArguments "./', pickerScript, ' {timestep}"')
  x
}
validate_magic <- function(lines, label) {
  mh <- noncomment(lines)
  must <- function(ok, msg) if (!isTRUE(ok)) stop(label, ": ", msg, call. = FALSE)
  must(any(grepl("^Timestep\\s+1$", mh)), "Magic Harvest Timestep must be 1")
  must(any(grepl("^HarvestExtensionParameterFile\\s+biomass-harvest\\.txt$", mh)),
       "Magic Harvest must load biomass-harvest.txt")
  must(any(grepl("^ProcessToLaunch\\s+Rscript$", mh)), "Magic Harvest must call Rscript")
  must(any(grepl(pickerScript, mh, fixed = TRUE)) && any(grepl("{timestep}", mh, fixed = TRUE)),
       paste0("Magic Harvest must call ", pickerScript, " {timestep}"))
  must(any(grepl("^NoHarvestReInitialization\\s+false$", mh, ignore.case = TRUE)),
       "NoHarvestReInitialization must be false (Biomass Harvest must re-read the new map)")
  invisible(TRUE)
}

config_for <- function(strategy, seedVal, refresh) {
  v <- list(USE_HOTSPOTS = strategy != "null", HOTSPOT_SHARE = HOTSPOT_SHARE, RADIUS_M = RADIUS_M,
            REFRESH_YEARS = paste(refresh, collapse = ";"), TARGET_MODE = TARGET_MODE,
            BIOMASS_TARGET_CPRS = BIOMASS_TARGET_CPRS, BIOMASS_TARGET_CPICP = BIOMASS_TARGET_CPICP,
            CPICP_OUTSIDE_HOTSPOTS = CPICP_OUTSIDE_HOTSPOTS,
            PLANT = strategy == "preemptive_planting",
            PLANT_SPECIES = paste(PLANT_SPECIES, collapse = ";"), PLANT_WHERE = PLANT_WHERE,
            PLANT_SHARE = PLANT_SHARE, CPRS_NAME = CPRS_NAME, CPICP_NAME = CPICP_NAME,
            CODE_CPRS = CODE_CPRS, CODE_CPICP = CODE_CPICP, CODE_PLANT_FIRST = CODE_PLANT_FIRST,
            RANDOM_SEED = seedVal)
  data.frame(key = names(v), value = vapply(v, as.character, ""), stringsAsFactors = FALSE)
}

# =============================================================================
# 3. PRE-FLIGHT: check every input BEFORE creating any folder
# =============================================================================
if (!dir.exists(base_dir)) stop("Missing base_dir: ", base_dir)
if (!dir.exists(inputDir)) stop("Missing inputDir: ", inputDir)
if (!harvest || !BDA) stop("This design expects harvest = TRUE and BDA = TRUE")
if (!TARGET_MODE %in% c("area", "biomass")) stop("TARGET_MODE must be 'area' or 'biomass'")
if (TARGET_MODE == "biomass" && (is.na(BIOMASS_TARGET_CPRS) || is.na(BIOMASS_TARGET_CPICP)))
  stop("Set BIOMASS_TARGET_CPRS and BIOMASS_TARGET_CPICP (Mg/yr, from the control run)")

required_inputs <- c(
  paste0("initial-communities_", areaName, c(".tif", ".txt")), paste0("landtypes_", areaName, c(".tif", ".txt")),
  paste0("species_", areaName, ".txt"), paste0("forCS-input_", areaName, "_", scenario, ".txt"),
  paste0("forCS-climate_", areaName, "_", scenario, ".txt"), forcsDMFile, pickerScript,
  magicHarvestFile, bhControl, paste0("mgmt-areas_", areaName, ".tif"), paste0("stand-map_", areaName, ".tif"),
  "scenario.txt", "Base-BDA_budworm.txt", "base-bda.txt")
if (wind) required_inputs <- c(required_inputs, paste0("base-wind_", areaName, ".txt"))
fireYears <- if (scenario == "baseline") 0L else c(10L, 40L, 70L)
if (fire) required_inputs <- c(required_inputs, paste0("base-fire_", areaName, "_", scenario, ".txt"),
                               paste0("fire-regions_", areaName, "_", scenario, "_", fireYears, ".tif"))
if (cropped) required_inputs <- c(required_inputs, paste0("studyArea_", areaName, "_cropped.tif"))
miss <- required_inputs[!file.exists(source_path(required_inputs))]
if (length(miss)) stop("Missing files in inputDir:\n  ", paste(miss, collapse = "\n  "))
check_non_salvage_dm(source_path(forcsDMFile))

# The picker reads the cohorts from ForCS log_BiomassC.csv: it needs the ForCS
# biomass output every year (ForCSOutput, first interval = 1). An output
# interval does not change the simulation itself.
forcs_in <- noncomment(readLines(source_path(paste0("forCS-input_", areaName, "_", scenario, ".txt")), warn = FALSE))
fo <- grep("^ForCSOutput$", forcs_in)
if (length(fo) != 1L) stop("forCS-input: expected one ForCSOutput line")
bio_int <- suppressWarnings(as.integer(strsplit(forcs_in[fo + 1L], "\\s+")[[1]][1]))
if (is.na(bio_int)) stop("forCS-input: cannot read the ForCSOutput intervals")
if (bio_int != 1L)
  warning("ForCS biomass output interval is ", bio_int, " (not 1): the picker will use cohort ",
          "ages up to ", bio_int - 1L, " years old. Set the first ForCSOutput interval to 1.",
          call. = FALSE, immediate. = TRUE)

species <- unique(sub("\\s.*$", "", noncomment(readLines(source_path(paste0("species_", areaName, ".txt")), warn = FALSE))))
species <- species[!grepl("^LandisData", species)]

# ---- control harvest file: read the rules ---------------------------------------
ctrl <- readLines(source_path(bhControl), warn = FALSE)
nc <- noncomment(ctrl)
if (!any(grepl("^Timestep\\s+1$", nc))) stop(bhControl, ": Biomass Harvest Timestep must be 1")
if (!any(grepl("^ManagementAreas\\s+mgmt-areas\\.tif$", nc)) || !any(grepl("^Stands\\s+stand-map\\.tif$", nc)))
  stop(bhControl, ": the control must read mgmt-areas.tif and stand-map.tif")
if (any(grepl("^Plant\\s", nc))) stop(bhControl, ": the control must not plant")
impl <- read_impl(ctrl)
if (!setequal(impl$presc, c(CPRS_NAME, CPICP_NAME)))
  stop(bhControl, ": implementations must be exactly ", CPRS_NAME, " and ", CPICP_NAME)
if (any(impl$has_times)) stop(bhControl, ": remove Begin/End times from the implementations")
pr <- lapply(c(CPRS_NAME, CPICP_NAME), function(p) parse_prescription(ctrl, p, species))
names(pr) <- c(CPRS_NAME, CPICP_NAME)
rules <- do.call(rbind, lapply(names(pr), function(p) {
  r <- impl[impl$presc == p, ]
  if (length(unique(r$pct)) != 1L) stop(bhControl, ": ", p, " must use one percentage in all its areas")
  data.frame(prescription = p, mgmt_areas = paste(r$ma, collapse = ";"), area_pct = r$pct[1],
             min_age = pr[[p]]$min_age, max_age = pr[[p]]$max_age, min_time = pr[[p]]$min_time,
             site_selection_in_control = pr[[p]]$site_selection, stringsAsFactors = FALSE)
}))
ranks   <- do.call(rbind, lapply(pr, `[[`, "ranks"))
removal <- do.call(rbind, lapply(pr, `[[`, "removal"))
cat("Rules read from ", bhControl, ":\n", sep = ""); print(rules, row.names = FALSE)
unk <- setdiff(c(ranks$species, removal$species), species)
if (length(unk)) stop(bhControl, ": species not in the species file: ", paste(unk, collapse = ", "))
if (includePlanting && !all(PLANT_SPECIES %in% species))
  stop("PLANT_SPECIES not in the species file: ", paste(setdiff(PLANT_SPECIES, species), collapse = ", "))

# ---- maps and codes ------------------------------------------------------------------
base_ma <- raster::getValues(raster::raster(source_path(paste0("mgmt-areas_", areaName, ".tif"))))
used <- c(CODE_CPRS, CODE_CPICP, CODE_PLANT_FIRST + seq_along(PLANT_SPECIES) - 1L)
if (anyDuplicated(used)) stop("Harvest codes overlap")
if (any(base_ma %in% used, na.rm = TRUE))
  stop("The codes ", paste(used, collapse = ","), " already occur in mgmt-areas_", areaName, ".tif")

# ---- picker script, BDA monitor, Magic Harvest ------------------------------------------
rs <- readLines(source_path(pickerScript), warn = FALSE)
if (!any(grepl("complete-control version, v3", rs, fixed = TRUE))) stop(pickerScript, " is not the v3 picker")
srdTemplate <- get_const(rs, "SRD_MAP")
budworm_agent <- readLines(source_path("Base-BDA_budworm.txt"), warn = FALSE)
check_bda_maps(source_path("base-bda.txt"), srdTemplate, srdMonitorName)
invisible(make_monitor_agent(budworm_agent, srdMonitorName, simDuration))
validate_magic(magic_for_run(), magicHarvestFile)

sc_src <- noncomment(readLines(source_path("scenario.txt"), warn = FALSE))
cl <- grep("^CellLength\\s+", sc_src, value = TRUE)
if (length(cl) != 1L) stop("scenario.txt: expected one CellLength line")
cellSize <- as.numeric(strsplit(cl, "\\s+")[[1]][2])
if (RADIUS_M / cellSize < 1) stop("RADIUS_M is smaller than one cell")

refresh <- seq(REFRESH_FIRST, simDuration, by = REFRESH_EVERY)
if (dir.exists(wwd)) stop("Run folder already exists: ", wwd)
cat("Inputs checked. Building under:\n", wwd, "\n\n")

# =============================================================================
# 4. BUILD ONE REPLICATE (one seed -> C, N, P0, P1)
# =============================================================================
build_replicate <- function(seedVal) {
  repDir <- file.path(wwd, paste0("seed", seedVal)); coreDir <- file.path(repDir, "C")
  dir.create(coreDir, recursive = TRUE, showWarnings = FALSE)
  for (dd in c("harvest", "bda", if (wind) "wind", if (fire) "fire"))
    dir.create(file.path(coreDir, dd), showWarnings = FALSE)
  set.seed(seedVal)
  
  # ---- landscape (same as v2) -------------------------------------------------
  if (cropped) {
    rCrop <- raster::raster(source_path(paste0("studyArea_", areaName, "_cropped.tif")))
    crop_to <- function(name, out) {
      r <- raster::crop(raster::raster(source_path(name)), rCrop); r[is.na(rCrop)] <- NA
      raster::writeRaster(r, file.path(coreDir, out), format = "GTiff", datatype = "INT4S",
                          NAflag = 0, overwrite = TRUE)
    }
    crop_to(paste0("initial-communities_", areaName, ".tif"), "initial-communities.tif")
    crop_to(paste0("landtypes_", areaName, ".tif"), "landtypes.tif")
    crop_to(paste0("stand-map_", areaName, ".tif"), "stand-map.tif")
    crop_to(paste0("mgmt-areas_", areaName, ".tif"), "mgmt-areas.tif")
  } else {
    copy_in(paste0("initial-communities_", areaName, ".tif"), coreDir, "initial-communities.tif")
    copy_in(paste0("landtypes_", areaName, ".tif"), coreDir, "landtypes.tif")
    copy_in(paste0("stand-map_", areaName, ".tif"), coreDir, "stand-map.tif")
    copy_in(paste0("mgmt-areas_", areaName, ".tif"), coreDir, "mgmt-areas.tif")
  }
  init_file <- source_path(paste0("initial-communities_", areaName, ".txt"))
  if (smoothAgeClasses) {
    out <- vapply(readLines(init_file, warn = FALSE), function(line) {
      tokens <- strsplit(trimws(line), "\\s+")[[1]]
      if (length(tokens) > 1L && tokens[1] %in% species) {
        ages <- suppressWarnings(as.numeric(tokens[-1]))
        if (all(!is.na(ages))) {
          ages <- pmax(1L, round(ages + stats::runif(length(ages), -9, 0)))
          return(paste(tokens[1], paste(ages, collapse = " "), sep = "\t"))
        }
      }
      line
    }, character(1))
    writeLines(unname(out), file.path(coreDir, "initial-communities.txt"))
  } else copy_required(init_file, file.path(coreDir, "initial-communities.txt"))
  copy_in(paste0("species_", areaName, ".txt"), coreDir, "species.txt")
  copy_in(paste0("landtypes_", areaName, ".txt"), coreDir, "landtypes.txt")
  copy_in(paste0("forCS-input_", areaName, "_", scenario, ".txt"), coreDir, "forCS-input.txt")
  copy_in(paste0("forCS-climate_", areaName, "_", scenario, ".txt"), coreDir, "forCS-climate.txt")
  copy_in(forcsDMFile, coreDir, "ForCS_DM.txt")
  if (wind) copy_in(paste0("base-wind_", areaName, ".txt"), coreDir, "base-wind.txt")
  if (fire) {
    copy_in(paste0("base-fire_", areaName, "_", scenario, ".txt"), coreDir, "base-fire.txt")
    for (y in fireYears) copy_in(paste0("fire-regions_", areaName, "_", scenario, "_", y, ".tif"),
                                 coreDir, paste0("fire-regions_", y, ".tif"))
  }
  
  # ---- BDA outbreak schedule (same as v2) + SRD monitor agent ------------------------
  bdaParams <- list(cycleMean = 35, cycleSD = 2.5, durMortMean = 7, durMortSD = 3)
  original_content <- budworm_agent
  base_bda_template <- readLines(source_path("base-bda.txt"), warn = FALSE)
  idx <- grep("^\\s*BDAInputFiles\\b", base_bda_template)
  if (length(idx) != 1L) stop("Expected one BDAInputFiles entry in base-bda.txt")
  update_years <- function(lines, s, d) {
    lines <- sub("StartYear \\d+", paste("StartYear", s), lines, perl = TRUE)
    sub("EndYear \\d+", paste("EndYear", s + d), lines, perl = TRUE)
  }
  tsle <- t0 - 2006L
  start_year <- round(stats::rnorm(1, bdaParams$cycleMean, bdaParams$cycleSD)) - tsle
  duration <- round(stats::rnorm(1, bdaParams$durMortMean, bdaParams$durMortSD))
  bdaFiles <- character(); schedule <- data.frame(outbreak = integer(), start_year = integer(), end_year = integer())
  j <- 1L
  while (start_year <= simDuration) {
    if (j > 1L) duration <- round(stats::rnorm(1, bdaParams$durMortMean, bdaParams$durMortSD))
    duration <- max(1L, as.integer(duration))
    fname <- sprintf("Base-BDA_budworm-%d.txt", j)
    writeLines(update_years(original_content, start_year, duration), file.path(coreDir, fname))
    bdaFiles <- c(bdaFiles, fname)
    schedule <- rbind(schedule, data.frame(outbreak = j, start_year = as.integer(start_year),
                                           end_year = as.integer(start_year + duration)))
    start_year <- start_year + max(1L, round(stats::rnorm(1, bdaParams$cycleMean, bdaParams$cycleSD)))
    j <- j + 1L
  }
  if (!length(bdaFiles)) stop("No BDA outbreak within simDuration. Change seed/duration.")
  writeLines(make_monitor_agent(original_content, srdMonitorName, simDuration), file.path(coreDir, srdMonitorFile))
  base_bda_template[idx] <- paste0("BDAInputFiles\t", paste(c(srdMonitorFile, bdaFiles), collapse = "\n\t"))
  writeLines(base_bda_template, file.path(coreDir, "base-bda.txt"))
  write.csv(schedule, file.path(coreDir, "outbreak_schedule.csv"), row.names = FALSE)
  cat(sprintf("seed %d outbreaks: %s\n", seedVal,
              paste(sprintf("%d-%d", schedule$start_year, schedule$end_year), collapse = ", ")))
  
  # ---- scenario file -------------------------------------------------------------------
  make_scenario <- function(magic) {
    x <- readLines(source_path("scenario.txt"), warn = FALSE)
    i <- grep("^\\s*Duration\\s+", x); x[i] <- paste("Duration", simDuration)
    x <- x[!grepl("^\\s*RandomNumberSeed\\b", x)]
    x <- x[!grepl('^\\s*"Magic Harvest"', x)]
    if (!fire) x <- x[!grepl('^\\s*"Base Fire"', x)]
    if (!wind) x <- x[!grepl('^\\s*"Base Wind"', x)]
    ih <- grep('^\\s*"Biomass Harvest"', x)
    if (length(ih) != 1L) stop("Expected one Biomass Harvest extension line in scenario.txt")
    x[ih] <- '\t"Biomass Harvest"\tbiomass-harvest.txt'
    if (magic) x <- append(x, '\t"Magic Harvest"\tmagic_harvest.txt', after = ih - 1L)
    ir <- grep("^\\s*DisturbancesRandomOrder\\b", x)
    if (length(ir) == 1L) x[ir] <- "DisturbancesRandomOrder no"
    x <- c(x, "", paste("RandomNumberSeed", seedVal))
    check_scenario_order(x); x
  }
  writeLines(make_scenario(FALSE), file.path(coreDir, "scenario.txt"))
  writeLines(ctrl, file.path(coreDir, "biomass-harvest.txt"))
  
  # ---- picker folders: N, P0, P1 ----------------------------------------------------------
  dm_note <- NA_character_
  for (i in seq_len(nrow(designs))) {
    id <- designs$id[i]; strat <- designs$strategy[i]
    if (id == "C") next
    d <- file.path(repDir, id); copy_simulation_tree(coreDir, d)
    plant_sp <- if (strat == "preemptive_planting") PLANT_SPECIES else character(0)
    writeLines(make_bh_picker(ctrl, plant_sp), file.path(d, "biomass-harvest.txt"))
    writeLines(magic_for_run(), file.path(d, "magic_harvest.txt"))
    copy_in(pickerScript, d, pickerScript)
    write.csv(config_for(strat, seedVal, refresh), file.path(d, "picker_config.csv"), row.names = FALSE)
    write.csv(rules, file.path(d, "harvest_rules.csv"), row.names = FALSE)
    write.csv(ranks, file.path(d, "harvest_ranks.csv"), row.names = FALSE)
    write.csv(removal, file.path(d, "harvest_removal.csv"), row.names = FALSE)
    copy_required(file.path(d, "mgmt-areas.tif"), file.path(d, "picker_management.tif"))
    writeLines(make_scenario(TRUE), file.path(d, "scenario.txt"))
    if (length(plant_sp)) {
      dm <- dm_with_planting(readLines(file.path(d, "ForCS_DM.txt"), warn = FALSE), plant_sp)
      if (dm$n > 0) writeLines(dm$lines, file.path(d, "ForCS_DM.txt"))
      dm_note <- if (dm$n > 0) sprintf("%d ForCS row(s) for %s copied to the planting prescriptions", dm$n, CPRS_NAME)
      else sprintf("no ForCS row named %s: planting prescriptions use ForCS's default harvest rows", CPRS_NAME)
    }
  }
  
  # ---- design check with md5 sums ------------------------------------------------------------
  for (id in setdiff(designs$id, "C")) {
    got <- differs(coreDir, file.path(repDir, id))
    want <- c("scenario.txt", "biomass-harvest.txt", picker_files)
    extra <- setdiff(got, want)
    if (id == "P1") extra <- setdiff(extra, "ForCS_DM.txt")
    if (length(extra) || length(setdiff(want, got)))
      stop("Folder ", id, " differs from C unexpectedly: ", paste(union(extra, setdiff(want, got)), collapse = ", "))
  }
  if (includeNull) {
    got <- differs(file.path(repDir, "N"), file.path(repDir, "P0"))
    if (!identical(got, "picker_config.csv")) stop("N and P0 should differ only in picker_config.csv; found: ",
                                                   paste(got, collapse = ", "))
  }
  if (includePlanting) {
    got <- differs(file.path(repDir, "P0"), file.path(repDir, "P1"))
    if (length(setdiff(got, c("picker_config.csv", "biomass-harvest.txt", "ForCS_DM.txt"))))
      stop("P0 and P1 differ unexpectedly: ", paste(got, collapse = ", "))
  }
  
  # ---- final checks per folder ------------------------------------------------------------------
  base_required <- c("scenario.txt", "species.txt", "landtypes.txt", "landtypes.tif",
                     "initial-communities.txt", "initial-communities.tif", "forCS-input.txt",
                     "forCS-climate.txt", "ForCS_DM.txt", "base-bda.txt", "outbreak_schedule.csv",
                     srdMonitorFile, "biomass-harvest.txt", "mgmt-areas.tif", "stand-map.tif",
                     if (wind) "base-wind.txt")
  for (id in designs$id) {
    d <- file.path(repDir, id)
    req <- c(base_required, if (id != "C") picker_files)
    m <- req[!file.exists(file.path(d, req))]
    if (length(m)) stop("Simulation ", id, " is missing: ", paste(m, collapse = ", "))
    sc <- readLines(file.path(d, "scenario.txt"), warn = FALSE)
    check_scenario_order(sc, paste0(id, "/scenario.txt"))
    mi <- grep('"Magic Harvest"', sc); hi <- grep('"Biomass Harvest"', sc)
    if (id == "C") { if (length(mi)) stop("C must not load Magic Harvest") }
    else {
      if (length(mi) != 1L || mi >= hi) stop(id, ": Magic Harvest must come before Biomass Harvest")
      validate_magic(readLines(file.path(d, "magic_harvest.txt"), warn = FALSE), paste0(id, "/magic_harvest.txt"))
      bh <- readLines(file.path(d, "biomass-harvest.txt"), warn = FALSE)
      im <- read_impl(bh)
      if (!all(im$pct == 100)) stop(id, ": picker implementations must be 100%")
      for (p in c(CPRS_NAME, CPICP_NAME)) {     # cutting rules must equal the control
        a <- parse_prescription(bh, p, species)$removal; b <- pr[[p]]$removal
        rownames(a) <- rownames(b) <- NULL
        if (!isTRUE(all.equal(a, b))) stop(id, ": CohortsRemoved of ", p, " differs from the control")
        if (parse_prescription(bh, p, species)$min_time != 0) stop(id, ": MinimumTimeSinceLastHarvest left in ", p)
      }
    }
  }
  
  # ---- simInfo / READMEs -----------------------------------------------------------------------
  simInfo <- data.frame(
    simID = designs$id, strategy = designs$strategy,
    whoPicksStands = ifelse(designs$id == "C", "Biomass Harvest", "Magic Harvest script"),
    hotspots = designs$strategy %in% c("preemptive", "preemptive_planting"),
    planting = ifelse(designs$strategy == "preemptive_planting",
                      paste0(paste(PLANT_SPECIES, collapse = "+"), " in ", PLANT_WHERE, " CPRS stands (share ", PLANT_SHARE, ")"), "none"),
    targetMode = TARGET_MODE, cprsPct = rules$area_pct[rules$prescription == CPRS_NAME],
    cpicpPct = rules$area_pct[rules$prescription == CPICP_NAME],
    hotspotShare = HOTSPOT_SHARE, radiusM = RADIUS_M, refreshYears = paste(refresh, collapse = ";"),
    cpicpOutsideHotspots = CPICP_OUTSIDE_HOTSPOTS, forcsPlantingRows = ifelse(designs$id == "P1", dm_note, NA),
    areaName = areaName, climate = scenario, simDuration = simDuration, startYear = t0,
    wind = wind, BDA = BDA, fire = fire, seed = seedVal, cellLengthM = cellSize,
    outbreaks = paste(sprintf("%d-%d", schedule$start_year, schedule$end_year), collapse = ";"),
    stringsAsFactors = FALSE)
  write.csv(simInfo, file.path(repDir, "simInfo.csv"), row.names = FALSE)
  for (k in seq_len(nrow(simInfo)))
    write.table(t(simInfo[k, , drop = FALSE]), file.path(repDir, simInfo$simID[k], "README.txt"),
                quote = FALSE, col.names = FALSE)
  if (!is.na(dm_note)) cat("  P1 ForCS: ", dm_note, "\n", sep = "")
  invisible(repDir)
}

# =============================================================================
# 5. RUN
# =============================================================================
dir.create(wwd, recursive = TRUE, showWarnings = FALSE)
reps <- vapply(seeds, build_replicate, character(1))
cat("\n================================================================\n")
cat("COMPLETE-CONTROL SCENARIOS PREPARED (not yet run by LANDIS-II)\n")
cat("================================================================\n")
cat("Run folder: ", normalizePath(wwd, winslash = "/"), "\n", sep = "")
cat("Per seed:   ", paste(designs$id, collapse = ", "), "\n", sep = "")
cat("After the run (N, P0, P1): picker/picker_log.csv (area, hotspot share, shortfall),\n",
    "picker/picked_stands.csv, picker/planting_log.csv (P1), picker/hotspot_log.csv,\n",
    "and the Biomass Harvest logs (what was actually cut).\n", sep = "")