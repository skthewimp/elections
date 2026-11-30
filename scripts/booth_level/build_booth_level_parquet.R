# Build one harmonised booth-level (polling station) results dataset from the
# downloaded sources in external/sources/, using SAGE India 2019 as the
# canonical format.
#
# Output grain: one row per election x booth x candidate (or party, where the
# source only reports party totals). Same columns in every file, so the whole
# folder reads as one arrow dataset:
#   arrow::open_dataset("data/booth_level/results")
#
# Sources (see external/sources/booth_level_inventory.md):
#   sage          SAGE India, LS 2019, all India
#   jensenius2025 Jensenius, Chhibber et al. 2025, LS 2009/2014 (11 states), LS 2019 (UP)
#   susewind      Susewind india-religion-politics, UP VS 2007/2012/2017, UP LS 2009/2014, Gujarat LS 2014
#   upform20      rk9507512755-lab/Rohan-Kumar UP Form 20, UP VS 2012/2017/2022, UP LS 2014/2019/2024
#   datameet      DataMeet Mumbai VS 2014
#
# Duplicate keys: every source is checked at its own natural key. Any booth
# that contains a duplicated key is moved, whole, to data/booth_level/review/
# instead of the canonical results, with the reason. Nothing is dropped or
# deduplicated silently.

require(tidyverse)
require(arrow)

# ---- Configuration ---------------------------------------------------------

repo_root <- "/Users/Karthik/Documents/work/elections"
sources_dir <- file.path(repo_root, "external", "sources")
out_dir <- file.path(repo_root, "data", "booth_level")
results_dir <- file.path(out_dir, "results")
review_dir <- file.path(out_dir, "review")
aux_dir <- file.path(out_dir, "aux")

walk(c(results_dir, review_dir, aux_dir), dir.create, recursive = TRUE, showWarnings = FALSE)

lok_sabha <- "Legislative (lower house)"
vidhan_sabha <- "Legislative (state assembly)"

# Canonical schema: the SAGE columns first, in SAGE order, then the extra
# columns other sources carry. Every output file is cast to exactly this.
canonical_schema <- schema(
  # SAGE columns
  NAME1 = utf8(),              # state
  NAME2 = utf8(),              # assembly constituency (segment) name
  NAME3 = utf8(),              # booth (polling station) number as printed, incl. suffixes
  NAME3_b = utf8(),            # booth name / building
  NAME3_c = utf8(),            # SAGE locality, else missing
  election_type = utf8(),
  party = utf8(),              # party label exactly as the source gives it (not harmonised across sources)
  candidate = utf8(),
  votes = float64(),
  total_votes = float64(),     # sum of candidate votes in the booth, excluding NOTA (SAGE definition)
  latitude = float64(),
  longitude = float64(),
  geometry_type = utf8(),
  geometry_type_b = utf8(),
  geometry_level = float64(),
  partyfacts_id = utf8(),
  partyfacts_name = utf8(),
  match_confidence = utf8(),
  geocode_duplicates = int32(),
  iso3 = utf8(),
  round = int32(),
  country = utf8(),
  year = int32(),
  # Extra columns
  source = utf8(),
  election = utf8(),           # e.g. LS2019, VS2017
  pc_no = int32(),
  pc_name = utf8(),
  ac_no = int32(),
  cand_no = int32(),           # candidate serial number on the ballot / in the source
  party_std = utf8(),          # source's own short party code, where it has one
  is_postal = bool(),          # postal-ballot pseudo-booth
  nota_votes = float64(),      # booth-level
  electors = float64(),        # booth-level
  turnout = float64(),         # booth-level, total voters
  male_votes = float64(),      # booth-level
  female_votes = float64(),    # booth-level
  tendered_votes = float64(),  # booth-level
  rejected_votes = float64(),  # booth-level
  source_total_votes = float64(), # booth total as printed in the source (definition varies by source)
  source_quality_grade = utf8(),  # upform20 only: AC-level parse grade A-D
  qa_flag = utf8()                # problems found while building; rows are kept, not dropped
)

# Add any canonical columns a source lacks, fill the constants, order and cast.
to_canonical <- function(df) {
  r_type <- list(string = as.character, double = as.numeric, int32 = as.integer, bool = as.logical)
  for (col in names(canonical_schema)) {
    cast <- r_type[[canonical_schema[[col]]$type$ToString()]]
    df[[col]] <- if (col %in% names(df)) cast(df[[col]]) else cast(rep(NA, nrow(df)))
  }
  df %>%
    mutate(iso3 = "IND", country = "India") %>%
    select(all_of(names(canonical_schema))) %>%
    arrow_table(schema = canonical_schema)
}

# Booth totals for sources that don't carry SAGE's total_votes.
add_booth_total <- function(df, booth_cols) {
  df %>%
    group_by(across(all_of(booth_cols))) %>%
    mutate(total_votes = sum(votes, na.rm = TRUE)) %>%
    ungroup()
}

# Flag (never drop) assembly segments whose candidate votes can't be right:
# more than 10% above the AC's recorded turnout, or above its electors. This
# catches parse errors such as UP VS 2007 ACs 287-290, where every vote is
# multiplied by 100. Only possible where the source records turnout/electors.
add_ac_plausibility_flag <- function(df) {
  if (!"qa_flag" %in% names(df)) df <- df %>% mutate(qa_flag = NA_character_)
  if (!any(c("turnout", "electors") %in% names(df))) return(df)
  if (!"turnout" %in% names(df)) df <- df %>% mutate(turnout = NA_real_)
  if (!"electors" %in% names(df)) df <- df %>% mutate(electors = NA_real_)

  ac_check <- df %>%
    distinct(election, NAME1, ac_no, NAME3, total_votes, turnout, electors) %>%
    group_by(election, NAME1, ac_no) %>%
    summarise(
      ac_votes = sum(total_votes),
      ac_turnout = sum(turnout),     # NA if any booth lacks turnout: no flag then
      ac_electors = sum(electors),
      .groups = "drop"
    ) %>%
    mutate(
      ac_flag = case_when(
        coalesce(ac_votes > ac_electors, FALSE) ~ "AC candidate votes exceed AC electors",
        coalesce(ac_votes > 1.1 * ac_turnout, FALSE) ~ "AC candidate votes exceed AC turnout by more than 10%"
      )
    ) %>%
    select(election, NAME1, ac_no, ac_flag)

  flagged <- ac_check %>% filter(!is.na(ac_flag))
  if (nrow(flagged) > 0) {
    message(sprintf("  %d ACs flagged as implausible: %s", nrow(flagged), paste(flagged$ac_no, collapse = ", ")))
  }

  df %>%
    left_join(ac_check, by = c("election", "NAME1", "ac_no"), relationship = "many-to-one") %>%
    mutate(qa_flag = case_when(
      is.na(ac_flag) ~ qa_flag,
      is.na(qa_flag) ~ ac_flag,
      TRUE ~ paste(qa_flag, ac_flag, sep = "; ")
    )) %>%
    select(-ac_flag)
}

# Split a source table into rows safe for the canonical dataset and booths
# with duplicated keys (moved whole to review). Prints what it found.
split_on_key <- function(df, key_cols, booth_cols, label) {
  dup_booths <- df %>%
    count(across(all_of(key_cols)), name = "key_rows") %>%
    filter(key_rows > 1) %>%
    distinct(across(all_of(booth_cols)))

  conflicts <- df %>%
    semi_join(dup_booths, by = booth_cols) %>%
    mutate(review_reason = paste0("booth contains duplicated key (", paste(key_cols, collapse = ", "), ")"))

  clean <- df %>%
    anti_join(dup_booths, by = booth_cols)

  message(sprintf(
    "%-28s rows %10s | clean %10s | review %8s rows in %6s booths",
    label, format(nrow(df), big.mark = ","), format(nrow(clean), big.mark = ","),
    format(nrow(conflicts), big.mark = ","), format(nrow(dup_booths), big.mark = ",")
  ))

  list(clean = clean, conflicts = conflicts)
}

# Write one source x election to results/ and, if any, review/. Returns a
# one-row vote reconciliation for the final check.
write_election <- function(df, key_cols, booth_cols, source_vote_sum,
                           label = paste(first(df$source), first(df$election), sep = "_")) {
  df <- add_ac_plausibility_flag(df)
  parts <- split_on_key(df, key_cols, booth_cols, label)

  write_parquet(to_canonical(parts$clean), file.path(results_dir, paste0(label, ".parquet")))
  if (nrow(parts$conflicts) > 0) {
    write_parquet(parts$conflicts, file.path(review_dir, paste0(label, "_key_conflicts.parquet")))
  }

  tibble(
    file = label,
    source_votes = source_vote_sum,
    results_votes = sum(parts$clean$votes, na.rm = TRUE),
    review_votes = sum(parts$conflicts$votes, na.rm = TRUE),
    results_rows = nrow(parts$clean),
    review_rows = nrow(parts$conflicts)
  )
}

reconciliation <- list()


# ---- 1. SAGE India 2019 ----------------------------------------------------
# Already in the canonical format. NAME2 is the assembly segment; SAGE has no
# AC/PC numbers, NOTA, electors or turnout.

sage_raw <- read_parquet(file.path(sources_dir, "sage", "India_2019_points.parquet"))

sage <- sage_raw %>%
  mutate(
    source = "sage",
    election = "LS2019",
    is_postal = FALSE
  )

reconciliation$sage <- write_election(
  sage,
  key_cols = c("NAME1", "NAME2", "NAME3", "candidate", "party"),
  booth_cols = c("NAME1", "NAME2", "NAME3"),
  source_vote_sum = sage_raw %>% pull(votes) %>% sum(na.rm = TRUE)
)

rm(sage_raw, sage)
gc()


# ---- 2. Jensenius, Chhibber et al. 2025 ------------------------------------
# Wide files: Votes_cand1..N per booth. Column N is candidate number N on the
# PC ballot, matched to names/parties via the supplementary candidate lists.
# Exception: in some UP 2009 ACs the columns are in order of finishing
# position (Ordered_by_position = 1), so those map to Cand_position.

jensenius_dir <- file.path(sources_dir, "jensenius_chhibber_2025")

jensenius_states <- c(
  AP = "Andhra Pradesh",   # 2009 and 2014 are undivided Andhra Pradesh
  BH = "Bihar",
  GJ = "Gujarat",
  HP = "Himachal Pradesh",
  JH = "Jharkhand",
  MP = "Madhya Pradesh",
  PJ = "Punjab",
  RJ = "Rajasthan",
  UK = "Uttarakhand",
  UP = "Uttar Pradesh",
  WB = "West Bengal"
)

read_candidate_list <- function(file_name) {
  read_csv(
    file.path(jensenius_dir, "Supplementary materials", file_name),
    col_types = cols(.default = col_character())
  ) %>%
    mutate(across(any_of(c("PC_id", "Cand_no", "Cand_position", "AC_no", "Ordered_by_position")), as.integer))
}

# One lookup per year with a common join column: vote_column_no.
candidates_by_year <- list(
  "2009" = read_candidate_list("candidate_order2009_noUP.csv") %>%
    mutate(vote_column_no = Cand_no),
  "2014" = read_candidate_list("candidate_order2014.csv") %>%
    mutate(vote_column_no = Cand_no),
  "2019" = read_candidate_list("candidate_order2019.csv") %>%
    mutate(vote_column_no = Cand_no)
)

candidates_up_2009 <- read_candidate_list("candidate_order2009_UP.csv") %>%
  mutate(vote_column_no = if_else(Ordered_by_position == 1, Cand_position, Cand_no))

# The candidate lists have a few numbers that point at two different people
# (e.g. Bihar 2009 PC 26, numbers 9 and 13 both list Izrail and Amit Kumar
# Jha). There is no evidence for which is which, so those numbers keep their
# votes but get no candidate name or party.
blank_ambiguous_candidates <- function(candidates, join_cols, label) {
  ambiguous <- candidates %>%
    count(across(all_of(join_cols)), name = "n_people") %>%
    filter(n_people > 1)
  if (nrow(ambiguous) > 0) {
    message(sprintf("  jensenius %s: %d ambiguous candidate numbers, names left missing", label, nrow(ambiguous)))
  }
  candidates %>%
    left_join(ambiguous, by = join_cols) %>%
    mutate(
      across(c(Cand_name, Cand_party), ~ if_else(is.na(n_people), .x, NA_character_)),
      Cand_no = if_else(is.na(n_people), Cand_no, NA_integer_)
    ) %>%
    distinct(across(all_of(join_cols)), .keep_all = TRUE) %>%
    select(-n_people)
}

candidates_by_year <- imap(candidates_by_year, ~ blank_ambiguous_candidates(.x, c("State_name", "PC_id", "vote_column_no"), .y))
candidates_up_2009 <- blank_ambiguous_candidates(candidates_up_2009, c("PC_id", "AC_no", "vote_column_no"), "2009 UP")

jensenius_files <- list.files(
  file.path(jensenius_dir, "Data"),
  pattern = "_PSdata_\\d{4}\\.csv$",
  recursive = TRUE,
  full.names = TRUE
)

jensenius_reconciliation <- list()

for (yr in c("2009", "2014", "2019")) {
  year_files <- jensenius_files %>% keep(~ str_detect(.x, paste0("_PSdata_", yr)))

  year_long <- map(year_files, function(path) {
    state_abbrev <- str_extract(basename(path), "^[A-Z]{2}")
    state_name <- unname(jensenius_states[state_abbrev])

    raw <- read_csv(path, col_types = cols(.default = col_character()))

    long <- raw %>%
      mutate(across(c(Votes_total, Votes_NOTA, starts_with("Votes_cand")), as.numeric)) %>%
      pivot_longer(
        starts_with("Votes_cand"),
        names_to = "vote_column",
        values_to = "votes",
        values_drop_na = TRUE   # NA = no candidate in that column for this PC
      ) %>%
      transmute(
        NAME1 = state_name,
        pc_no = as.integer(PC_no),
        pc_name = str_squish(PC_name),
        ac_no = as.integer(AC_no),
        NAME2 = str_squish(AC_name),
        NAME3 = str_squish(PS_id),
        vote_column_no = as.integer(str_remove(vote_column, "Votes_cand")),
        votes,
        nota_votes = Votes_NOTA,
        source_total_votes = Votes_total
      )

    # Attach candidate names and parties.
    if (state_abbrev == "UP" && yr == "2009") {
      long <- long %>%
        left_join(
          candidates_up_2009 %>% select(PC_id, AC_no, vote_column_no, Cand_no, Cand_name, Cand_party),
          by = c("pc_no" = "PC_id", "ac_no" = "AC_no", "vote_column_no"),
          relationship = "many-to-one"
        )
    } else {
      long <- long %>%
        left_join(
          candidates_by_year[[yr]] %>%
            filter(State_name == state_name) %>%
            select(PC_id, vote_column_no, Cand_no, Cand_name, Cand_party),
          by = c("pc_no" = "PC_id", "vote_column_no"),
          relationship = "many-to-one"
        )
    }

    unmatched <- long %>% filter(is.na(Cand_name))
    if (nrow(unmatched) > 0) {
      message(sprintf(
        "  jensenius %s %s: %s booth-candidate rows (%s votes) with no candidate-list match; kept with candidate missing",
        state_abbrev, yr, format(nrow(unmatched), big.mark = ","), format(sum(unmatched$votes), big.mark = ",")
      ))
    }

    long
  }) %>%
    bind_rows()

  year_long <- year_long %>%
    mutate(
      source = "jensenius2025",
      election = paste0("LS", yr),
      year = as.integer(yr),
      election_type = lok_sabha,
      cand_no = Cand_no,
      candidate = Cand_name,
      party = Cand_party,
      is_postal = FALSE
    ) %>%
    add_booth_total(c("NAME1", "ac_no", "NAME3"))

  jensenius_reconciliation[[yr]] <- write_election(
    year_long,
    key_cols = c("NAME1", "ac_no", "NAME3", "vote_column_no"),
    booth_cols = c("NAME1", "ac_no", "NAME3"),
    source_vote_sum = sum(year_long$votes, na.rm = TRUE)
  )
}

reconciliation$jensenius <- bind_rows(jensenius_reconciliation)
rm(year_long)
gc()


# ---- 3. Susewind india-religion-politics -----------------------------------
# Wide files: one votes_<party>_<yy> column per party, no candidate names.
# Independents are separate columns (ind1, ind2, ...) in some years and one
# summed "ind" column in others; kept exactly as the source labels them.
#
# Domain rule: the 2007, 2009 and 2012 tables fill 0 for parties not on the
# ballot in an AC. A party-AC combination with zero votes across the whole AC
# is treated as "not contesting" and dropped; zeros in a booth where the party
# did contest the AC are kept.

susewind_dir <- file.path(sources_dir, "india-religion-politics")

susewind_tables <- tribble(
  ~table,              ~election, ~state,          ~yy,  ~ac_col,
  "upvidhansabha2007", "VS2007",  "Uttar Pradesh", "07", "ac_id_07",
  "uploksabha2009",    "LS2009",  "Uttar Pradesh", "09", "ac_id_09",
  "upvidhansabha2012", "VS2012",  "Uttar Pradesh", "12", "ac_id_09",
  "uploksabha2014",    "LS2014",  "Uttar Pradesh", "14", "ac_id_09",
  "gujloksabha2014",   "LS2014",  "Gujarat",       "14", "ac_id_09",
  "upvidhansabha2017", "VS2017",  "Uttar Pradesh", "17", "ac_id_09"
)

# Post-2008 UP assembly names, to fill NAME2 for the ac_id_09 tables.
up_ac_names <- read_csv(
  file.path(sources_dir, "up_form20_rohankumar", "data", "UP_assembly_constituencies.csv"),
  col_types = cols(ac_no = col_integer(), .default = col_character())
) %>%
  select(ac_no, ac_name)

susewind_reconciliation <- list()

for (i in seq_len(nrow(susewind_tables))) {
  tbl <- susewind_tables %>% slice(i)
  table_name <- tbl %>% pull(table)
  yy <- tbl %>% pull(yy)
  booth_col <- paste0("booth_id_", yy)

  raw <- list.files(file.path(susewind_dir, table_name), pattern = "\\.csv$", full.names = TRUE) %>%
    keep(~ str_detect(basename(.x), paste0("^", table_name))) %>%  # the main table, possibly split -a/-b/-c
    map(~ read_csv(.x, col_types = cols(.default = col_character()))) %>%
    bind_rows()

  party_cols <- names(raw) %>%
    keep(~ str_detect(.x, paste0("^votes_.*_", yy, "$"))) %>%
    discard(~ str_detect(.x, "_percent_")) %>%
    discard(~ .x == paste0("votes_nota_", yy))   # NOTA goes to nota_votes, not a party row

  # Read as text so unparseable vote cells are visible. Gujarat LS 2014 has
  # four ("2,83", "46,22", "17,69", "1 Page 6"); they are kept with votes
  # missing and a qa_flag rather than guessed.
  source_vote_sum <- raw %>%
    select(all_of(party_cols)) %>%
    mutate(across(everything(), ~ suppressWarnings(as.numeric(.x)))) %>%
    as.matrix() %>%
    sum(na.rm = TRUE)

  # Booth-level attributes, where the table has them.
  booth_attributes <- c(
    electors = paste0("electors_", yy),
    turnout = paste0("turnout_", yy),
    male_votes = paste0("male_votes_", yy),
    female_votes = paste0("female_votes_", yy),
    nota_votes = paste0("nota_", yy),
    tendered_votes = paste0("tendered_", yy)
  )
  booth_attributes <- booth_attributes[booth_attributes %in% names(raw)]

  long <- raw %>%
    select(ac_no = all_of(tbl %>% pull(ac_col)), NAME3 = all_of(booth_col), all_of(booth_attributes), all_of(party_cols)) %>%
    mutate(across(all_of(names(booth_attributes)), ~ suppressWarnings(as.numeric(.x)))) %>%
    pivot_longer(all_of(party_cols), names_to = "party", values_to = "votes_raw", values_drop_na = TRUE) %>%
    mutate(
      party = str_remove(party, "^votes_") %>% str_remove(paste0("_", yy, "$")),
      votes = suppressWarnings(as.numeric(votes_raw)),
      qa_flag = if_else(is.na(votes), paste0("unparseable vote cell in source: '", votes_raw, "'"), NA_character_)
    ) %>%
    group_by(ac_no, party) %>%
    filter(sum(votes, na.rm = TRUE) > 0) %>%   # not-contesting rule, see above
    ungroup() %>%
    select(-votes_raw)

  long <- long %>%
    mutate(
      source = "susewind",
      election = tbl %>% pull(election),
      year = as.integer(paste0("20", yy)),
      election_type = if_else(str_starts(election, "LS"), lok_sabha, vidhan_sabha),
      NAME1 = tbl %>% pull(state),
      ac_no = as.integer(ac_no),
      is_postal = FALSE
    ) %>%
    add_booth_total(c("NAME1", "ac_no", "NAME3"))

  if (tbl %>% pull(state) == "Uttar Pradesh" && tbl %>% pull(ac_col) == "ac_id_09") {
    long <- long %>%
      left_join(up_ac_names, by = "ac_no", relationship = "many-to-one") %>%
      rename(NAME2 = ac_name)
  }

  susewind_reconciliation[[table_name]] <- write_election(
    long,
    key_cols = c("NAME1", "ac_no", "NAME3", "party"),
    booth_cols = c("NAME1", "ac_no", "NAME3"),
    source_vote_sum = source_vote_sum,
    # Gujarat and UP both have an LS2014 table, so the file name carries the table.
    label = paste("susewind", table_name, sep = "_")
  )
}

reconciliation$susewind <- bind_rows(susewind_reconciliation)
rm(raw, long)
gc()


# ---- 4. UP Form 20, 2012-2024 (Rohan Kumar repo) ---------------------------
# Already long, with candidate names. NOTA rows move to nota_votes. Booth
# attributes come from the booths table; each AC's parse grade is attached so
# users can filter on it. POSTAL pseudo-booths are kept and flagged.

upform20_dir <- file.path(sources_dir, "up_form20_rohankumar", "data")

upform20_long <- list.files(file.path(upform20_dir, "long"), full.names = TRUE) %>%
  map(~ read_csv(.x, col_types = cols(ac_no = col_integer(), candidate_sr = col_integer(), votes = col_double(), .default = col_character()))) %>%
  bind_rows()

upform20_booths <- read_csv(
  file.path(upform20_dir, "UP_Form20_booths.csv.gz"),
  col_types = cols(.default = col_character())
) %>%
  transmute(
    election,
    ac_no = as.integer(ac_no),
    booth_id,
    NAME3_b = booth_name,
    is_postal = is_postal == "1",
    electors = as.numeric(electors),
    turnout = as.numeric(voters_total),
    male_votes = as.numeric(voters_male),
    female_votes = as.numeric(voters_female),
    tendered_votes = as.numeric(tendered),
    rejected_votes = as.numeric(rejected),
    nota_votes = as.numeric(nota),
    source_total_votes = as.numeric(file_total)
  )

upform20_grades <- read_csv(
  file.path(upform20_dir, "UP_Form20_quality_report.csv"),
  col_types = cols(ac_no = col_integer(), .default = col_character())
) %>%
  select(election, ac_no, source_quality_grade = grade)

# NOTA rows: party_std NOTA, plus 319 rows labelled "NONE OF ABOVE" with no party_std.
upform20_long <- upform20_long %>%
  mutate(is_nota = coalesce(party_std == "NOTA", FALSE) | coalesce(candidate == "NONE OF ABOVE", FALSE))

upform20 <- upform20_long %>%
  filter(!is_nota) %>%
  left_join(upform20_booths, by = c("election", "ac_no", "booth_id"), relationship = "many-to-one") %>%
  left_join(upform20_grades, by = c("election", "ac_no"), relationship = "many-to-one") %>%
  mutate(
    source = "upform20",
    year = as.integer(str_sub(election, 3, 6)),
    election_type = if_else(str_starts(election, "LS"), lok_sabha, vidhan_sabha),
    NAME1 = "Uttar Pradesh",
    NAME2 = ac_name,
    NAME3 = booth_id,
    cand_no = candidate_sr
  ) %>%
  add_booth_total(c("election", "ac_no", "NAME3"))

upform20_reconciliation <- list()
for (el in sort(unique(upform20$election))) {
  election_rows <- upform20 %>% filter(election == el)
  upform20_reconciliation[[el]] <- write_election(
    election_rows,
    key_cols = c("ac_no", "NAME3", "cand_no"),
    booth_cols = c("ac_no", "NAME3"),
    source_vote_sum = upform20_long %>%
      filter(election == el, !is_nota) %>%
      pull(votes) %>%
      sum(na.rm = TRUE)
  )
}
reconciliation$upform20 <- bind_rows(upform20_reconciliation)
rm(upform20_long, upform20, election_rows)
gc()


# ---- 5. DataMeet Mumbai VS 2014 --------------------------------------------
# Long, one row per booth x candidate, plus five pseudo-candidates per booth
# (valid, rejected, nota, total, tendered) that become booth columns.

mumbai_raw <- read_csv(
  file.path(sources_dir, "datameet_mumbai2014", "mumbai2014.csv"),
  col_types = cols(pc = col_integer(), ac = col_integer(), votes = col_double(), .default = col_character())
)

pseudo_candidates <- c("valid", "rejected", "nota", "total", "tendered")

mumbai_booth_totals <- mumbai_raw %>%
  filter(candidate %in% pseudo_candidates) %>%
  # A booth repeated in the source would give more than one value here; leave
  # those booths' totals missing rather than pick one (the booth itself also
  # fails the key check below and goes to review).
  group_by(ac, booth, candidate) %>%
  filter(n() == 1) %>%
  ungroup() %>%
  pivot_wider(id_cols = c(ac, booth), names_from = candidate, values_from = votes)

mumbai <- mumbai_raw %>%
  filter(!candidate %in% pseudo_candidates) %>%
  left_join(mumbai_booth_totals, by = c("ac", "booth"), relationship = "many-to-one") %>%
  transmute(
    source = "datameet",
    election = "VS2014",
    year = 2014L,
    election_type = vidhan_sabha,
    NAME1 = "Maharashtra",
    pc_no = pc,
    pc_name,
    ac_no = ac,
    NAME2 = ac_name,
    NAME3 = booth,
    candidate,
    party,
    votes,
    is_postal = FALSE,
    nota_votes = nota,
    rejected_votes = rejected,
    tendered_votes = tendered,
    source_total_votes = total
  ) %>%
  add_booth_total(c("ac_no", "NAME3"))

reconciliation$datameet <- write_election(
  mumbai,
  key_cols = c("ac_no", "NAME3", "candidate"),
  booth_cols = c("ac_no", "NAME3"),
  source_vote_sum = mumbai_raw %>% filter(!candidate %in% pseudo_candidates) %>% pull(votes) %>% sum(na.rm = TRUE)
)
rm(mumbai_raw, mumbai)


# ---- 6. Auxiliary tables (not booth x candidate results) -------------------
# Converted to parquet as they are, so the source CSVs can go.

# Jensenius booth -> Census 2011 village/town links (one booth can map to
# several villages and vice versa). UK 2009 has UTF-7 mangled headers.
jensenius_crosswalk <- list.files(
  file.path(jensenius_dir, "Data"),
  pattern = "_mergefile_\\d{4}\\.csv$",
  recursive = TRUE,
  full.names = TRUE
) %>%
  map(function(path) {
    # UK 2009 is saved as UTF-7 ("+AF8-" is "_", "+ACI-" is a quote), so
    # decode it first or quoted village names break the columns.
    file_text <- read_lines(path)
    if (any(str_detect(file_text, fixed("+AF8-")))) file_text <- iconv(file_text, from = "UTF-7", to = "UTF-8")
    read_csv(I(paste(file_text, collapse = "\n")), col_types = cols(.default = col_character())) %>%
      mutate(
        NAME1 = unname(jensenius_states[str_extract(basename(path), "^[A-Z]{2}")]),
        year = as.integer(str_extract(basename(path), "\\d{4}"))
      )
  }) %>%
  bind_rows() %>%
  relocate(NAME1, year)
write_parquet(jensenius_crosswalk, file.path(aux_dir, "jensenius2025_booth_census2011_crosswalk.parquet"))

file.copy(
  file.path(sources_dir, "sage", "India_2019_polygons.parquet"),
  file.path(aux_dir, "sage_LS2019_booth_polygons.parquet"),
  overwrite = TRUE
)

# SAGE booth locations as GeoParquet: one point per located booth, so GIS
# tools can read it directly. (The polygons file above is already GeoParquet.)
# Built from the canonical results, so booths sent to review are left out.
# GDAL in this R build has no Parquet driver, so the WKB column and the "geo"
# metadata (GeoParquet 1.1) are written by hand; no crs entry means OGC:CRS84,
# i.e. plain longitude/latitude.
sage_booth_points <- open_dataset(file.path(results_dir, "sage_LS2019.parquet")) %>%
  filter(!is.na(latitude), !is.na(longitude)) %>%
  distinct(NAME1, NAME2, NAME3, NAME3_b, NAME3_c, latitude, longitude, geometry_type_b, geocode_duplicates) %>%   # booth-level fields only (match_confidence is per party row)
  collect()

stopifnot(!anyDuplicated(sage_booth_points %>% select(NAME1, NAME2, NAME3)))

point_wkb <- sage_booth_points %>%
  sf::st_as_sf(coords = c("longitude", "latitude"), crs = 4326, remove = FALSE) %>%
  sf::st_geometry() %>%
  sf::st_as_binary()

sage_points_table <- arrow_table(
  sage_booth_points %>% mutate(source = "sage", election = "LS2019", year = 2019L),
  geometry = Array$create(unclass(point_wkb), type = binary())
)
sage_points_table$metadata$geo <- jsonlite::toJSON(
  list(
    version = "1.1.0",
    primary_column = "geometry",
    columns = list(geometry = list(
      encoding = "WKB",
      geometry_types = list("Point"),
      bbox = c(
        min(sage_booth_points$longitude), min(sage_booth_points$latitude),
        max(sage_booth_points$longitude), max(sage_booth_points$latitude)
      )
    ))
  ),
  auto_unbox = TRUE,
  digits = NA
)
write_parquet(sage_points_table, file.path(aux_dir, "sage_LS2019_booth_points.parquet"))

read_csv(file.path(upform20_dir, "polling_stations", "UP_polling_stations_2026.csv.gz"), col_types = cols(.default = col_character())) %>%
  write_parquet(file.path(aux_dir, "upform20_UP_polling_stations_2026.parquet"))

read_csv(file.path(upform20_dir, "UP_Form20_quality_report.csv"), col_types = cols(.default = col_character())) %>%
  write_parquet(file.path(aux_dir, "upform20_quality_report.parquet"))

read_csv(file.path(upform20_dir, "UP_Form20_candidates_ac_totals.csv"), col_types = cols(.default = col_character())) %>%
  write_parquet(file.path(aux_dir, "upform20_candidate_ac_totals.parquet"))

read_csv(file.path(upform20_dir, "UP_bye_elections_2013_2018_constituency_results.csv"), col_types = cols(.default = col_character())) %>%
  write_parquet(file.path(aux_dir, "upform20_UP_bye_elections_2013_2018_constituency.parquet"))

# Lookups used above, kept so the source CSVs can be deleted.
list.files(file.path(jensenius_dir, "Supplementary materials"), pattern = "^candidate_order.*\\.csv$", full.names = TRUE) %>%
  set_names(~ str_remove(basename(.x), "\\.csv$")) %>%
  map(~ read_csv(.x, col_types = cols(.default = col_character()))) %>%
  bind_rows(.id = "list") %>%
  write_parquet(file.path(aux_dir, "jensenius2025_candidate_lists.parquet"))

up_ac_names %>%
  write_parquet(file.path(aux_dir, "upform20_UP_assembly_constituencies.parquet"))

read_csv(file.path(susewind_dir, "uploksabha2014", "Candidates.csv"), col_types = cols(.default = col_character())) %>%
  write_parquet(file.path(aux_dir, "susewind_eci_LS2014_candidates.parquet"))

read_csv(file.path(susewind_dir, "uploksabha2014", "Political_parties.csv"), col_types = cols(.default = col_character())) %>%
  write_parquet(file.path(aux_dir, "susewind_eci_LS2014_parties.parquet"))


# ---- 7. Validation ----------------------------------------------------------

reconciliation_table <- bind_rows(reconciliation) %>%
  mutate(vote_gap = source_votes - results_votes - review_votes)

print(reconciliation_table, n = Inf, width = Inf)
write_csv(reconciliation_table, file.path(out_dir, "reconciliation.csv"))

stopifnot(all(abs(reconciliation_table$vote_gap) < 1))

# Whole folder must open as one dataset with the canonical schema.
all_results <- open_dataset(results_dir)
stopifnot(all(names(canonical_schema) %in% names(all_results$schema)))

all_results %>%
  count(source, election, NAME1) %>%
  collect() %>%
  arrange(source, election, NAME1) %>%
  print(n = Inf)
