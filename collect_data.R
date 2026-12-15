# collect_data.R
# Collects all web data for the project and saves it as CSV files in data/raw/.
# Run it once: the report reads the saved files, so it compiles without API keys.
#
# API keys are read from ~/.Renviron (FEC_API_KEY and CONGRESS_API_KEY).
# Packages: httr, jsonlite, xml2, yaml, dplyr, tidyr, readr.
# Run time is about 30 minutes, because of the pause after each FEC request.

library(httr)
library(jsonlite)
library(xml2)
library(yaml)
library(dplyr)
library(tidyr)
library(readr)

FEC_KEY      <- Sys.getenv("FEC_API_KEY")
CONGRESS_KEY <- Sys.getenv("CONGRESS_API_KEY")

# Verify that the required API keys are available
if (FEC_KEY == "") {
  stop("FEC_API_KEY is missing. See README.md for setup instructions.")
}

if (CONGRESS_KEY == "") {
  stop("CONGRESS_API_KEY is missing. See README.md for setup instructions.")
}

FEC_URL         <- "https://api.open.fec.gov/v1/"
CONGRESS_URL    <- "https://api.congress.gov/v3/house-vote/"
CLERK_URL       <- "https://clerk.house.gov/evs/"
LEGISLATORS_URL <- "https://unitedstates.github.io/congress-legislators/"
TERMS_URL       <- "https://raw.githubusercontent.com/unitedstates/congress-legislators/main/"

dir.create("data/raw", recursive = TRUE, showWarnings = FALSE)
dir.create("data/manual", recursive = TRUE, showWarnings = FALSE)


# ---- Inputs ----------------------------------------------------------------

# PACs of the eight largest U.S.-headquartered firms in the 2022 Defense News
# Top 100, identified by FEC committee ID
defense_pacs <- tribble(
  ~company,           ~committee_id,
  "Lockheed Martin",  "C00303024",
  "RTX",              "C00097568",
  "Boeing",           "C00142711",
  "Northrop Grumman", "C00088591",
  "General Dynamics", "C00078451",
  "L3Harris",         "C00100321",
  "HII",              "C00325092",
  "Leidos",           "C00546234"
)

# Final House passage votes, by House Clerk roll call number
key_votes <- tribble(
  ~congress, ~session, ~year, ~roll, ~bill,      ~type,
  117,       1,        2021,  405,   "S.1605",   "NDAA",
  117,       2,        2022,  145,   "H.R.7691", "Aid",
  117,       2,        2022,  516,   "H.R.7776", "NDAA",
  118,       1,        2023,  723,   "H.R.2670", "NDAA",
  118,       2,        2024,  146,   "H.R.8036", "Aid",
  118,       2,        2024,  151,   "H.R.8035", "Aid",
  118,       2,        2024,  152,   "H.R.8034", "Aid",
  118,       2,        2024,  500,   "H.R.5009", "NDAA"
)

# 2020 cycle money is paired with 117th Congress votes, 2022 with the 118th
CYCLES <- c("2020", "2022")


# ---- Helper functions --------------------------------------------------------

# Sends one request to the FEC API and returns the parsed JSON
fec_get <- function(endpoint, query) {
  query$api_key <- FEC_KEY
  response <- GET(paste0(FEC_URL, endpoint), query = query)
  stop_for_status(response)
  Sys.sleep(4) # the FEC allows 1,000 requests per hour per key
  fromJSON(content(response, as = "text", encoding = "UTF-8"))
}

# Keeps the columns we need from an API results table, as text. Columns that
# hold lists (e.g. a committee's candidate IDs) become "a;b;c".
results_to_table <- function(results, cols) {
  if (length(results) == 0 || nrow(results) == 0) return(NULL)
  table <- results[, intersect(cols, names(results)), drop = FALSE]
  for (col in names(table)) {
    if (is.list(table[[col]])) {
      table[[col]] <- sapply(table[[col]], paste, collapse = ";")
    }
  }
  as_tibble(mutate(table, across(everything(), as.character)))
}

# The FEC accepts many candidate IDs in one request as repeated
# candidate_id=... parameters
id_query <- function(ids) {
  setNames(as.list(ids), rep("candidate_id", length(ids)))
}


# ---- 1. Defense PAC contributions (FEC Schedule B) ---------------------------

SB_COLS <- c("committee_id", "recipient_committee_id", "recipient_name",
             "recipient_state", "disbursement_date", "disbursement_amount",
             "disbursement_description", "line_number", "memo_code", "sub_id")

pac_disbursements <- list()

for (i in 1:nrow(defense_pacs)) {
  for (cycle in CYCLES) {
    message("Schedule B: ", defense_pacs$company[i], " ", cycle)
    query <- list(committee_id = defense_pacs$committee_id[i],
                  two_year_transaction_period = cycle,
                  per_page = 100)

    repeat {
      response_dict <- fec_get("schedules/schedule_b/", query)
      page <- results_to_table(response_dict$results, SB_COLS)
      if (is.null(page)) break

      page$company <- defense_pacs$company[i]
      page$cycle   <- cycle
      pac_disbursements[[length(pac_disbursements) + 1]] <- page

      # Schedule B has no page numbers: the next request asks for the records
      # that come after the last one received
      last <- response_dict$pagination$last_indexes
      if (nrow(page) < 100 || is.null(last$last_index)) break
      query$last_index <- last$last_index
      query$last_disbursement_date <- last$last_disbursement_date
    }
  }
}

pac_disbursements <- bind_rows(pac_disbursements)
write_csv(pac_disbursements, "data/raw/fec_defense_pac_disbursements.csv")


# ---- 2. Roll call votes --------------------------------------------------------

votes <- list()

for (i in 1:nrow(key_votes)) {
  vote_info <- key_votes[i, ]

  if (vote_info$congress == 117) {
    # 117th Congress: scrape the House Clerk's XML file for the vote
    url <- paste0(CLERK_URL, vote_info$year, "/roll", sprintf("%03d", vote_info$roll), ".xml")
    response <- GET(url, user_agent("SURV727 student project (academic use)"))
    doc <- read_xml(content(response, as = "text", encoding = "UTF-8"))
    Sys.sleep(1) # be polite to the Clerk's server

    records    <- xml_find_all(doc, "//recorded-vote")
    legislator <- xml_find_first(records, "legislator")
    member_votes <- tibble(bioguide_id = xml_attr(legislator, "name-id"),
                           name        = xml_text(legislator),
                           party       = xml_attr(legislator, "party"),
                           state       = xml_attr(legislator, "state"),
                           vote        = xml_text(xml_find_first(records, "vote")))
  } else {
    # 118th Congress: Congress.gov API. Two pages of 250 cover all 435 seats.
    url <- paste0(CONGRESS_URL, vote_info$congress, "/", vote_info$session, "/",
                  vote_info$roll, "/members")
    member_votes <- list()
    for (offset in c(0, 250)) {
      response <- GET(url, query = list(api_key = CONGRESS_KEY, format = "json",
                                        limit = 250, offset = offset))
      response_dict <- fromJSON(content(response, as = "text", encoding = "UTF-8"))
      member_votes[[length(member_votes) + 1]] <- response_dict$houseRollCallVoteMemberVotes$results
    }
    member_votes <- bind_rows(member_votes) %>%
      transmute(bioguide_id = bioguideID,
                name        = paste(firstName, lastName),
                party       = voteParty,
                state       = voteState,
                vote        = voteCast) %>%
      distinct(bioguide_id, .keep_all = TRUE)
  }

  # attach the vote's details (congress, roll, bill, ...) to every member's row
  votes[[i]] <- cross_join(vote_info, member_votes)
}

votes <- bind_rows(votes)
write_csv(votes, "data/raw/house_key_votes.csv")


# ---- 3. ID crosswalk (bioguide ID <-> FEC candidate IDs) -----------------------

legislators <- bind_rows(
  read_csv(paste0(LEGISLATORS_URL, "legislators-current.csv"), col_types = cols(.default = "c")),
  read_csv(paste0(LEGISLATORS_URL, "legislators-historical.csv"), col_types = cols(.default = "c"))
) %>%
  filter(bioguide_id %in% votes$bioguide_id) %>%
  select(bioguide_id, first_name, last_name, fec_ids, type, state, district) %>%
  distinct(bioguide_id, .keep_all = TRUE)

write_csv(legislators, "data/raw/legislators_crosswalk.csv")


# ---- 3b. House terms -------------------------------------------------------------
# Start and end dates of each member's House terms, used to find members who
# joined partway through a Congress (special-election winners)

member_terms <- list()

for (file in c("legislators-current.yaml", "legislators-historical.yaml")) {
  people <- read_yaml(paste0(TERMS_URL, file))
  for (person in people) {
    if (!isTRUE(person$id$bioguide %in% votes$bioguide_id)) next
    for (term in person$terms) {
      if (term$type == "rep" && term$end >= "2021-01-01") {
        member_terms[[length(member_terms) + 1]] <- tibble(bioguide_id = person$id$bioguide,
                                                           term_start  = term$start,
                                                           term_end    = term$end,
                                                           state       = term$state,
                                                           district    = as.character(term$district))
      }
    }
  }
}

member_terms <- bind_rows(member_terms) %>% arrange(bioguide_id, term_start)
write_csv(member_terms, "data/raw/member_terms.csv")


# ---- 4. Members' campaign receipts and committees ------------------------------
# We ask the FEC only about our members' own IDs, in small batches that each fit
# on one results page. Downloading the full list of House candidates page by
# page duplicates and drops records, because its sort order is not unique.

members <- votes %>%
  distinct(congress, bioguide_id) %>%
  mutate(cycle = ifelse(congress == 117, "2020", "2022"))

# Members can also have Senate or presidential IDs; House IDs start with "H"
member_ids <- legislators %>%
  select(bioguide_id, fec_ids) %>%
  separate_longer_delim(fec_ids, ",") %>%
  mutate(candidate_id = trimws(fec_ids)) %>%
  filter(startsWith(candidate_id, "H")) %>%
  distinct(bioguide_id, candidate_id)

all_ids    <- sort(unique(member_ids$candidate_id))
id_batches <- split(all_ids, ceiling(seq_along(all_ids) / 25))

# (a) Total receipts for each cycle: the denominator of the defense share
member_totals <- list()

for (cycle in CYCLES) {
  for (batch in id_batches) {
    response_dict <- fec_get("candidates/totals/",
                             c(list(cycle = cycle, per_page = 100), id_query(batch)))
    table <- results_to_table(response_dict$results,
                              c("candidate_id", "name", "party", "state", "district",
                                "incumbent_challenge", "receipts"))
    if (!is.null(table)) {
      table$cycle <- cycle
      member_totals[[length(member_totals) + 1]] <- table
    }
  }
}

member_totals <- bind_rows(member_totals) %>%
  distinct(candidate_id, cycle, .keep_all = TRUE)

# A few members (e.g. Byron Donalds in 2020) don't come back from the batch
# request, so we ask about each one still missing individually
found <- members %>%
  inner_join(member_ids, by = "bioguide_id", relationship = "many-to-many") %>%
  semi_join(member_totals, by = c("candidate_id", "cycle")) %>%
  distinct(congress, bioguide_id)

missing <- members %>%
  anti_join(found, by = c("congress", "bioguide_id")) %>%
  inner_join(member_ids, by = "bioguide_id", relationship = "many-to-many") %>%
  distinct(candidate_id, cycle)

retried <- list()

for (i in seq_len(nrow(missing))) {
  response_dict <- fec_get(paste0("candidate/", missing$candidate_id[i], "/totals/"),
                           list(cycle = missing$cycle[i], election_full = "false"))
  table <- results_to_table(response_dict$results, c("receipts", "cycle"))
  if (!is.null(table)) {
    table <- filter(table, cycle == missing$cycle[i])
    table$candidate_id <- missing$candidate_id[i]
    retried[[length(retried) + 1]] <- table
  }
}

member_totals <- bind_rows(member_totals, retried) %>%
  distinct(candidate_id, cycle, .keep_all = TRUE)

write_csv(member_totals, "data/raw/fec_member_totals.csv")

# (b) Campaign committees, to link PAC payments to members. No designation
# filter: the FEC shows a committee's current designation, so members who have
# since left the House no longer have a "principal" committee. Leadership PACs
# (D) and joint fundraising committees (J) are dropped.

member_committees <- list()

for (i in seq_along(id_batches)) {
  message("Committees: batch ", i, " of ", length(id_batches))
  response_dict <- fec_get("committees/", c(list(per_page = 100), id_query(id_batches[[i]])))
  table <- results_to_table(response_dict$results,
                            c("committee_id", "name", "candidate_ids",
                              "committee_type", "designation", "cycles"))
  if (!is.null(table)) {
    member_committees[[length(member_committees) + 1]] <- table
  }
}

member_committees <- bind_rows(member_committees) %>%
  distinct(committee_id, .keep_all = TRUE) %>%
  filter(!designation %in% c("D", "J")) %>%
  separate_longer_delim(candidate_ids, ";") %>%
  rename(candidate_id = candidate_ids) %>%
  filter(candidate_id %in% all_ids) %>%
  group_by(committee_id) %>%
  filter(n_distinct(candidate_id) == 1) %>%
  ungroup()

write_csv(member_committees, "data/raw/fec_member_committees.csv")


# ---- Armed Services template ----------------------------------------------------

votes %>%
  distinct(congress, bioguide_id, .keep_all = TRUE) %>%
  select(congress, bioguide_id, name, party, state) %>%
  arrange(congress, name) %>%
  mutate(hasc = NA_integer_) %>%
  write_csv("data/manual/hasc_template.csv")



