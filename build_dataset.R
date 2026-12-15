# build_dataset.R
# Builds the analysis dataset from the files saved by collect_data.R:
# one row per House member per Congress, with defense PAC money, total campaign
# receipts, Armed Services membership and votes on the key defense bills.
#
# Output:
#   data/clean/analysis_data.csv      the dataset used in the report
#   data/clean/flowchart_counts.csv   rows left after each exclusion (Figure 1)

library(dplyr)
library(tidyr)
library(readr)

dir.create("data/clean", recursive = TRUE, showWarnings = FALSE)

# Each Congress is paired with the election cycle that came before it, so all
# money counted was given before the votes it is matched to
CYCLE          <- c("117" = "2020", "118" = "2022")
CONGRESS_START <- c("117" = "2021-01-03", "118" = "2023-01-03")

# Claudia Tenney (NY-22) won the regular November 2020 election but was seated
# on February 11, 2021, because the result was contested in court. She is kept,
# unlike members who won special elections during a Congress.
SEATED_LATE_AFTER_REGULAR_ELECTION <- "T000478"

# Leadership PACs that the FEC links to a member but that are not campaign
# committees. Their designation is "U" (unauthorized), not "D", so the filter in
# collect_data.R did not catch them. Other "U" committees in the data are former
# campaign committees converted to PACs after the member left office, and the
# Schedule B recipient names confirm they were campaign committees at the time.
LEADERSHIP_PACS <- c(
  "C00398750",  # Devin Nunes: New PAC / Freedom for America PAC
  "C00363770"   # Pete Sessions: PETE PAC
)


# ---- Read the data -----------------------------------------------------------

read_text_csv <- function(path) read_csv(path, col_types = cols(.default = "c"))

votes        <- read_text_csv("data/raw/house_key_votes.csv")
legislators  <- read_text_csv("data/raw/legislators_crosswalk.csv")
member_terms <- read_text_csv("data/raw/member_terms.csv")
totals       <- read_text_csv("data/raw/fec_member_totals.csv")
committees   <- read_text_csv("data/raw/fec_member_committees.csv")
pac          <- read_text_csv("data/raw/fec_defense_pac_disbursements.csv")

# Hand-made fixes for things the FEC API did not return (sources in the files)
receipts_manual <- read_text_csv("data/manual/receipts_manual.csv")
links_manual    <- read_text_csv("data/manual/committee_links_manual.csv")


# ---- 1. Votes: one row per member per Congress --------------------------------
# "Present" and "Not Voting" count as missing, not as "no"

vote_outcomes <- votes %>%
  mutate(yes = vote %in% c("Yea", "Aye"),
         no  = vote %in% c("Nay", "No")) %>%
  group_by(congress, bioguide_id) %>%
  summarise(party     = last(party),
            yes_votes = sum(yes),
            no_votes  = sum(no),
            ndaa_yes  = sum(yes & type == "NDAA"),
            ndaa_no   = sum(no & type == "NDAA"),
            aid_yes   = sum(yes & type == "Aid"),
            aid_no    = sum(no & type == "Aid"),
            .groups = "drop") %>%
  mutate(cycle = CYCLE[congress])

# The Clerk's member labels change during a Congress (e.g. "Ryan" becomes
# "Ryan (OH)"), so names and states come from the crosswalk instead
vote_outcomes <- vote_outcomes %>%
  left_join(legislators %>%
              transmute(bioguide_id, name = paste(first_name, last_name), state),
            by = "bioguide_id")


# ---- 2. Members' House FEC candidate IDs --------------------------------------

member_ids <- legislators %>%
  select(bioguide_id, fec_ids) %>%
  separate_longer_delim(fec_ids, ",") %>%
  mutate(candidate_id = trimws(fec_ids)) %>%
  filter(startsWith(candidate_id, "H")) %>%
  distinct(bioguide_id, candidate_id)


# ---- 3. Total campaign receipts in the paired cycle ---------------------------

all_totals <- bind_rows(
  totals %>% select(candidate_id, cycle, receipts),
  receipts_manual %>% filter(!is.na(receipts)) %>% select(candidate_id, cycle, receipts)
) %>%
  distinct(candidate_id, cycle, .keep_all = TRUE) %>%
  mutate(receipts = as.numeric(receipts))

member_receipts <- vote_outcomes %>%
  select(congress, bioguide_id, cycle) %>%
  inner_join(member_ids, by = "bioguide_id", relationship = "many-to-many") %>%
  inner_join(all_totals, by = c("candidate_id", "cycle")) %>%
  group_by(congress, bioguide_id) %>%
  summarise(total_receipts = sum(receipts), .groups = "drop")


# ---- 4. Defense PAC contributions in the paired cycle -------------------------
# Line 23 = contributions to federal candidates. Memo entries ("X") are
# notes about other entries, not money given, so they are dropped. Refunds are
# negative amounts and are kept, so each total is net of refunds.

committee_to_member <- bind_rows(
  committees %>% select(committee_id, candidate_id),
  links_manual %>% select(committee_id, candidate_id)
) %>%
  inner_join(member_ids, by = "candidate_id") %>%
  filter(!committee_id %in% LEADERSHIP_PACS) %>%
  distinct(committee_id, bioguide_id)

# Only money to members' own campaign committees counts, so payments to
# leadership PACs, party committees and Senate candidates drop out here
defense_money <- pac %>%
  filter(line_number == "23", is.na(memo_code)) %>%
  mutate(amount = as.numeric(disbursement_amount)) %>%
  inner_join(committee_to_member,
             by = c("recipient_committee_id" = "committee_id"),
             relationship = "many-to-one") %>%
  group_by(cycle, bioguide_id, company) %>%
  summarise(company_dollars = sum(amount), .groups = "drop") %>%
  # A refund of money given in an earlier cycle can make a member's net total
  # negative (5 members, -$1,000 to -$2,000). They received nothing from
  # defense PACs in this cycle, so they are set to $0.
  group_by(cycle, bioguide_id) %>%
  summarise(defense_dollars = max(sum(company_dollars), 0),
            n_defense_pacs  = sum(company_dollars > 0),
            .groups = "drop")


# ---- 5. Armed Services Committee membership (hand-coded) ----------------------

if (file.exists("data/manual/hasc_members.csv")) {
  hasc <- read_text_csv("data/manual/hasc_members.csv") %>%
    distinct(congress, bioguide_id, .keep_all = TRUE) %>%
    transmute(congress, bioguide_id, hasc = as.integer(hasc))
} else {
  stop(
    "Missing data/manual/hasc_members.csv. ",
    "This file is required to reproduce the final analysis."
  )}


# ---- 6. Members in office on the first day of each Congress -------------------

in_office_day_one <- vote_outcomes %>%
  select(congress, bioguide_id) %>%
  left_join(member_terms, by = "bioguide_id", relationship = "many-to-many") %>%
  group_by(congress, bioguide_id) %>%
  summarise(day_one = any(term_start <= CONGRESS_START[congress] &
                            term_end > CONGRESS_START[congress], na.rm = TRUE),
            .groups = "drop") %>%
  mutate(day_one = day_one | bioguide_id %in% SEATED_LATE_AFTER_REGULAR_ELECTION)


# ---- 7. Combine -----------------------------------------------------------------

combined <- vote_outcomes %>%
  left_join(member_receipts, by = c("congress", "bioguide_id")) %>%
  left_join(defense_money, by = c("cycle", "bioguide_id")) %>%
  left_join(hasc, by = c("congress", "bioguide_id")) %>%
  left_join(in_office_day_one, by = c("congress", "bioguide_id")) %>%
  # members with no defense PAC money are the comparison group, so they get 0
  mutate(defense_dollars = coalesce(defense_dollars, 0),
         n_defense_pacs  = coalesce(n_defense_pacs, 0L))


# ---- 8. Exclusions, counting rows after each one --------------------------------
# Non-voting delegates never appear: they cannot vote on final passage.

all_members  <- combined
in_office    <- filter(all_members, day_one)
voted        <- filter(in_office, yes_votes + no_votes > 0)
has_receipts <- filter(voted, !is.na(total_receipts), total_receipts > 0)

flowchart_counts <- bind_rows(
  count(all_members, congress)  %>% mutate(step = "All members in the roll call records"),
  count(in_office, congress)    %>% mutate(step = "In office when the Congress began"),
  count(voted, congress)        %>% mutate(step = "Cast at least one yes or no vote"),
  count(has_receipts, congress) %>% mutate(step = "Has campaign receipts in the paired cycle")
)

analysis_data <- has_receipts


# ---- 9. Analysis variables --------------------------------------------------------

analysis_data <- analysis_data %>%
  mutate(votes_cast     = yes_votes + no_votes,
         pct_yes        = 100 * yes_votes / votes_cast,
         pct_yes_ndaa   = 100 * ndaa_yes / (ndaa_yes + ndaa_no),
         pct_yes_aid    = 100 * aid_yes / (aid_yes + aid_no),
         defense_share  = 100 * defense_dollars / total_receipts,
         # create log money variables for possible other analyses of skewed
         #  contribution amounts. 
         # log1p keeps members with $0 at 0
         log_defense    = log1p(defense_dollars),
         log_receipts   = log(total_receipts),
         party          = factor(party, levels = c("D", "R")),
         congress       = factor(congress)) %>%
  select(congress, bioguide_id, name, party, state, hasc,
         defense_dollars, n_defense_pacs, total_receipts, defense_share,
         log_defense, log_receipts,
         yes_votes, no_votes, votes_cast, pct_yes,
         ndaa_yes, ndaa_no, pct_yes_ndaa, aid_yes, aid_no, pct_yes_aid) %>%
  arrange(congress, name)

write_csv(analysis_data, "data/clean/analysis_data.csv")
write_csv(flowchart_counts, "data/clean/flowchart_counts.csv")