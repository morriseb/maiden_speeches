library(xml2)
library(dplyr)
# library(stringr)
library(purrr)
library(httr2)
# library(tibble)

base_url  <- "https://members-api.parliament.uk/api/Members"
odata_url <- "https://data.parliament.uk/membersdataplatform/open/OData.svc/"

# ---- maiden speeche data from mnis ------------------------------
read_mps <- function(url) {
  # read xml feed
  xml <- read_xml(url)

  # extract the XML namespaces so R knows how to interpret tag prefixes
  ns <- xml_ns(xml)


xml <- read_xml(
  "https://data.parliament.uk/membersdataplatform/open/OData.svc/Members?$filter=not%20MemberMaidenSpeeches/any()%20and%20House_Id%20eq%201%20and%20EndDate%20eq%20null%20and%20StartDate%20ge%20datetime%272024-07-04T00:00:00%27&$expand=MemberMaidenSpeeches&$select=NameDisplayAs"
)

# extract the XML namespaces so R knows how to interpret tag prefixes
ns <- xml_ns(xml)
  
# find all <entry> nodes (each MP is one entry)
  entries <- xml_find_all(xml, ".//d1:entry", ns)

  # loop over each entry and extract ID + name
  map_df(entries, function(entry) {
    # extract the MP's display name
    name <- xml_text(xml_find_first(entry, ".//d:NameDisplayAs", ns))

    # extract the <id> element (contains the URL with the numeric Member ID)
    id_url <- xml_text(xml_find_first(entry, ".//d1:id", ns))

    # pull out just the number inside Members(XXXX)
    id_num <- str_extract(id_url, "(?<=Members\\()\\d+(?=\\))")

    # return a row with ID and name
    tibble(id = as.integer(id_num), name = name)
  })
}

no_maiden <- read_mps(paste0(
  odata_url,
  "Members?$filter=not%20MemberMaidenSpeeches/any()%20and%20House_Id%20eq%201%20and%20EndDate%20eq%20null%20and%20StartDate%20ge%20datetime%272024-07-04T00:00:00%27&$expand=MemberMaidenSpeeches&$select=NameDisplayAs"
))

# ------------ adding oaths ------------

# look up the name of the oath link in the OData metadata
oath_filter <- paste(
  "not MemberConstituencies/any(c: c/EndDate eq null and c/MemberConstituencyOaths/any())",
  "and House_Id eq 1 and EndDate eq null"
)

no_oath <- read_mps(paste0(
  odata_url,
  "Members?$filter=", URLencode(oath_filter),
  "&$select=NameDisplayAs"
))

# --------- adding start date, party etc., -----------
# extract list of IDs
ids <- no_maiden$id

# get one member's details from the Members API
get_member <- function(id) {
  request(paste0("https://members-api.parliament.uk/api/Members/", id)) |>
    req_perform() |>
    resp_body_json()
}

# loop over IDs
members <- map(ids, get_member)

# extract party, constituency and start date
details <- map_df(members, function(member) {
  m <- member$value$latestHouseMembership

  tibble(
    id           = member$value$id,
    party        = member$value$latestParty$name,
    constituency = m$membershipFrom,
    start_date   = as.Date(substr(m$membershipStartDate, 1, 10))
  )
})


# ---- format table ---------------------------------
# MPs who haven't made a maiden speech, and whether they've taken the oath
no_maiden <- no_maiden |>
  left_join(details, by = "id") |>
  mutate(took_oath = !id %in% no_oath$id) |>
  arrange(start_date, name)

no_maiden

# MPs who haven't taken the oath (e.g. Sinn Féin)
no_oath