# CES 2024 + House/Senate member metadata merge + modeling + plots

# Inputs 
# ces: CES 2024 respondent file (e.g., CCES24_Common_OUTPUT_vv_topost_final)
# HS118_members: House/Senate member file with at least: bioname, born, chamber, nominate_dim1, party_code


# What this script does:
#   Builds matching name keys for CES and HS data
#   Merges HS member metadata onto CES
#   Recode approvals + respondent demographics
#   Run OLS models + generate plots used in the writeup

library(dplyr)
library(stringr)
library(purrr)
library(tidyr)
library(tibble)
library(readr)
library(broom)
library(ggplot2)


# import CES 2024 data

CCES24_Common_OUTPUT_vv_topost_final <- read_csv("Desktop/CES Data/CCES24_Common_OUTPUT_vv_topost_final.csv")

# Standardize name strings 
# coverts accents, lowercases, punctuation, collapses whitespace

to_ascii_lower <- function(x) {
  x %>%
    iconv(from = "", to = "ASCII//TRANSLIT") %>%
    tolower() %>%
    str_replace_all("[^a-z0-9\\- ]", " ") %>%
    str_replace_all("\\s+", " ") %>%
    str_trim()
}

# HS uses Last name, first name while CES uses first, last   
# covert for reliable matching
bioname_first_last <- function(bioname) {
  b <- bioname; b[is.na(b)] <- ""
  parts <- str_split_fixed(b, ",", 2)
  last  <- str_trim(parts[,1]); first <- str_trim(parts[,2])
  has_comma <- str_detect(b, ",")
  out <- ifelse(has_comma, paste(first, last), b)
  str_squish(out)
}

# Builds the “formal_key” used for HS rows by converting HS bioname into a CES-style name
hs_formal_key <- function(bioname_string) to_ascii_lower(bioname_first_last(bioname_string))
make_ces_key  <- function(name) { name %>% {.[is.na(.)] <- "" ; .} %>% to_ascii_lower() }

# HS stores year of birth in "born" Convert to member age in 2024.
age_from_year_2024 <- function(born_year) {
  by <- suppressWarnings(as.numeric(born_year))
  ifelse(is.finite(by), 2024 - by, NA_real_)
}


# This creates one standardized HS table with:
# "formal_key"
# "age_2024": age computed from HS "born"
# "nominate_dim1": DW-NOMINATE score 
# "party_code": HS party code/party

hs0 <- HS118_members %>%
  mutate(
    chamber    = case_when(
      str_detect(chamber, regex("senate", TRUE)) ~ "Senate",
      str_detect(chamber, regex("house",  TRUE)) ~ "House",
      TRUE ~ chamber
    ),
    age_2024   = age_from_year_2024(born),
    bioname_fl = bioname_first_last(bioname),
    formal_key = to_ascii_lower(bioname_fl)
  ) %>%
  select(bioname, bioname_fl, formal_key, chamber, age_2024, nominate_dim1, party_code)

# Split HS into chamber specific tables to avoid cross chamber matches 

house_formal <- hs0 %>% filter(chamber == "House")  %>%
  select(formal_key, bioname, age_2024, nominate_dim1, party_code)
sen_formal   <- hs0 %>% filter(chamber == "Senate") %>%
  select(formal_key, bioname, age_2024, nominate_dim1, party_code)

# catch cases where CES uses a nickname and HS data uses a formal name 
# accents, suffixes, etc 
# Each row maps a CES string exactly as it appears in the CES file to the HS key.
manual_house_keys <- tibble::tribble(
  ~ces_name,                ~formal_key_override,
  "Matt Rosendale",         hs_formal_key("ROSENDALE, Matthew M., Sr."),
  "Gerry Connolly",         hs_formal_key("CONNOLLY, Gerald E. (Gerry)"),
  "Hal Rogers",             hs_formal_key("ROGERS, Harold Dallas (Hal)"),
  "Linda Sanchez",          hs_formal_key("SÁNCHEZ, Linda T."),
  "Bob Latta",              hs_formal_key("LATTA, Robert E."),
  "Raja Krishnamoorthi",    hs_formal_key("KRISHNAMOORTHI, S. Raja"),
  "Joe Wilson",             hs_formal_key("WILSON, Addison Graves (Joe)"),
  "Andy Barr",              hs_formal_key("BARR, Garland H. (Andy) IV"),
  "Morgan Griffith",        hs_formal_key("GRIFFITH, H. Morgan"),
  "Jimmy Panetta",          hs_formal_key("PANETTA, James Varni"),
  "Nydia Velazquez",        hs_formal_key("VELÁZQUEZ, Nydia M."),
  "Greg Steube",            hs_formal_key("STEUBE, William"),
  "Marcy Kaptur",           hs_formal_key("KAPTUR, Marcia Carolyn (Marcy)"),
  "Anna Paulina Luna",      hs_formal_key("LUNA, Anna"),
  "Dusty Johnson",          hs_formal_key("JOHNSON, Dustin"),
  "Sam Graves",             hs_formal_key("GRAVES, Samuel"),
  "Dutch Ruppersberger",    hs_formal_key("RUPPERSBERGER, C. A. (Dutch)"),
  "Pat Ryan",               hs_formal_key("RYAN, Patrick"),
  "Mike Thompson",          hs_formal_key("THOMPSON, Michael"),
  "Chuy Garcia",            hs_formal_key("GARCÍA, Jesús"),
  "Chip Roy",               hs_formal_key("ROY, Charles"),
  "Annie Kuster",           hs_formal_key("KUSTER, Ann McLane"),
  "Ro Khanna",              hs_formal_key("KHANNA, Rohit"),
  "Tom Suozzi",             hs_formal_key("SUOZZI, Thomas"),
  "Jack Bergman",           hs_formal_key("BERGMAN, John"),
  "Scott Franklin",         hs_formal_key("FRANKLIN, C. Scott"),
  "Gabe Vasquez",           hs_formal_key("VASQUEZ, Gabriel"),
  "Tim Kennedy",            hs_formal_key("KENNEDY, Timothy M."),
  "Tom Emmer",              hs_formal_key("EMMER, Thomas Earl II"),
  "Greg Pence",             hs_formal_key("PENCE, Gregory"),
  "Don Beyer",              hs_formal_key("BEYER, Donald Sternoff Jr."),
  "Chrissy Houlahan",       hs_formal_key("HOULAHAN, Christina"),
  "Raul Grijalva",          hs_formal_key("GRIJALVA, Raúl M."),
  "Mike Simpson",           hs_formal_key("SIMPSON, Michael K."),
  "Tom Tiffany",            hs_formal_key("TIFFANY, Thomas P."),
  "Angie Craig",            hs_formal_key("CRAIG, Angela"),
  "Dina Titus",             hs_formal_key("TITUS, Alice (Dina)"),
  "Pete Stauber",           hs_formal_key("STAUBER, Peter"),
  "Bobby Scott",            hs_formal_key("SCOTT, Robert C."),
  "Russ Fulcher",           hs_formal_key("FULCHER, Russell"),
  "Jim McGovern",           hs_formal_key("McGOVERN, James P."),
  "Rob Wittman",            hs_formal_key("WITTMAN, Robert J."),
  "Jan Schakowsky",         hs_formal_key("SCHAKOWSKY, Janice D."),
  "Jen Kiggans",            hs_formal_key("KIGGANS, Jennifer"),
  "Matt Gaetz",             hs_formal_key("GAETZ, Matthew L. II"),
  "Gwen Moore",             hs_formal_key("MOORE, Gwendolynne S. (Gwen)"),
  "Rick Larsen",            hs_formal_key("LARSEN, Richard Ray (Rick)"),
  "Jerry Nadler",           hs_formal_key("NADLER, Jerrold Lewis"),
  "Don Bacon",              hs_formal_key("BACON, Donald J."),
  "Jeff Van Drew",          hs_formal_key("VAN DREW, Jefferson"),
  "Joe Neguse",             hs_formal_key("NEGUSE, Joseph"),
  "Andy Biggs",             hs_formal_key("BIGGS, Andrew S."),
  "Greg Murphy",            hs_formal_key("MURPHY, Gregory Francis"),
  "Ben Cline",              hs_formal_key("CLINE, Benjamin"),
  "Rob Menendez",           hs_formal_key("MENENDEZ, Robert"),
  "Vern Buchanan",          hs_formal_key("BUCHANAN, Vernon G."),
  "Mike Turner",            hs_formal_key("TURNER, Michael R."),
  "Lou Correa",             hs_formal_key("CORREA, Jose Luis"),
  "Andre Carson",           hs_formal_key("CARSON, André"),
  "Jim Himes",              hs_formal_key("HIMES, James A."),
  "Marc Molinaro",          hs_formal_key("MOLINARO, Marcus"),
  "Nanette Barragan",       hs_formal_key("BARRAGÁN, Nanette Diaz"),
  "Mike Lawler",            hs_formal_key("LAWLER, Michael"),
  "Dan Newhouse",           hs_formal_key("NEWHOUSE, Daniel Milton"),
  "Tim Burchett",           hs_formal_key("BURCHETT, Timothy"),
  "Nick LaLota",            hs_formal_key("LALOTA, Nicholas"),
  "Dan Goldman",            hs_formal_key("GOLDMAN, Daniel"),
  "Lizzie Fletcher",        hs_formal_key("FLETCHER, Elizabeth"),
  "Tony Cardenas",          hs_formal_key("CÁRDENAS, Tony"),
  "Bill Keating",           hs_formal_key("KEATING, William R."),
  "Jim Banks",              hs_formal_key("BANKS, James E."),
  "Drew Ferguson",          hs_formal_key("FERGUSON, Anderson Drew IV"),
  "Chris Smith",            hs_formal_key("SMITH, Christopher Henry"),
  "Thomas Kean Jr.",        hs_formal_key("KEAN, Thomas"),
  "Jim Baird",              hs_formal_key("BAIRD, James"),
  "Jim Clyburn",            hs_formal_key("CLYBURN, James Enos"),
  "Dan Crenshaw",           hs_formal_key("CRENSHAW, Daniel"),
  "Pete Aguilar",           hs_formal_key("AGUILAR, Peter Rey"),
  "Steve Cohen",            hs_formal_key("COHEN, Stephen")
)

# Additional manual cases that needed to be fixed
manual_house_keys <- bind_rows(
  manual_house_keys,
  tibble::tribble(
    ~ces_name,                 ~formal_key_override,
    "Brendan Boyle",           hs_formal_key("BOYLE, Brendan Francis"),
    "Lloyd Smucker",           hs_formal_key("SMUCKER, Lloyd K."),
    "Rosa DeLauro",            hs_formal_key("DeLAURO, Rosa L."),
    "Gregory Meeks",           hs_formal_key("MEEKS, Gregory W."),
    "Richard Neal",            hs_formal_key("NEAL, Richard Edmund"),
    "Bruce Westerman",         hs_formal_key("WESTERMAN, Bruce Eugene"),
    "Lisa McClain",            hs_formal_key("MCCLAIN, Lisa C."),
    "Mark Amodei",             hs_formal_key("AMODEI, Mark E."),
    "Troy Nehls",              hs_formal_key("NEHLS, Troy E."),
    "Michael Rulli",           hs_formal_key("RULLI, Michael A."),
    "Stephanie Bice",          hs_formal_key("BICE, Stephanie I."),
    "Melanie Stansbury",       hs_formal_key("STANSBURY, Melanie Ann"),
    "Virginia Foxx",           hs_formal_key("FOXX, Virginia Ann"),
    "Lloyd Doggett",           hs_formal_key("DOGGETT, Lloyd Alton, II"),
    "John Curtis",             hs_formal_key("CURTIS, John R."),
    "Yvette Clarke",           hs_formal_key("CLARKE, Yvette Diane"),
    "Jamie Raskin",            hs_formal_key("RASKIN, Jamie Ben"),
    "Sanford Bishop",          hs_formal_key("BISHOP, Sanford Dixon, Jr."),
    "Mike Rogers",             hs_formal_key("ROGERS, Mike Dennis"),
    "Emanuel Cleaver",         hs_formal_key("CLEAVER, Emanuel, II"),
    "Mary Peltola",            hs_formal_key("PELTOLA, Mary Sattler"),
    "Elise Stefanik",          hs_formal_key("STEFANIK, Elise M"),
    "Patrick McHenry",         hs_formal_key("McHENRY, Patrick T."),
    "Barry Loudermilk",        hs_formal_key("LOUDERMILK, Barry D."),
    "John Carter",             hs_formal_key("CARTER, John R."),
    "Alex Mooney",             hs_formal_key("MOONEY, Alex X."),
    "Andrew Garbarino",        hs_formal_key("GARBARINO, Andrew R."),
    "Brian Mast",              hs_formal_key("MAST, Brian Jeffery"),
    "Mark DeSaulnier",         hs_formal_key("DESAULNIER, Mark James"),
    "Frank Lucas",             hs_formal_key("LUCAS, Frank D."),
    "Mary Miller",             hs_formal_key("MILLER, Mary E."),
    "Steny Hoyer",             hs_formal_key("HOYER, Steny Hamilton"),
    "Josh Gottheimer",         hs_formal_key("GOTTHEIMER, Josh S."),
    "Robin Kelly",             hs_formal_key("KELLY, Robin L."),
    "Darren Soto",             hs_formal_key("SOTO, Darren Michael"),
    "Frank Pallone",           hs_formal_key("PALLONE, Frank, Jr."),
    "Adriano Espaillat",       hs_formal_key("ESPAILLAT, Adriano J."),
    "Vicente Gonzalez",        hs_formal_key("GONZALEZ, Vicente Jr."),
    "Jerry Carl",              hs_formal_key("CARL, Jerry L."),
    "Danny Davis",             hs_formal_key("DAVIS, Danny K."),
    "Neal Dunn",               hs_formal_key("DUNN, Neal Patrick"),
    "Kathy Manning",           hs_formal_key("MANNING, Kathy E."),
    "Jodey Arrington",         hs_formal_key("ARRINGTON, Jodey Cook"),
    "Rudy Yakym",              hs_formal_key("YAKYM, Rudy, III"),
    "Shontel Brown",           hs_formal_key("BROWN, Shontel  M."),
    "Rick Allen",              hs_formal_key("ALLEN, Rick W."),
    "Deborah Ross",            hs_formal_key("ROSS, Deborah K."),
    "Anna Eshoo",              hs_formal_key("ESHOO, Anna Georges"),
    "Andrew Clyde",            hs_formal_key("CLYDE, Andrew S."),
    "Joseph Morelle",          hs_formal_key("MORELLE, Joseph D."),
    "Brian Fitzpatrick",       hs_formal_key("FITZPATRICK, Brian K."),
    "John Rutherford",         hs_formal_key("RUTHERFORD, John Henry"),
    "Michael McCaul",          hs_formal_key("McCAUL, Michael T."),
    "Daniel Webster",          hs_formal_key("WEBSTER, Daniel A."),
    "Stephen Lynch",           hs_formal_key("LYNCH, Stephen F."),
    "Carlos Gimenez",          hs_formal_key("GIMENEZ, Carlos A."),
    "Katherine Clark",         hs_formal_key("CLARK, Katherine M."),
    "Blake Moore",             hs_formal_key("MOORE, Blake D."),
    "Suzan DelBene",           hs_formal_key("DelBENE, Suzan K."),
    "Grace Napolitano",        hs_formal_key("NAPOLITANO, Grace Flores"),
    "Norma Torres",            hs_formal_key("TORRES, Norma Judith"),
    "David Valadao",           hs_formal_key("VALADAO, David G."),
    "Gary Palmer",             hs_formal_key("PALMER, Gary James")
  )
)

manual_sen1_keys <- tibble::tribble(
  ~ces_name,               ~formal_key_override,
  "Bob Casey Jr.",         hs_formal_key("CASEY, Robert (Bob), Jr."),
  "Chuck Schumer",         hs_formal_key("SCHUMER, Charles Ellis (Chuck)"),
  "Alex Padilla",          hs_formal_key("PADILLA, Alejandro (Alex)"),
  "Debbie Stabenow",       hs_formal_key("STABENOW, Deborah Ann"),
  "Ron Wyden",             hs_formal_key("WYDEN, Ronald Lee"),
  "Dick Durbin",           hs_formal_key("DURBIN, Richard Joseph"),
  "Mitch McConnell",       hs_formal_key("McCONNELL, Addison Mitchell (Mitch)"),
  "Thom Tillis",           hs_formal_key("TILLIS, Thomas Roland (Thom)"),
  "Chuck Grassley",        hs_formal_key("GRASSLEY, Charles Ernest"),
  "Jon Ossoff",            hs_formal_key("OSSOFF, Thomas Jonathan (Jon)"),
  "Catherine Cortez Masto",hs_formal_key("CORTEZ MASTO, Catherine Marie"),
  "Bernie Sanders",        hs_formal_key("SANDERS, Bernard"),
  "Tommy Tuberville",      hs_formal_key("TUBERVILLE, Thomas Hawley (Tommy)"),
  "Josh Hawley",           hs_formal_key("HAWLEY, Joshua David"),
  "Ben Cardin",            hs_formal_key("CARDIN, Benjamin Louis"),
  "Deb Fischer",           hs_formal_key("FISCHER, Debra (Deb)"),
  "Mike Crapo",            hs_formal_key("CRAPO, Michael Dean"),
  "Tom Carper",            hs_formal_key("CARPER, Thomas Richard"),
  "Jack Reed",             hs_formal_key("REED, John F. (Jack)"),
  # NEW 9
  "Lindsey Graham",        hs_formal_key("GRAHAM, Lindsey O."),
  "Cory Booker",           hs_formal_key("BOOKER, Cory Anthony"),
  "Roger Wicker",          hs_formal_key("WICKER, Roger F."),
  "Michael Bennet",        hs_formal_key("BENNET, Michael F."),
  "Susan Collins",         hs_formal_key("COLLINS, Susan Margaret"),
  "Joe Manchin",           hs_formal_key("MANCHIN, Joe, III"),
  "Brian Schatz",          hs_formal_key("SCHATZ, Brian Emanuel"),
  "John Barrasso",         hs_formal_key("BARRASSO, John A.")
)

manual_sen2_keys <- tibble::tribble(
  ~ces_name,             ~formal_key_override,
  "Tim Kaine",           hs_formal_key("KAINE, Timothy Michael (Tim)"),
  "Ted Cruz",            hs_formal_key("CRUZ, Rafael Edward (Ted)"),
  "Bill Hagerty",        hs_formal_key("HAGERTY, William Francis (Bill)"),
  "Chris Murphy",        hs_formal_key("MURPHY, Christopher"),
  "Rick Scott",          hs_formal_key("SCOTT, Richard Lynn (Rick)"),
  "Ted Budd",            hs_formal_key("BUDD, Theodore Paul"),
  "JD Vance",            hs_formal_key("VANCE, James David"),
  "Jacky Rosen",         hs_formal_key("ROSEN, Jacklyn Sheryl"),
  "Ed Markey",           hs_formal_key("MARKEY, Edward John"),
  "Mike Braun",          hs_formal_key("BRAUN, Michael"),
  "Mike Rounds",         hs_formal_key("ROUNDS, Marion Michael (Mike)"),
  "Ben Ray Lujan",       hs_formal_key("LUJÁN, Ben Ray"),
  "Chris Van Hollen",    hs_formal_key("VAN HOLLEN, Christopher"),
  "Mitt Romney",         hs_formal_key("ROMNEY, Willard Mitt (Mitt)"),
  "Maggie Hassan",       hs_formal_key("HASSAN, Margaret (Maggie)"),
  "Pete Ricketts",       hs_formal_key("RICKETTS, John Peter (Pete)"),
  "Dan Sullivan",        hs_formal_key("SULLIVAN, Daniel Scott"),
  "Jim Risch",           hs_formal_key("RISCH, James"),
  "Chris Coons",         hs_formal_key("COONS, Christopher A."),
  # NEW 15
  "John Fetterman",      hs_formal_key("FETTERMAN, John Karl"),
  "Laphonza Butler",     hs_formal_key("BUTLER, Laphonza Romanique"),
  "Gary Peters",         hs_formal_key("PETERS, Gary C."),
  "George Helmy",        hs_formal_key("HELMY, George S."),
  "Roger Marshall",      hs_formal_key("MARSHALL, Roger Wayne"),
  "John Kennedy",        hs_formal_key("KENNEDY, John Neely"),
  "Raphael Warnock",     hs_formal_key("WARNOCK, Raphael Gamaliel"),
  "John Hickenlooper",   hs_formal_key("HICKENLOOPER, John Wright"),
  "Mark Kelly",          hs_formal_key("KELLY, Mark Edward"),
  "Katie Britt",         hs_formal_key("BRITT, Katie Elizabeth"),
  "Eric Schmitt",        hs_formal_key("SCHMITT, Eric Stephen"),
  "Maria Cantwell",      hs_formal_key("CANTWELL, Maria E."),
  "Angus King",          hs_formal_key("KING, Angus Stanley, Jr."),
  "Cynthia Lummis",      hs_formal_key("LUMMIS, Cynthia M.")
)

# For each respondent, build house_key, sen1_key, sen2_key 
# then left join the manual overrides
# choose the best key

ces_keys <- ces %>%
  mutate(
    .rowid    = row_number(),
    house_key = make_ces_key(CurrentHouseName),
    sen1_key  = make_ces_key(CurrentSen1Name),
    sen2_key  = make_ces_key(CurrentSen2Name)
  ) %>%
  left_join(manual_house_keys, by = c("CurrentHouseName" = "ces_name")) %>%
  rename(house_formal_override = formal_key_override) %>%
  left_join(manual_sen1_keys,  by = c("CurrentSen1Name"  = "ces_name")) %>%
  rename(sen1_formal_override  = formal_key_override) %>%
  left_join(manual_sen2_keys,  by = c("CurrentSen2Name"  = "ces_name")) %>%
  rename(sen2_formal_override  = formal_key_override) %>%
  mutate(
    house_key_use = coalesce(house_formal_override, house_key),
    sen1_key_use  = coalesce(sen1_formal_override,  sen1_key),
    sen2_key_use  = coalesce(sen2_formal_override,  sen2_key)
  )

# Joins (formal first) — KEEP partycode
ces_house <- ces_keys %>%
  left_join(house_formal, by = c("house_key_use" = "formal_key")) %>%
  rename(
    house_bioname          = bioname,
    house_member_age_2024  = age_2024,
    house_nominate_dim1    = nominate_dim1,
    house_partycode        = party_code
  )

ces_sen1 <- ces_house %>%
  left_join(sen_formal, by = c("sen1_key_use" = "formal_key")) %>%
  rename(
    sen1_bioname          = bioname,
    sen1_member_age_2024  = age_2024,
    sen1_nominate_dim1    = nominate_dim1,
    sen1_partycode        = party_code
  )

ces_enriched <- ces_sen1 %>%
  left_join(sen_formal, by = c("sen2_key_use" = "formal_key")) %>%
  rename(
    sen2_bioname          = bioname,
    sen2_member_age_2024  = age_2024,
    sen2_nominate_dim1    = nominate_dim1,
    sen2_partycode        = party_code
  ) %>%
  mutate(
    age_house   = house_member_age_2024,
    age_senate1 = sen1_member_age_2024,
    age_senate2 = sen2_member_age_2024
  )

# Check if any names end up unmatched
unmatched_house <- ces_enriched %>% filter(is.na(house_bioname)) %>% distinct(CurrentHouseName)
unmatched_sen1  <- ces_enriched %>% filter(is.na(sen1_bioname))  %>% distinct(CurrentSen1Name)
unmatched_sen2  <- ces_enriched %>% filter(is.na(sen2_bioname))  %>% distinct(CurrentSen2Name)


#### Data analysis & Regressions ####

# Recode CES approval so higher = more approval (4=Strong Approve … 1=Strong Disapprove)
ces_enriched <- ces_enriched %>%
  mutate(
    CC24_312g = case_when(CC24_312g == 1 ~ 4, CC24_312g == 2 ~ 3,
                          CC24_312g == 3 ~ 2, CC24_312g == 4 ~ 1, TRUE ~ NA_real_),
    CC24_312h = case_when(CC24_312h == 1 ~ 4, CC24_312h == 2 ~ 3,
                          CC24_312h == 3 ~ 2, CC24_312h == 4 ~ 1, TRUE ~ NA_real_),
    CC24_312i = case_when(CC24_312i == 1 ~ 4, CC24_312i == 2 ~ 3,
                          CC24_312i == 3 ~ 2, CC24_312i == 4 ~ 1, TRUE ~ NA_real_)
  )

# Recode Respondent demographics (age groups, party, ideology)
ces_enriched <- ces_enriched %>%             
  mutate(
    age = 2024 - birthyr,
    age_group = case_when(
      age >= 18 & age <= 29 ~ "18–29",
      age >= 30 & age <= 44 ~ "30–44",
      age >= 45 & age <= 64 ~ "45–64",
      age >= 65             ~ "65+",
      TRUE ~ NA_character_
    ),
    age_group = factor(age_group, levels = c("18–29", "30–44", "45–64", "65+"))
  ) %>%
  mutate(
    pid3 = case_when(                       # Party ID
      pid3 == 1 ~ "Democrat",
      pid3 == 2 ~ "Republican",
      pid3 == 3 ~ "Independent",
      TRUE ~ NA_character_
    ),
    pid3 = factor(pid3, levels = c("Democrat", "Independent", "Republican"))
  ) %>%
  mutate(
    ideo5 = case_when(                      # ideology
      ideo5 == 1 ~ "Very liberal",
      ideo5 == 2 ~ "Liberal",
      ideo5 == 3 ~ "Moderate",
      ideo5 == 4 ~ "Conservative",
      ideo5 == 5 ~ "Very conservative",
      ideo5 == 6 ~ "Not sure",
      TRUE ~ NA_character_
    ),
    ideo5 = factor(ideo5, levels = c("Very liberal", "Liberal", "Moderate",
                                     "Conservative", "Very conservative"))
  )


# Build long data 

# respondent-level other variables to keep 
keep_vars <- c("commonweight","commonpostweight","vvweight","vvweight_post",
               "educ","race","gender4","inputstate",
               "house_key_use","sen1_key_use","sen2_key_use")

ces_id <- ces_enriched %>% rowid_to_column("respondent_id")

# House (one row per respondent)
house_long <- ces_id %>%
  transmute(
    respondent_id,
    chamber         = factor("House", levels = c("House","Senate")),
    member_source   = "House",
    approval        = CC24_312g,
    member_age      = age_house,
    member_nominate = house_nominate_dim1,
    member_key      = house_key_use,   # person rated here
    member_partycode = house_partycode,  # << keep partycode
    age_group, ideo5, pid3,
    !!!syms(keep_vars)
  )

# Senate 1 (one row per respondent)
sen1_long <- ces_id %>%
  transmute(
    respondent_id,
    chamber         = factor("Senate", levels = c("House","Senate")),
    member_source   = "Senate1",
    approval        = CC24_312h,
    member_age      = sen1_member_age_2024,
    member_nominate = sen1_nominate_dim1,
    member_key      = sen1_key_use,
    member_partycode = sen1_partycode,    # << keep partycode
    age_group, ideo5, pid3,
    !!!syms(keep_vars)
  )

# Senate 2 (one row per respondent)
sen2_long <- ces_id %>%
  transmute(
    respondent_id,
    chamber         = factor("Senate", levels = c("House","Senate")),
    member_source   = "Senate2",
    approval        = CC24_312i,
    member_age      = sen2_member_age_2024,
    member_nominate = sen2_nominate_dim1,
    member_key      = sen2_key_use,
    member_partycode = sen2_partycode,    # << keep partycode
    age_group, ideo5, pid3,
    !!!syms(keep_vars)
  )

# Bind + clean
ces_all_long <- bind_rows(house_long, sen1_long, sen2_long) %>%
  filter(!is.na(approval), !is.na(member_age), !is.na(member_nominate), !is.na(member_key)) %>%
  mutate(
    office_age_cat =case_when(
      member_age < 40       ~ "Under 40",
      member_age >= 75      ~ "75+",
      is.finite(member_age) ~ "40–74",
      TRUE ~ NA_character_
    ),
    office_age_cat = factor(office_age_cat, levels = c("40–74","Under 40","75+"))
  )

# Get member_party from partycode 
ces_all_long <- ces_all_long %>%
  mutate(
    member_party = dplyr::case_when(
      member_partycode %in% c(100L, 9L) ~ "Democrat",   # include caucus/DFL/etc if present
      member_partycode %in% c(200L)    ~ "Republican",
      TRUE ~ "Other"
    )
  )


# House model regression
model_house <- lm(
  approval ~ office_age_cat + member_nominate + age_group + ideo5 + pid3 + member_party,
  data = subset(ces_all_long, chamber == "House")
)
summary(model_house)

# Among democratic house members only 
dems <- ces_all_long %>% filter(pid3 == "Democrat")
model_dems_house <- lm(
  approval ~ office_age_cat + member_nominate + age_group + ideo5 + member_party,
  data = dems %>% filter(chamber == "House")
)
summary(model_dems_house)


# Among house Republicans 

reps <- ces_all_long %>% filter(pid3 == "Republican")
model_reps_house <- lm(
  approval ~ office_age_cat + member_nominate + age_group + ideo5 + member_party,
  data = reps %>% filter(chamber == "House")
)

summary(model_reps_house)


#### Figures #### 


#### Fig 1 ####
# Own-party, House only - plotting average approval of OWN-PARTY congress member
# with 10 year age bins 
house_own <- ces_all_long %>%
  mutate(
    pid3_chr         = as.character(pid3),         # voter party
    member_party_chr = as.character(member_party)  # member party
  ) %>%
  filter(
    chamber == "House",
    pid3_chr %in% c("Democrat", "Republican"),
    pid3_chr == member_party_chr,     # own-party only
    !is.na(member_age),
    !is.na(approval),
    # drop Maxwell Frost / any super-young Dem House member
    !(member_party_chr == "Democrat" & member_age < 30)
  )

# Define 10-year bins and age breaks
age_breaks  <- seq(30, 90, by = 10)
age_labels  <- (head(age_breaks, -1) + tail(age_breaks, -1)) / 2  # midpoints

age_party_means <- house_own %>%
  mutate(
    age_mid = cut(
      member_age,
      breaks         = age_breaks,
      include.lowest = TRUE,
      right          = FALSE,
      labels         = age_labels   # e.g. 35, 45, 55, 65, 75, 85
    ),
    age_mid   = as.numeric(as.character(age_mid)),
    pid3_chr  = factor(pid3_chr, levels = c("Democrat", "Republican"))
  ) %>%
  group_by(pid3_chr, age_mid) %>%
  summarise(
    mean_approval = mean(approval, na.rm = TRUE),
    .groups = "drop"
  )

# Plot with shared midpoints - for vis purposes, each bin represented by its midpoint
p <- ggplot(age_party_means,
            aes(x = age_mid, y = mean_approval,
                color = pid3_chr, group = pid3_chr)) +
  geom_point(size = 3) +
  geom_line(size = 1) +
  scale_color_manual(
    name   = "Voter Party",
    values = c("Democrat" = "#3182bd", "Republican" = "#de2d26")
  ) +
  scale_x_continuous(
    breaks = age_labels,
    name   = "Age of House member"
  ) +
  labs(
    title    = "Democrats reward the very youngest house members,\nand punish the very oldest",
    y        = "Average approval of own-party\ncongress member (1–4)",
    caption  = "CES 2024, graph by Zoe Kava"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    panel.grid.major.x = element_blank(),
    plot.title = element_text(face = "bold")
  )

print(p)

# Save 
ggsave(
  filename = "house_ownparty_age_midpoints.png",
  plot     = p,
  width    = 8,
  height   = 6,
  dpi      = 600
)

#### Fig 2 ####

# Coefficient plot shows that Democrats give lower approval ratings to Tepublican, conservatve (DW Nom), and older representatives 

# Democratic respondents only, House members only
model_dems_house <- lm(
  approval ~ office_age_cat + member_nominate + age_group + ideo5 + member_party,
  data = dems %>% filter(chamber == "House")
)

# Tidy output
coef_df <- broom::tidy(model_dems_house, conf.int = TRUE)

# add clean labels for graph and order coefficients
  filter(term %in% c(
    "office_age_catUnder 40",   
    "office_age_cat75+",
    "member_partyRepublican",
    "member_nominate"
  )) %>%
  mutate(
    label = case_when(
      term %in% c("office_age_catUnder 40") ~ "Member 40 and under",
      term == "office_age_cat75+"      ~ "Member age 75+",
      term == "member_partyRepublican" ~ "Member is Republican",
      term == "member_nominate"        ~ "More conservative member",
      TRUE ~ term
    )
  ) %>%
  arrange(estimate) %>%                           # sort from negative → positive
  mutate(label = factor(label, levels = label))   # preserve that order on y-axis

library(ggplot2)

# Plot
p <- ggplot(coef_clean,
            aes(x = estimate, y = label)) +
  geom_point(color = "#3182bd", size = 3) +
  geom_errorbarh(aes(xmin = conf.low, xmax = conf.high),
                 height = 0.2, color = "#3182bd") +
  geom_vline(xintercept = 0, linetype = "dashed") +
  labs(
    title    = "Democrats give lower approval ratings to Republican, \nconservative, and older representatives",
    subtitle = "Democratic respondents evaluating their own representative",
    x        = "Marginal effect on job approval (1–4 scale)",
    y        = NULL,
    caption  = "2024 CES, graph by Zoe Kava"
  ) +
  theme_minimal(base_size = 13) +
  theme(
    panel.grid.major.y = element_blank(),
    plot.title = element_text(face = "bold")
  )

#  Save 
ggsave(
  filename = "dems_rep_approval_coef.png",
  plot     = p,
  width    = 8,
  height   = 5,
  dpi      = 600
)






























