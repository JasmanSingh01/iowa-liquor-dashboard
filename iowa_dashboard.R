#Loading Libraries
library(tidyverse)
library(sf)
library(readxl)
library(httr2)
library(tigris)
library(jsonlite)
library(shiny)
library(bslib)
library(echarts4r)
library(leaflet)
library(reactable)

#How to run: the first time, run the whole file top to bottom (downloads take ~15 minutes).
#After that the data is saved in data/, so only run the "#Shiny App" part at the bottom.

options(timeout = 3600)                      # big files need more than the default 60 seconds
dir.create("data", showWarnings = FALSE)

#Each source is downloaded once and saved as .rds; later runs read the .rds and skip the download.
#To get fresh data for a source, delete its .rds file in data/.


#Iowa Stores
if (!file.exists("data/iowa_stores.rds")) {
  download.file("https://idh-be.iowa.gov/api/v1/datasets/1028/rows.csv", "data/iowa_stores.zip", mode = "wb")
  unzip("data/iowa_stores.zip", exdir = "data/iowa_stores")
  saveRDS(read_csv(list.files("data/iowa_stores", full.names = TRUE), col_types = cols(.default = "c")), "data/iowa_stores.rds")
}
iowa_stores <- readRDS("data/iowa_stores.rds")


#Store Type: from the store's current name in the store list (the part before " / city").
#Rules are checked top to bottom; the first match wins.
store_types <- iowa_stores |>
               transmute(store_number = str_remove(str_squish(store), "^0+"),
                         store_name   = str_squish(toupper(name)),
                         store_status = if_else(store_status == "A", "Active", "Inactive"),
                         name_only    = str_remove(store_name, " / .*")) |>
               mutate(store_type = case_when(
                 str_detect(name_only, "HY-VEE.*(GAS|FAST|C-STORE|C STORE)")                        ~ "Convenience / Gas",
                 str_detect(name_only, "HY-VEE.*WINE")                                             ~ "Liquor / Tobacco",
                 str_detect(name_only, "HY-VEE")                                                   ~ "Grocery",
                 str_detect(name_only, "WAL-MART|WALMART|TARGET|SAM'S CLUB|COSTCO")                ~ "Mass / Club",
                 str_detect(name_only, "WALGREENS|CVS|OSCO|PHARMACY|DRUG")                         ~ "Pharmacy",
                 str_detect(name_only, "LIQUOR|SPIRITS|WINE|BOTTLE|BEER|CELLAR|TOBACCO|SMOK|VAPE|CIGAR|DISTILL") ~ "Liquor / Tobacco",
                 str_detect(name_only, "CASEY|KWIK|MAVERIK|KUM & GO|YESWAY|CIRCLE K|PUMP & PANTRY|SPEEDWAY|BUCKY|PILOT|LOVE'S|QUIKTRIP|^BREW |\\bBP\\b|B P |SINCLAIR|CONOCO|SHELL|CENEX|PHILLIPS 66|MOBIL") ~ "Convenience / Gas",
                 str_detect(name_only, "FAREWAY|SUPER VALU|PRICE CHOPPER|DAHL|FRESH THYME|WHOLE FOODS|TRADER JOE|ALDI|SCHNUCK|HARTIG|NEW PIONEER|GROCERY|FOOD|SUPERMARKET|MARKET") ~ "Grocery",
                 str_detect(name_only, "GAS|FUEL|OIL|PUMP|PANTRY|C-STORE|C STORE|CONVENIENCE|CORNER STORE|QUIK|QUICK|STOP|MART|EXPRESS|XPRESS|TRAVEL") ~ "Convenience / Gas",
                 TRUE                                                                              ~ "Other / Independent")) |>
               select(-name_only)

saveRDS(store_types, "data/store_types.rds")


#County Type: USDA 2023 Rural-Urban Continuum Codes (1-3 Metro, 4-7 Small town, 8-9 Rural)
#Chosen over the OMB metro / micro list: RUCC also counts rural counties next to a metro area as "Small town",
#and in a test the regression explained more of the county differences with it (R-squared 0.32 vs 0.23 with OMB).
if (!file.exists("data/rucc_2023.xlsx")) {
  download.file("https://www.ers.usda.gov/media/5767/2023-rural-urban-continuum-codes.xlsx", "data/rucc_2023.xlsx", mode = "wb")
}

county_types <- read_excel("data/rucc_2023.xlsx") |>
                filter(State == "IA") |>
                transmute(county_fips = FIPS,
                          county      = str_remove(County_Name, " County$"),
                          rucc        = as.integer(RUCC_2023),
                          county_type = case_when(rucc <= 3 ~ "Metro",
                                                  rucc <= 7 ~ "Small town",
                                                  TRUE      ~ "Rural"))

saveRDS(county_types, "data/county_types.rds")


#Iowa Sales: the slow part (download, read, group, vendor, price tier) runs only when data/iowa_sales_grouped.rds is missing.
#Delete that file after changing the store type or price tier rules.
if (!file.exists("data/iowa_sales_grouped.rds")) {
  #Iowa Liquor Sales 2023-2026
  sales_ids  <- c("2023" = 1260, "2024" = 1261, "2025" = 1262, "2026" = 1263)
  sales_list <- list()

  for (yr in names(sales_ids)) {
    # The 2025 CSV download is cut off by the server on 9 Dec, so 2025 is read from the JSON download (complete)
    format   <- if (yr == "2025") "json" else "csv"
    url      <- paste0("https://idh-be.iowa.gov/api/v1/datasets/", sales_ids[yr], "/rows.", format)
    zip_file <- paste0("data/iowa_sales_", yr, "_", format, ".zip")
    folder   <- paste0("data/iowa_sales_", yr, "_", format)

    if (!file.exists(zip_file)) download.file(url, zip_file, mode = "wb")
    unzip(zip_file, exdir = folder)
    files <- list.files(folder, full.names = TRUE)

    if (format == "csv") sales_list[[yr]] <- read_csv(files, col_types = cols(.default = "c"))

    # JSON is read 50,000 rows at a time (reading it in one go needs too much memory).
    # The JSON download repeats some Oct-Dec rows, so exact repeats are removed.
    if (format == "json") {
      pages <- list()
      for (f in files) {
        stream_in(file(f), pagesize = 50000, verbose = FALSE,
                  handler = \(page) pages[[length(pages) + 1]] <<- mutate(page, across(everything(), as.character)))
      }
      sales_list[[yr]] <- bind_rows(pages) |> distinct()
      rm(pages)
    }
  }

  iowa_sales <- bind_rows(sales_list, .id = "file_year")
  rm(sales_list)                                # free memory: the years are now in iowa_sales
  saveRDS(iowa_sales, "data/iowa_sales.rds")


  #Iowa Sales: proper column names and formats, then grouped without Invoice ID
  #(one row per date, store and item; sales added up). Done one year at a time so it fits in memory.
  grouped_list <- list()

  for (yr in names(sales_ids)) {
    grouped_list[[yr]] <- iowa_sales |>
                          filter(file_year == yr) |>
                          select(-file_year) |>
                          rename(order_date       = ordered_on,
                                 store_number     = store_no,
                                 store_zip        = store_zip_code,
                                 county_fips      = county_fips_code,
                                 item_number      = item_no,
                                 item_description = im_desc,
                                 bottles_sold     = sales_bottles,
                                 sale_dollars     = sales_dollars,
                                 volume_liters    = sales_liters,
                                 volume_gallons   = sales_gallons) |>
                          mutate(across(where(is.character), str_squish),                                  # remove extra spaces
                                 across(c(store_number, vendor_number, item_number), \(x) str_remove(x, "^0+")),   # "010361" -> "10361"
                                 order_date = as.Date(order_date),
                                 across(c(pack, bottle_volume_ml, state_bottle_cost, state_bottle_retail,
                                          bottles_sold, sale_dollars, volume_liters, volume_gallons), as.numeric)) |>
                          group_by(across(-c(invoice_id, bottles_sold, sale_dollars, volume_liters, volume_gallons))) |>
                          summarise(across(c(bottles_sold, sale_dollars, volume_liters, volume_gallons), sum),
                                    .groups = "drop")
  }

  iowa_sales_grouped <- bind_rows(grouped_list)
  rm(grouped_list)


  #Vendor in Scope: the 8 big vendors by their names in the data, everyone else is "All Others"
  vendors_in_scope <- c("DIAGEO AMERICAS"                         = "Diageo Americas",
                        "SAZERAC COMPANY INC"                     = "Sazerac Company",
                        "FIFTH GENERATION INC"                    = "Fifth Generation (Tito's)",
                        "FIFTH GENERATION DISTILLED SPIRITS, INC." = "Fifth Generation (Tito's)",
                        "JIM BEAM BRANDS"                         = "Beam Suntory",
                        "HEAVEN HILL BRANDS"                      = "Heaven Hill",
                        "PERNOD RICARD USA"                       = "Pernod Ricard USA",
                        "BROWN FORMAN CORP."                      = "Brown-Forman",
                        "BACARDI USA INC"                         = "Bacardi USA")

  iowa_sales_grouped <- iowa_sales_grouped |>
                        mutate(vendor_in_scope = coalesce(vendors_in_scope[vendor_name], "All Others"))


  #Price Tier: one tier per product (item description), set by its price for a 750ml bottle.
  #750ml price -> if no 750ml, the 375ml price x 2 -> if neither, its best-selling size scaled to 750ml.
  #The tier then applies to every size of that product (50ml, 1L, 1.75L ...).
  size_price <- iowa_sales_grouped |>
                filter(bottles_sold > 0, sale_dollars > 0) |>                  # leave out returns
                group_by(item_description, bottle_volume_ml) |>
                summarise(price   = sum(sale_dollars) / sum(bottles_sold),     # average price per bottle
                          dollars = sum(sale_dollars),
                          .groups = "drop")

  product_tier <- size_price |>
                  group_by(item_description) |>
                  summarise(price_source = case_when(any(bottle_volume_ml == 750) ~ "750ml",
                                                     any(bottle_volume_ml == 375) ~ "375ml x 2",
                                                     TRUE                         ~ "other size"),
                            price_750    = case_when(any(bottle_volume_ml == 750) ~ price[bottle_volume_ml == 750][1],
                                                     any(bottle_volume_ml == 375) ~ 2 * price[bottle_volume_ml == 375][1],
                                                     TRUE                         ~ 750 * price[which.max(dollars)] / bottle_volume_ml[which.max(dollars)]),
                            .groups = "drop") |>
                  mutate(price_tier = cut(price_750,
                                          breaks = c(0, 12, 18, 30, Inf),
                                          labels = c("Value", "Standard", "Premium", "Super Premium"),
                                          right  = FALSE))                       # $12.00 is Standard, not Value

  saveRDS(product_tier, "data/product_tier.rds")

  iowa_sales_grouped <- iowa_sales_grouped |>
                        left_join(product_tier |> select(item_description, price_tier), by = "item_description") |>
                        left_join(store_types |> select(store_number, store_type), by = "store_number") |>
                        left_join(county_types |> select(county_fips, county_type), by = "county_fips")

  saveRDS(iowa_sales_grouped, "data/iowa_sales_grouped.rds")
}


#Census ACS 5-year 2020-2024 (B01001 age, B19013 income)
if (!file.exists("data/acs_zip.rds")) {
  acs_tables <- c("b01001", "b19013")
  acs_list   <- list()

  for (t in acs_tables) {
    url  <- paste0("https://www2.census.gov/programs-surveys/acs/summary_file/2024/table-based-SF/data/5YRData/acsdt5y2024-", t, ".dat")
    file <- paste0("data/acs_", t, ".dat")

    if (!file.exists(file)) download.file(url, file, mode = "wb")

    acs_list[[t]] <- read_delim(file, delim = "|", col_types = cols(GEO_ID = "c", .default = "d")) |>
                     filter(str_detect(GEO_ID, "^860Z200US5[0-2]"))      # Iowa ZIP areas only (50xxx-52xxx)
  }

  acs_zip <- acs_list |> reduce(left_join, by = "GEO_ID")
  saveRDS(acs_zip, "data/acs_zip.rds")
}


#Iowa County and ZIP Shapes (Census TIGER)
if (!file.exists("data/ia_counties.rds")) saveRDS(counties(state = "IA", cb = TRUE, year = 2023), "data/ia_counties.rds")
ia_counties <- readRDS("data/ia_counties.rds")

if (!file.exists("data/ia_zcta.rds")) saveRDS(zctas(cb = TRUE, year = 2020, starts_with = c("50", "51", "52")), "data/ia_zcta.rds")


#County Unemployment (BLS API)
#With a key (put BLS_KEY=yourkey in your .Renviron file, never in this script): API v2, 50 counties per request.
#Without a key: API v1, 25 counties per request (4 requests for Iowa, well under its 25-a-day limit).
#A wrong or expired key makes BLS answer "invalid key", so the script then switches to v1 by itself.
bls_key <- Sys.getenv("BLS_KEY")
if (!file.exists("data/unemp.rds")) {
  series_ids  <- paste0("LAUCN", ia_counties$GEOID, "0000000003")      # 03 = unemployment rate

  bls_get <- function(ids, version) {                                  # one request to the BLS API
    body <- list(seriesid = ids, startyear = "2023", endyear = "2026")
    if (version == "v2") body$registrationkey <- bls_key
    request(paste0("https://api.bls.gov/publicAPI/", version, "/timeseries/data/")) |>
      req_body_json(body) |>
      req_perform() |>
      resp_body_json(simplifyVector = TRUE)
  }

  version <- if (bls_key != "") "v2" else "v1"
  if (version == "v2" && bls_get(series_ids[1], "v2")$status != "REQUEST_SUCCEEDED") {
    message("BLS key not accepted, so the keyless API (v1) is used instead")
    version <- "v1"
  }
  groups      <- split(series_ids, ceiling(seq_along(series_ids) / if (version == "v2") 50 else 25))
  unemp_list  <- list()

  for (i in seq_along(groups)) {
    answer <- bls_get(groups[[i]], version)

    # BLS answers "REQUEST_NOT_PROCESSED" (no data) when the daily limit is used up
    if (answer$status != "REQUEST_SUCCEEDED") stop("BLS API: ", paste(unlist(answer$message), collapse = " "))

    unemp_list[[i]] <- answer$Results$series |> unnest(data)
  }

  unemp <- bind_rows(unemp_list)
  saveRDS(unemp, "data/unemp.rds")
}


#US Holidays 2023-2026: federal holidays (public API) + drinking occasions (date rules)
if (!file.exists("data/us_holidays.rds")) {
  holiday_years <- 2023:2026
  federal_list  <- list()

  for (yr in holiday_years) {
    federal_list[[as.character(yr)]] <- fromJSON(paste0("https://date.nager.at/api/v3/PublicHolidays/", yr, "/US")) |>
                                        as_tibble() |>
                                        filter(global) |>                                  # nationwide holidays only
                                        transmute(date = as.Date(date), holiday = name, type = "Federal holiday")
  }

  federal_holidays <- bind_rows(federal_list) |>
                      mutate(holiday = recode(holiday, "Labour Day" = "Labor Day",
                                                       "Martin Luther King, Jr. Day" = "Martin Luther King Jr. Day",
                                                       "Juneteenth National Independence Day" = "Juneteenth"))

  # nth weekday of a month, e.g. the 2nd Sunday of February
  nth_sunday <- function(year, month, n) {
    first_day <- as.Date(paste(year, month, 1, sep = "-"))
    first_day + (7 - wday(first_day) + 1) %% 7 + 7 * (n - 1)
  }

  drinking_occasions <- tibble(year = holiday_years) |>
                        reframe(date    = c(nth_sunday(year, 2, 2), as.Date(paste0(year, "-03-17")), as.Date(paste0(year, "-05-05")),
                                            nth_sunday(year, 5, 2), nth_sunday(year, 6, 3), as.Date(paste0(year, "-10-31")),
                                            as.Date(paste0(year, "-12-24")), as.Date(paste0(year, "-12-31"))),
                                holiday = c("Super Bowl Sunday", "St. Patrick's Day", "Cinco de Mayo", "Mother's Day",
                                            "Father's Day", "Halloween", "Christmas Eve", "New Year's Eve"),
                                .by = year) |>
                        mutate(type = "Drinking occasion") |>
                        select(-year)

  us_holidays <- bind_rows(federal_holidays, drinking_occasions) |>
                 mutate(year  = year(date),
                        month = month(date, label = TRUE, abbr = TRUE),
                        # shown on the chart as a labelled line; the rest only in the tooltip
                        show_on_chart = type == "Drinking occasion" |
                                        holiday %in% c("Memorial Day", "Independence Day", "Labor Day", "Thanksgiving Day", "Christmas Day")) |>
                 arrange(date)

  saveRDS(us_holidays, "data/us_holidays.rds")
}



#App Tables: small tables the Shiny app reads (data/app), built from the saved data above.
#The app never loads the 9.9M-row sales file, so it starts fast.
dir.create("data/app", recursive = TRUE, showWarnings = FALSE)

sales        <- readRDS("data/iowa_sales_grouped.rds")
county_types <- readRDS("data/county_types.rds")
store_types  <- readRDS("data/store_types.rds")
acs_zip      <- readRDS("data/acs_zip.rds")
unemp        <- readRDS("data/unemp.rds")
ia_zcta      <- readRDS("data/ia_zcta.rds")
ia_counties  <- readRDS("data/ia_counties.rds")

end_date   <- max(sales$order_date)              # 30 Nov 2026
l12_start  <- end_date %m-% months(12) + 1       # 1 Dec 2025
ytd_start  <- floor_date(end_date, "year")       # 1 Jan 2026: this calendar year so far
prior_end  <- end_date %m-% years(1)             # 30 Nov 2025: same months last year
prior_start <- ytd_start %m-% years(1)


#Category Groups (user's rules, checked top to bottom)
sales <- sales |>
         mutate(category_group = case_when(
           str_detect(category_name, "WHISK|BOURBON|SCOTCH|RYE|CORN") ~ "Whiskey",
           str_detect(category_name, "VODKA")                         ~ "Vodka",
           str_detect(category_name, "RUM")                           ~ "Rum",
           str_detect(category_name, "TEQUILA|MEZCAL")                ~ "Tequila / Mezcal",
           str_detect(category_name, "GIN")                           ~ "Gin",
           str_detect(category_name, "BRAND|COGNAC")                  ~ "Brandy / Cognac",
           str_detect(category_name, "COCKTAIL|RTD|PREMIX")           ~ "Cocktails / RTD",
           str_detect(category_name, "LIQUEUR|CORDIAL|SCHNAPPS|CREAM|AMARETTO|TRIPLE SEC|ANISE") ~ "Liqueurs",
           TRUE                                                       ~ "Other Spirits"))

l12 <- sales |> filter(order_date >= l12_start)


#Monthly sales: month x county x category x company x price tier (market share, seasonality, unemployment pages)
monthly <- sales |>
           mutate(month = floor_date(order_date, "month")) |>
           group_by(month, county_fips, county_type, category_group, vendor_in_scope, price_tier) |>
           summarise(dollars = sum(sale_dollars),
                     litres  = sum(volume_liters),
                     bottles = sum(bottles_sold),
                     .groups = "drop")

saveRDS(monthly, "data/app/monthly.rds")


#Stores: where each store is (from its latest order), its type and its map point
#The store list holds the point as text, e.g. "POINT(-91.544 41.648)"
iowa_stores_xy <- readRDS("data/iowa_stores.rds") |>
                  transmute(store_number = str_remove(str_squish(store), "^0+"),
                            lng = as.numeric(str_match(store_address, "POINT\\((\\S+) ")[, 2]),
                            lat = as.numeric(str_match(store_address, " (\\S+)\\)")[, 2]))

store_info <- sales |>
              arrange(desc(order_date)) |>
              distinct(store_number, .keep_all = TRUE) |>
              transmute(store_number,
                        store_city = str_to_title(store_city),
                        store_zip  = str_sub(store_zip, 1, 5),
                        county_fips) |>
              left_join(county_types |> select(county_fips, county, county_type), by = "county_fips") |>
              left_join(store_types |> select(store_number, store_name, store_status, store_type), by = "store_number") |>
              left_join(iowa_stores_xy, by = "store_number")

saveRDS(store_info, "data/app/store_info.rds")


#Store x category x company: last-12-month sales, last order ever (stores missing your brands)
store_vendor <- sales |>
                filter(bottles_sold > 0) |>
                group_by(store_number, category_group, vendor_in_scope) |>
                summarise(last_order = max(order_date), .groups = "drop") |>
                left_join(l12 |>
                          group_by(store_number, category_group, vendor_in_scope) |>
                          summarise(dollars  = sum(sale_dollars),
                                    litres   = sum(volume_liters),
                                    .groups  = "drop"),
                          by = c("store_number", "category_group", "vendor_in_scope")) |>
                mutate(across(c(dollars, litres), \(x) replace_na(x, 0)))

saveRDS(store_vendor, "data/app/store_vendor.rds")


#Store x product: one row per product a store has bought (stores missing page lists products, one per row)
store_product <- sales |>
                 filter(bottles_sold > 0) |>
                 select(store_number, category_group, vendor_in_scope, item_description, order_date, sale_dollars, bottles_sold) |>
                 mutate(in_l12 = order_date >= l12_start) |>
                 group_by(store_number, category_group, vendor_in_scope, item_description) |>
                 summarise(dollars     = sum(sale_dollars * in_l12),       # last 12 months
                           bottles     = sum(bottles_sold * in_l12),
                           dollars_all = sum(sale_dollars),                # 2023-2026
                           last_order  = max(order_date),
                           .groups     = "drop")

#Delisted products: no store in Iowa has bought the product in the last 6 months (checked statewide, not per store)
delisted <- store_product |>
            group_by(item_description) |>
            summarise(last_order_iowa = max(last_order)) |>
            filter(last_order_iowa < end_date %m-% months(6))
store_product <- store_product |> filter(!item_description %in% delisted$item_description)

saveRDS(store_product, "data/app/store_product.rds")


#Census by ZIP: adults 21+, share aged 21-34, median household income
adult_cols <- sprintf("B01001_E%03d", c(9:25, 33:49))      # male and female age groups from 21 up
young_cols <- sprintf("B01001_E%03d", c(9:12, 33:36))      # 21-34

acs <- acs_zip |>
       transmute(zip         = str_sub(GEO_ID, -5),
                 population  = B01001_E001,
                 adults_21   = rowSums(pick(all_of(adult_cols))),
                 young_share = rowSums(pick(all_of(young_cols))) / adults_21,
                 income      = if_else(B19013_E001 < 0, NA, B19013_E001))   # -666666666 = no estimate

#ZIP -> county: the county that holds a point inside the ZIP area
zip_county <- ia_zcta |>
              st_transform(26915) |>
              transmute(zip = ZCTA5CE20) |>
              st_point_on_surface() |>
              st_join(ia_counties |> st_transform(26915) |> select(county_fips = GEOID)) |>
              st_drop_geometry()

#This calendar year so far (Jan-Nov 2026) and the same months last year
ytd   <- sales |> filter(order_date >= ytd_start)
prior <- sales |> filter(order_date >= prior_start, order_date <= prior_end)


#County census: adults 21+, share aged 21-34, income (adult-weighted average of the ZIP medians)
county_census <- acs |>
                 left_join(zip_county, by = "zip") |>
                 group_by(county_fips) |>
                 summarise(income      = weighted.mean(income, adults_21, na.rm = TRUE),
                           young_share = sum(young_share * adults_21, na.rm = TRUE) / sum(adults_21),
                           adults_21   = sum(adults_21))

#Border counties: people there can also shop in the next state
ia_shape <- ia_counties |> st_transform(26915)
border   <- ia_shape |>
            transmute(county_fips = GEOID,
                      border      = as.vector(st_intersects(geometry, st_boundary(st_union(ia_shape)), sparse = FALSE))) |>
            st_drop_geometry()

#County unemployment by month
unemp_month <- unemp |>
               filter(period != "M13") |>
               transmute(county_fips = str_sub(seriesID, 6, 10),
                         month       = as.Date(paste0(year, "-", str_sub(period, 2), "-01")),
                         unemp_rate  = as.numeric(value))      # "-" (not yet published) becomes NA

saveRDS(unemp_month, "data/app/unemp_month.rds")

#Litres per adult 21+ per county, Jan-Nov of each year (same months as 2026 so far)
county_year <- sales |>
               filter(month(order_date) <= month(end_date), !is.na(county_fips)) |>
               group_by(county_fips, year = year(order_date)) |>
               summarise(litres = sum(volume_liters), .groups = "drop") |>
               left_join(unemp_month |>
                         filter(month(month) <= month(end_date)) |>
                         group_by(county_fips, year = year(month)) |>
                         summarise(unemp_rate = mean(unemp_rate, na.rm = TRUE), .groups = "drop"),
                         by = c("county_fips", "year")) |>
               left_join(county_census, by = "county_fips") |>
               left_join(border, by = "county_fips") |>
               left_join(county_types |> select(county_fips, county, county_type), by = "county_fips") |>
               mutate(litres_per_adult = litres / adults_21)


#Regression: learn from 2023-2025 how much a county buys per adult, given its people and place.
#Counties, not ZIPs: people often shop outside their own ZIP but mostly inside their own county.
county_model <- lm(log(litres_per_adult) ~ log(income) + young_share + unemp_rate + county_type + border,
                   data = county_year |> filter(year <= 2025))

#Expected for 2026 so far. Scaled so Iowa's total expected = Iowa's actual total:
#"below expected" then means below other similar counties this year, not "the whole market fell".
counties <- county_year |>
            filter(year == year(end_date)) |>
            mutate(predicted       = exp(predict(county_model, newdata = pick(everything()))) * adults_21,
                   expected_litres = predicted * sum(litres) / sum(predicted),
                   pct_below       = 1 - litres / expected_litres) |>
            select(-predicted, -year)

#Back-test: train the same model on 2023-2024 only, predict 2025, compare with what counties really bought in 2025.
#Accuracy = 1 - (sum of |actual - expected|) / (total actual): 1 = perfect, 0.8 = off by 20% in total.
back_fit  <- lm(formula(county_model), data = county_year |> filter(year <= 2024))
back_2025 <- county_year |>
             filter(year == 2025) |>
             mutate(predicted = exp(predict(back_fit, newdata = pick(everything()))) * adults_21,
                    expected  = predicted * sum(litres) / sum(predicted))
back_test <- 1 - sum(abs(back_2025$litres - back_2025$expected)) / sum(back_2025$litres)
saveRDS(back_test, "data/app/back_test.rds")

saveRDS(counties, "data/app/counties.rds")
#The app only shows the model results, so only these are saved (the full lm object is 370 MB:
#it keeps a copy of the data it was fitted on). Predictions are already made above, so nothing is lost.
saveRDS(list(coef  = coef(county_model),
             r2    = summary(county_model)$r.squared,
             nobs  = nobs(county_model)),
        "data/app/model_info.rds")


#Stores: expected = county expected x the store's share of its county in Jan-Nov 2025.
#Stores new in 2026 have no 2025 share, so no expected.
store_base <- full_join(ytd   |> group_by(store_number) |> summarise(litres = sum(volume_liters), dollars = sum(sale_dollars)),
                        prior |> group_by(store_number) |> summarise(litres_last_year = sum(volume_liters)),
                        by = "store_number") |>
              mutate(across(c(litres, dollars, litres_last_year), \(x) replace_na(x, 0))) |>
              left_join(store_info |> select(store_number, county_fips, store_zip), by = "store_number") |>
              group_by(county_fips) |>
              mutate(county_share = litres_last_year / sum(litres_last_year)) |>
              ungroup() |>
              left_join(counties |> select(county_fips, county_expected = expected_litres), by = "county_fips") |>
              mutate(expected_litres = if_else(litres_last_year > 0, county_share * county_expected, NA))

saveRDS(store_base |> select(store_number, expected_litres), "data/app/store_expected.rds")

#Store x category x company, this year so far (the app's category and company filters)
store_ytd <- ytd |>
             group_by(store_number, category_group, vendor_in_scope) |>
             summarise(dollars = sum(sale_dollars), litres = sum(volume_liters), .groups = "drop")

saveRDS(store_ytd, "data/app/store_ytd.rds")


#ZIPs: actual and expected = the sum over their stores; people and county from the census
zip_sales <- store_base |>
             group_by(zip = store_zip) |>
             summarise(stores          = sum(litres > 0),
                       litres          = sum(litres),
                       dollars         = sum(dollars),
                       expected_litres = sum(expected_litres, na.rm = TRUE))

zips <- acs |>
        left_join(zip_county, by = "zip") |>
        left_join(county_types |> select(county_fips, county, county_type), by = "county_fips") |>
        left_join(zip_sales, by = "zip") |>
        mutate(across(c(stores, litres, dollars, expected_litres), \(x) replace_na(x, 0)),
               status = case_when(stores == 0 & adults_21 >= 500  ~ "No store",
                                  stores == 0 | expected_litres == 0 ~ "Too small to judge",
                                  litres < 0.7 * expected_litres  ~ "Under-served",
                                  litres > 1.3 * expected_litres  ~ "Above expected",
                                  TRUE                            ~ "As expected"))

saveRDS(zips, "data/app/zips.rds")


#Map shapes (simplified so the app draws them fast)
zip_shapes <- ia_zcta |>
              st_transform(26915) |>
              st_simplify(dTolerance = 150) |>
              st_transform(4326) |>
              transmute(zip = ZCTA5CE20)

saveRDS(zip_shapes, "data/app/zip_shapes.rds")

county_shapes <- ia_counties |>
                 st_transform(26915) |>
                 st_simplify(dTolerance = 300) |>
                 st_transform(4326) |>
                 transmute(county_fips = GEOID)

saveRDS(county_shapes, "data/app/county_shapes.rds")


#Holidays and the data dates
file.copy("data/us_holidays.rds", "data/app", overwrite = TRUE)
saveRDS(list(end_date = end_date, l12_start = l12_start, ytd_start = ytd_start), "data/app/meta.rds")


#Copy the app tables into deploy/data, so deploy/ (app.R + data) can be uploaded on its own
dir.create("deploy/data", recursive = TRUE, showWarnings = FALSE)
file.copy(list.files("data/app", full.names = TRUE), "deploy/data", overwrite = TRUE)


#Shiny App
#App data (the small tables built above)
monthly      <- readRDS("data/app/monthly.rds")
store_info   <- readRDS("data/app/store_info.rds")
store_vendor <- readRDS("data/app/store_vendor.rds")
store_ytd    <- readRDS("data/app/store_ytd.rds")
store_product <- readRDS("data/app/store_product.rds")
zips         <- readRDS("data/app/zips.rds")
model_info   <- readRDS("data/app/model_info.rds")      # coefficients, R-squared, number of county-years
back_test    <- readRDS("data/app/back_test.rds")
store_expected <- readRDS("data/app/store_expected.rds")
county_shapes  <- readRDS("data/app/county_shapes.rds")
zip_shapes   <- readRDS("data/app/zip_shapes.rds")

#Grey mask over everything outside Iowa (a box around the Midwest with Iowa cut out)
sf_use_s2(FALSE)
iowa_mask <- st_difference(st_as_sfc(st_bbox(c(xmin = -105, ymin = 33, xmax = -80, ymax = 52), crs = 4326)),
                           st_union(county_shapes))
sf_use_s2(TRUE)
unemp_month  <- readRDS("data/app/unemp_month.rds")
counties     <- readRDS("data/app/counties.rds")
us_holidays  <- readRDS("data/app/us_holidays.rds")
meta         <- readRDS("data/app/meta.rds")

end_date  <- meta$end_date
l12_start <- meta$l12_start
ytd_start <- meta$ytd_start

companies   <- c("Diageo Americas", "Sazerac Company", "Fifth Generation (Tito's)", "Beam Suntory", "Heaven Hill",
                 "Pernod Ricard USA", "Brown-Forman", "Bacardi USA")
categories  <- c("Whiskey", "Vodka", "Tequila / Mezcal", "Rum", "Liqueurs", "Gin", "Brandy / Cognac", "Cocktails / RTD", "Other Spirits")
tiers       <- c("Value", "Standard", "Premium", "Super Premium")
store_types <- sort(unique(na.omit(store_info$store_type)))

#Okabe-Ito colours, one fixed colour per company; All Others is grey
okabe          <- c("#0072B2", "#E69F00", "#009E73", "#CC79A7", "#56B4E9", "#D55E00", "#B8A200", "#000000")
company_colour <- c(setNames(okabe, companies), "All Others" = "#B0B0B0")
company_choices <- c(companies, "All Others")      # every company filter offers All Others too
accent         <- "#0072B2"

county_choices  <- c("All counties" = "All", setNames(counties$county_fips, counties$county)[order(counties$county)])
ctype_choices   <- c("All county types" = "All", "Metro", "Small town", "Rural")
measure_choices <- c("Sales ($)" = "dollars", "Volume (litres)" = "litres")

#Time periods: last 12 months, this year so far, and full calendar years
periods <- bind_rows(
  tibble(id = "l12", label = paste0("Last 12 months (", format(l12_start, "%b %Y"), " – ", format(end_date, "%b %Y"), ")"),
         start = l12_start, end = end_date),
  tibble(id = "ytd", label = paste0(year(end_date), " so far (Jan – ", format(end_date, "%b"), ")"),
         start = ytd_start, end = end_date),
  tibble(id = as.character(2025:2023), label = as.character(2025:2023),
         start = as.Date(paste0(2025:2023, "-01-01")), end = as.Date(paste0(2025:2023, "-12-31"))))
period_choices <- setNames(periods$id, periods$label)


#Helpers
fmt_money <- scales::label_dollar(scale_cut = scales::cut_short_scale(), accuracy = 0.1)
fmt_num   <- scales::label_number(scale_cut = scales::cut_short_scale(), accuracy = 0.1)
fmt_pct   <- \(x, acc = 0.1) scales::percent(x, accuracy = acc)
# JavaScript that shows dollars short: $500K, $1.5M
short_dollar_js <- \(x, arg = "p") paste0("function(", arg, "){var v = Number(", x, "); return v >= 1e6 ? '$' + (v/1e6).toFixed(1) + 'M' : '$' + (v/1e3).toFixed(0) + 'K';}")

in_area <- function(df, ctype, cty) {
  if (ctype != "All") df <- filter(df, county_type == ctype)
  if (cty   != "All") df <- filter(df, county_fips == cty)
  df
}

in_period <- function(df, id, years_back = 0) {
  p     <- filter(periods, id == !!id)
  start <- p$start %m-% years(years_back)
  if (start < min(monthly$month)) return(NULL)                      # no earlier data to compare with
  filter(df, month >= start, month <= p$end %m-% years(years_back))
}

in_company <- \(df, company) if (company == "All") df else filter(df, vendor_in_scope == company)

change_badge <- function(now, before) {
  if (is.null(before) || before == 0) return(span(class = "change", "no earlier year"))
  ch <- now / before - 1
  span(class = paste("change", if (ch >= 0) "up" else "down"),
       paste0(if (ch >= 0) "+" else "", fmt_pct(ch), " vs last year"))
}

question <- \(text) h2(class = "question", text)
filters  <- \(...) card(class = "filters", card_body(div(class = "filter-row", ...)))
sources  <- \(...) div(class = "sources", "Data sources: ", lapply(list(...), \(s) span(class = "badge text-bg-light", s)))
chart    <- \(title, subtitle, output) card(card_header(div(class = "chart-title", title), div(class = "chart-sub", subtitle)), output)


#Page layout
ui <- page_fluid(
  theme = bs_theme(version = 5, primary = accent,
                   base_font = font_collection("-apple-system", "BlinkMacSystemFont", "Segoe UI", "system-ui", "sans-serif")),
  tags$head(tags$style(HTML("
    html, body { font-size: 14px; }
    .container-fluid { padding-left:12px; padding-right:12px; }
    .card { margin-bottom:8px; }
    .card-header { padding:6px 12px; }
    .card-body { padding:8px 12px; }
    .filters .card-body { padding:6px 12px; }
    .filters label, .filters .control-label { font-size:.8rem; margin-bottom:2px; }
    .filters .selectize-input, .filters .form-control, .filters .form-select { min-height:30px; padding:3px 8px; font-size:.85rem; }
    .filters .form-group, .filters .shiny-input-container { margin-bottom:0; }
    .filters .shiny-options-group .form-check { margin-bottom:0; }
    .bslib-value-box { min-height:0 !important; }
    .bslib-value-box .value-box-area { padding:8px 12px !important; }
    .bslib-value-box .value-box-title { font-size:.8rem; margin-bottom:2px; }
    .bslib-value-box .value-box-value { font-size:1.5rem; margin-bottom:2px; }
    .bslib-value-box p { font-size:.75rem; margin:0; }
    .bslib-grid { gap:8px !important; margin-bottom:8px; }
    .html-widget { min-height:150px; }
    .reactable { min-height:120px; }
    .rt-td, .rt-th { padding:3px 6px !important; font-size:.8rem; }
    details.explain summary { cursor:pointer; }
    .app-header { display:flex; flex-wrap:wrap; align-items:baseline; justify-content:space-between; gap:8px; padding:8px 0 4px; }
    .app-header h1 { font-size:1.4rem; font-weight:700; margin:0; }
    .question { font-size:1rem; font-weight:600; margin:4px 0 8px; }
    .filter-row { display:flex; flex-wrap:wrap; gap:8px 24px; align-items:flex-start; }
    .filter-row > .form-group, .filter-row > .shiny-input-container { min-width:180px; margin-bottom:0; }
    .chart-title { font-weight:600; }
    .chart-sub, .note { color:#555; font-size:.85rem; }
    /* Market share charts never get squeezed on small laptop screens (the page scrolls instead) */
    #ms_donut, #ms_bars { min-height:400px; }
    .sources { font-size:.75rem; color:#555; margin:4px 0 8px; }
    .sources .badge { font-weight:400; margin-left:4px; border:1px solid #ddd; }
    .nav-pills .nav-link { padding:8px 12px; }
    .change { display:inline-block; font-size:.7rem; font-weight:500; line-height:1.4; padding:1px 6px; margin-left:8px;
              border-radius:4px; vertical-align:middle; background:#f1f1f1; color:#555; }
    .change.down { background:#fde8e8; color:#a12622; }
    .change.up   { background:#e3f4e8; color:#1e6b3a; }
    .filters, .filters .card-body { overflow:visible !important; }
    .selectize-dropdown { z-index:2000 !important; }
    .selectize-dropdown-content { max-height:340px; }
    .pills .checkbox-inline, .pills .form-check-inline { padding:0; margin:0 4px 4px 0; }
    .pills input[type=checkbox] { position:absolute; opacity:0; }
    .pills label span { display:inline-block; border:1px solid #ccc; border-radius:999px; padding:2px 10px; font-size:.8rem; cursor:pointer; background:#fff; }
    .pills input:checked + span { background:var(--bs-primary); border-color:var(--bs-primary); color:#fff; font-weight:600; }
    .pills input:focus-visible + span { outline:2px solid var(--bs-primary); outline-offset:2px; }
    .period { color:#555; font-size:.85rem; align-self:center; }
    .explain { background:#f7f7f7; border:1px solid #e3e3e3; padding:4px 12px; border-radius:4px; font-size:.8rem; margin:4px 0 8px; }
  "))),
  div(class = "app-header", h1("Iowa Liquor Sales Dashboard")),
  navset_pill_list(
    widths = c(2, 10), well = FALSE,

    #1 Market share
    nav_panel("Market share",
      question("How big is your company's share of the Iowa spirits market, and in which drink categories is it strong or weak?"),
      filters(selectInput("ms_company", "Your company", company_choices),
              selectInput("ms_county", "County", county_choices),
              selectInput("ms_category", "Category", c("All categories" = "All", categories)),
              selectInput("ms_period", "Time period", period_choices),
              radioButtons("ms_measure", "Measure", measure_choices, inline = TRUE),
              radioButtons("ms_bar", "Bar chart shows", c("Share of category (%)" = "share", "Actual value" = "value"), inline = TRUE)),
      uiOutput("ms_kpis"),
      layout_columns(col_widths = c(5, 7),
        chart("Market share", "Iowa spirits market, by company", echarts4rOutput("ms_donut", height = "calc(100vh - 470px)")),
        chart(textOutput("ms_bar_title", inline = TRUE), "Longer bar = stronger in that category.", echarts4rOutput("ms_bars", height = "calc(100vh - 470px)"))),
      sources("Iowa Liquor Sales 2023–2026")),

    #2 Category share by county type
    nav_panel("Category share by county type",
      question("Which drink categories sell more or less than average in Metro, Small town and Rural counties?"),
      filters(radioButtons("ct_type", "County type to highlight", c("Metro", "Small town", "Rural"), selected = "Rural", inline = TRUE),
              selectInput("ct_period", "Time period", period_choices),
              radioButtons("ct_measure", "Measure", measure_choices, inline = TRUE)),
      layout_columns(col_widths = c(5, 7),
        chart("Share of Iowa liquor sales by county type", "Where Iowa spirits demand comes from today.",
              echarts4rOutput("ct_donut", height = "calc(100vh - 290px)")),
        chart(textOutput("ct_index_title", inline = TRUE),
              "How it's worked out: the drink's share of sales in these counties ÷ its share of sales in all of Iowa, minus 1. E.g. 12% here vs 9.5% statewide = +27%. 0% = same as the state.",
              echarts4rOutput("ct_index", height = "calc(100vh - 290px)"))),
      sources("Iowa Liquor Sales 2023–2026", "USDA ERS Rural-Urban Continuum Codes 2023")),

    #3 Seasonality
    nav_panel("Seasonality",
      question("In which months does each drink category sell most and least?"),
      filters(selectInput("se_company", "Company", c("All companies" = "All", company_choices)),
              selectInput("se_ctype", "County type", ctype_choices),
              selectInput("se_county", "County", county_choices),
              radioButtons("se_measure", "Measure", measure_choices, inline = TRUE),
              div(class = "pills", checkboxGroupInput("se_categories", "Categories on line chart (up to 3)", categories,
                                                       selected = c("Whiskey", "Vodka", "Tequila / Mezcal"), inline = TRUE))),
      chart("How each month compares with an average month",
            "How it's worked out: each month's sales ÷ that year's average month (yearly total ÷ 12), minus 1, averaged over 2023–2025. 
            0% = an average month; +20% = sells a fifth more than usual. 
            Shaded = Summer (Memorial Day – Labor Day) and Winter (Thanksgiving – New Year's Eve). 
            Dotted lines = big holidays; hover a month for all its holidays.",
            echarts4rOutput("se_chart", height = "calc(100vh - 380px)")),
      p(class = "note", "Stores order from the state before a holiday, so a rise often shows up in the month before it."),
      sources("Iowa Liquor Sales 2023–2025", "US public holidays (date.nager.at)")),

    #4 Unemployment & price tiers
    nav_panel("Unemployment & price tiers",
      question("When unemployment rises, do people buy less (or more) of premium, standard or value brands?"),
      filters(selectInput("un_company", "Company", c("All companies" = "All", company_choices)),
              selectInput("un_ctype", "County type", ctype_choices),
              selectInput("un_county", "County", county_choices),
              selectInput("un_category", "Category", c("All categories" = "All", categories)),
              selectInput("un_year", "Year", c("All years (2023–2026)" = "All", 2026:2023)),
              radioButtons("un_tier", "Price tier", tiers, selected = "Premium", inline = TRUE)),
      p(class = "note", "Price tier is set per product from its 750ml price: Value under $12, Standard $12–18, Premium $18–30, Super Premium $30+."),
      # the two charts one above the other, so the same month lines up
      chart("Unemployment rate by month", "Average of county rates, weighted by adults 21+. Not seasonally adjusted.",
            echarts4rOutput("un_rate", height = "calc(50vh - 190px)")),
      chart(textOutput("un_share_title", inline = TRUE), "Share of liquor sales ($) by month. Hover a month to see it on both charts.",
            echarts4rOutput("un_share", height = "calc(50vh - 190px)")),
      sources("Iowa Liquor Sales 2023–2026", "BLS LAUS county unemployment")),

    #5 Stores missing your brands
    nav_panel("Stores missing your brands",
      question("Which stores sell a lot of a drink, but little or none of your company's brands?"),
      filters(selectInput("mb_company", "Your company", company_choices),
              selectInput("mb_ctype", "County type", ctype_choices),
              selectInput("mb_county", "County", county_choices),
              selectInput("mb_stype", "Store type", c("All store types" = "All", store_types)),
              selectInput("mb_category", "Drink category", categories),
              selectizeInput("mb_zip", "ZIP code (pick one or more)", choices = NULL, multiple = TRUE, options = list(placeholder = "All ZIP codes"))),
      radioButtons("mb_show", "Show stores that",
                   c("stock very little of your brands (under 10% of the drink)" = "little",
                     "don't stock your brands at all"                    = "none",
                     "stopped ordering from you (60+ days)"              = "stopped"), inline = TRUE),
      uiOutput("mb_kpis"),
      layout_columns(col_widths = c(4, 8),
        chart("Which store types these are", "Bar = these stores' yearly sales of the drink, all companies.",
              echarts4rOutput("mb_types", height = "calc(100vh - 470px)")),
        card(card_header(div(class = "d-flex justify-content-between align-items-center",
                             div(div(class = "chart-title", "Store call list"),
                                 div(class = "chart-sub", textOutput("mb_table_sub", inline = TRUE))),
                             downloadButton("mb_download", "Download call list (CSV)", class = "btn-sm btn-outline-primary"))),
             reactableOutput("mb_table"))),
      sources("Iowa Liquor Sales, last 12 months", "Iowa Stores (1028)")),

    #6 Under-served ZIPs & stores
    nav_panel("Under-served ZIPs & stores",
      question("Which ZIP areas buy less than their adults and income suggest, and which stores sell below expected?"),
      filters(selectInput("uz_ctype", "County type", ctype_choices),
              selectInput("uz_county", "County", county_choices),
              selectInput("uz_category", "Category", c("All categories" = "All", categories)),
              selectInput("uz_company", "Company", c("All companies" = "All", company_choices)),
              radioButtons("uz_top", "Show top", c("5 ZIPs" = 5, "10 ZIPs" = 10), inline = TRUE),
              selectInput("uz_stype", "Store type (stores section)", c("All store types" = "All", store_types)),
              div(class = "period", strong("Period: "), paste0("Jan–", format(end_date, "%b %Y"), ", this year so far"))),
      tags$details(class = "explain", tags$summary(strong("How is \"expected\" worked out?"), " Click to read."), textOutput("uz_method", inline = TRUE)),
      layout_columns(col_widths = c(6, 6),
        card(card_header(div(class = "d-flex justify-content-between align-items-center",
                             div(div(class = "chart-title", "1. ", textOutput("uz_map_title", inline = TRUE)),
                                 div(class = "chart-sub", textOutput("uz_map_sub", inline = TRUE))),
                             div(uiOutput("uz_back", inline = TRUE),
                                 downloadButton("uz_zip_download", "ZIP list (CSV)", class = "btn-sm btn-outline-primary")))),
             div(style = "height: max(440px, calc(100vh - 385px))", leafletOutput("uz_map", height = "100%"))),
        div(
          chart(textOutput("uz_top_title", inline = TRUE), "Blue = what the ZIP sold this year, grey = what similar areas sell. Orange = % below expected.",
                div(style = "height: max(230px, calc((100vh - 385px) * 0.4))", echarts4rOutput("uz_top_chart", height = "100%"))),
          card(card_header(div(class = "d-flex justify-content-between align-items-center",
                               div(div(class = "chart-title", "2. Stores selling below what their area and size predict"),
                                   div(class = "chart-sub", textOutput("uz_store_sub", inline = TRUE))),
                               downloadButton("uz_store_download", "Visit list (CSV)", class = "btn-sm btn-outline-primary"))),
               div(style = "height: max(300px, calc((100vh - 385px) * 0.6 - 105px))", reactableOutput("uz_store_table", height = "100%"))))),
      sources("Iowa Liquor Sales 2023–2026 (Jan–Nov)", "Census ACS 2020–2024 (B01001, B19013)", "BLS LAUS", "USDA RUCC 2023",
              "Census county & ZCTA shapes", "Iowa Stores (1028)", "OpenStreetMap"))
  )
)


server <- function(input, output, session) {

  #Linked filters: after a County type is picked, the County list shows only counties of that type.
  #If the county already picked is not of that type, the list goes back to "All counties".
  link_county <- function(page) {
    observeEvent(input[[paste0(page, "_ctype")]], {
      ctype <- input[[paste0(page, "_ctype")]]
      keep  <- if (ctype == "All") counties else filter(counties, county_type == ctype)
      now   <- input[[paste0(page, "_county")]]
      updateSelectInput(session, paste0(page, "_county"),
                        choices  = c("All counties" = "All", setNames(keep$county_fips, keep$county)[order(keep$county)]),
                        selected = if (now %in% keep$county_fips) now else "All")
    }, ignoreInit = TRUE)
  }
  link_county("se")      # Seasonality
  link_county("un")      # Unemployment & price tiers
  link_county("mb")      # Stores missing your brands
  link_county("uz")      # Under-served ZIPs & stores

  #1 Market share ---------------------------------------------------------
  ms_now   <- reactive(monthly |> in_area("All", input$ms_county) |> in_period(input$ms_period))
  ms_prior <- reactive(monthly |> in_area("All", input$ms_county) |> in_period(input$ms_period, years_back = 1))
  ms_cat   <- \(df) if (is.null(df) || input$ms_category == "All") df else filter(df, category_group == input$ms_category)

  output$ms_kpis <- renderUI({
    now <- ms_cat(ms_now()); before <- ms_cat(ms_prior())
    period_label <- names(period_choices)[period_choices == input$ms_period]
    box <- function(title, col, fmt) {
      total   <- sum(now[[col]])
      company <- sum(now[[col]][now$vendor_in_scope == input$ms_company])
      value_box(title, div(fmt(total), change_badge(total, if (is.null(before)) NULL else sum(before[[col]]))),
                p(paste0(input$ms_company, ": ", fmt(company), " (", sprintf("%.2f%%", 100 * company / total), " of total) · ", period_label)))
    }
    layout_columns(box("Total sales", "dollars", fmt_money),
                   box("Total volume", "litres", \(x) paste(fmt_num(x), "L")),
                   box("Total units (bottles)", "bottles", fmt_num))
  })

  output$ms_donut <- renderEcharts4r({
    m <- input$ms_measure
    d <- ms_cat(ms_now()) |>
         group_by(vendor_in_scope) |>
         summarise(value = round(sum(.data[[m]]))) |>                     # whole numbers: R and the browser divide the same values
         mutate(first = vendor_in_scope == input$ms_company, other = vendor_in_scope == "All Others") |>
         arrange(desc(first), other, desc(value))
    # one rounding for the centre, the labels and the tooltip, so they always match
    total     <- sum(d$value)
    pct_js    <- paste0("(p.value / ", format(total, scientific = FALSE), " * 100).toFixed(2) + '%'")
    share_txt <- sprintf("%.2f%%", 100 * d$value[d$first] / total)
    d |>
      e_charts(vendor_in_scope) |>
      e_pie(value, radius = c("42%", "64%"),
            label = list(formatter = htmlwidgets::JS(paste0("function(p){return p.name + '\\n' + ", pct_js, ";}")),
                         alignTo = "edge", edgeDistance = 8, overflow = "break"),
            labelLine = list(length = 10, length2 = 0)) |>
      e_color(unname(company_colour[d$vendor_in_scope])) |>
      e_title(share_txt, paste(input$ms_company, "share"), left = "center", top = "44%",
              textStyle = list(fontSize = 26, color = company_colour[[input$ms_company]])) |>   # same colour as the company's slice
      e_tooltip(formatter = htmlwidgets::JS(paste0("function(p){return p.name + ': ' + ", pct_js, ";}"))) |>
      e_legend(show = FALSE)
  })

  ms_by_category <- reactive({
    m <- input$ms_measure
    ms_now() |>
      group_by(category_group) |>
      summarise(total = sum(.data[[m]]), company = sum(.data[[m]][vendor_in_scope == input$ms_company])) |>
      filter(total > 0) |>
      mutate(share = 100 * company / total)
  })

  output$ms_bar_title <- renderText(paste(input$ms_company, if (input$ms_bar == "share") "share of each drink category" else "sales in each drink category"))

  output$ms_bars <- renderEcharts4r({
    d   <- ms_by_category() |> mutate(show = if (input$ms_bar == "share") share else company) |> arrange(show)
    lab <- if (input$ms_bar == "share") "function(p){return Number(p.value[0]).toFixed(1) + '%';}" else
             "function(p){var v=Number(p.value[0]); return v>=1e6 ? (v/1e6).toFixed(1)+'M' : (v/1e3).toFixed(0)+'K';}"
    d |>
      e_charts(category_group) |>
      e_bar(show, name = if (input$ms_bar == "share") "Share of category (%)" else "Value",
            label = list(show = TRUE, position = "right", formatter = htmlwidgets::JS(lab))) |>
      e_flip_coords() |>
      e_color(accent) |>
      e_grid(left = 130, right = 70, top = 10, bottom = 30) |>
      e_y_axis(axisLabel = list(interval = 0)) |>                  # show every category name
      e_legend(show = FALSE) |>
      e_tooltip()
  })


  #2 Category share by county type ---------------------------------------
  ct_type_totals <- reactive({
    m <- input$ct_measure
    monthly |>
      in_period(input$ct_period) |>
      filter(!is.na(county_type)) |>
      group_by(county_type) |>
      summarise(value = round(sum(.data[[m]]))) |>
      mutate(county_type = factor(county_type, c("Metro", "Small town", "Rural"))) |>
      arrange(county_type)
  })

  output$ct_donut <- renderEcharts4r({
    d         <- ct_type_totals()
    total     <- sum(d$value)
    pct_js    <- paste0("(p.value / ", format(total, scientific = FALSE), " * 100).toFixed(2) + '%'")
    share_txt <- sprintf("%.2f%%", 100 * d$value[d$county_type == input$ct_type] / total)
    d |>
      mutate(county_type = as.character(county_type)) |>
      e_charts(county_type) |>
      e_pie(value, radius = c("50%", "75%"),
            label = list(position = "inside", color = "#fff", fontWeight = "bold",
                         formatter = htmlwidgets::JS(paste0("function(p){return ", pct_js, ";}")))) |>
      e_color(c("#0072B2", "#D55E00", "#009E73")) |>
      e_title(share_txt, paste(input$ct_type, "share"), left = "center", top = "42%",
              textStyle = list(fontSize = 26, color = c(Metro = "#0072B2", "Small town" = "#D55E00", Rural = "#009E73")[[input$ct_type]])) |>   # same colour as its slice
      e_tooltip(formatter = htmlwidgets::JS(paste0("function(p){return p.name + ': ' + ", pct_js, ";}"))) |>
      e_legend(bottom = 0)
  })

  # index = category's share of this county type's sales / its share of all Iowa sales (0% = same as the state)
  ct_index <- reactive({
    m <- input$ct_measure
    d <- monthly |>
      in_period(input$ct_period) |>
      filter(!is.na(county_type), category_group != "Other Spirits") |>
      group_by(county_type, category_group) |>
      summarise(value = sum(.data[[m]]), .groups = "drop")
    state <- d |> group_by(category_group) |> summarise(state = sum(value)) |> mutate(state = state / sum(state))
    d |>
      filter(county_type == input$ct_type) |>
      mutate(here = value / sum(value)) |>
      left_join(state, by = "category_group") |>
      mutate(diff = round(100 * (here / state - 1))) |>        # +27 = a 27% bigger share of sales here than statewide
      arrange(desc(diff))
  })

  output$ct_index_title <- renderText(paste("Which drinks sell more (or less) than average in", input$ct_type, "counties"))

  output$ct_index <- renderEcharts4r({
    d   <- ct_index()
    top <- 10 * ceiling((max(d$diff, 0) + 12) / 10)
    low <- 10 * floor((min(d$diff, 0) - 12) / 10)
    e_charts() |>
      e_list(list(
        grid    = list(left = 70, right = 20, top = 20, bottom = 75),
        tooltip = list(trigger = "item", formatter = htmlwidgets::JS(
                    "function(p){return '<b>' + p.name + '</b>: ' + (p.value > 0 ? '+' : '') + p.value + '% vs state average<br>' +
                     p.data.here + '% of sales here vs ' + p.data.state + '% statewide';}")),
        xAxis   = list(type = "category", data = d$category_group, axisTick = list(show = FALSE),
                       name = "Drink category", nameLocation = "middle", nameGap = 50,
                       axisLine = list(onZero = FALSE), axisLabel = list(interval = 0, width = 80, overflow = "break")),
        yAxis   = list(type = "value", min = low, max = top, name = "% more (+) or less (−) than state average",
                       nameLocation = "middle", nameGap = 45, axisLabel = list(formatter = "{value}%")),
        series  = list(list(
          type = "bar", name = "Compared with the state average", barWidth = "55%",
          data = lapply(seq_len(nrow(d)), \(i) list(value = d$diff[i],
                                                    here  = round(100 * d$here[i], 1),        # shown in the tooltip
                                                    state = round(100 * d$state[i], 1),
                                                    itemStyle = list(color = if (d$diff[i] >= 0) "#0072B2" else "#E69F00"))),
          label = list(show = TRUE, position = "outside",
                       formatter = htmlwidgets::JS("function(p){return (p.value > 0 ? '+' : '') + p.value + '%';}")),
          markLine = list(symbol = "none", silent = TRUE, label = list(formatter = "state average", position = "insideEndTop"),
                          lineStyle = list(color = "#555", type = "dashed"), data = list(list(yAxis = 0)))))))
  })


  #3 Seasonality ------------------------------------------------------------
  # at most 3 categories: a 4th click is undone
  se_last <- reactiveVal(c("Whiskey", "Vodka", "Tequila / Mezcal"))
  observeEvent(input$se_categories, ignoreNULL = FALSE, {
    if (length(input$se_categories) > 3) updateCheckboxGroupInput(session, "se_categories", selected = se_last())
    else se_last(input$se_categories)
  })

  se_index <- reactive({
    req(input$se_categories)
    m <- input$se_measure
    d <- monthly |>
         in_area(input$se_ctype, input$se_county) |>
         in_company(input$se_company) |>
         filter(year(month) %in% 2023:2025, category_group %in% input$se_categories)
    shiny::validate(need(nrow(d) > 0, "This company has no sales of these categories here."))
    d |>
      group_by(category_group, year = year(month), m_num = month(month)) |>
      summarise(value = sum(.data[[m]]), .groups = "drop") |>
      group_by(category_group, year) |>
      mutate(ratio = value / mean(value)) |>                 # each year compared with its own average month
      group_by(category_group, m_num) |>
      summarise(index = round(100 * (mean(ratio) - 1), 1), .groups = "drop") |>   # % above (+) or below (−) an average month
      mutate(month_lab = month.abb[m_num])
  })

  holiday_months <- us_holidays |> filter(year == 2025) |> mutate(m = as.character(month))
  # short names for the dotted lines: drinking occasions + Memorial, Independence, Labor, Thanksgiving, Christmas Day
  marker_months <- holiday_months |>
                   filter(show_on_chart) |>
                   mutate(short = recode(holiday, "Super Bowl Sunday" = "Super Bowl", "St. Patrick's Day" = "St Patrick's",
                                         "Independence Day" = "July 4th", "Thanksgiving Day" = "Thanksgiving",
                                         "Christmas Day" = "Christmas", "Memorial Day" = "Memorial Day")) |>
                   group_by(m, month) |>
                   summarise(label = paste(short, collapse = "\n"), .groups = "drop") |>
                   arrange(month)

  output$se_chart <- renderEcharts4r({
    d     <- se_index() |> mutate(category_group = factor(category_group, input$se_categories)) |> arrange(category_group, m_num)
    first <- input$se_categories[1]
    tips  <- holiday_months |> group_by(m) |> summarise(h = paste(holiday, collapse = " · "))
    tip_js <- jsonlite::toJSON(setNames(as.list(tips$h), tips$m), auto_unbox = TRUE)

    e <- d |>
         group_by(category_group) |>
         e_charts(month_lab) |>
         e_line(index, symbol = "circle", symbolSize = 7) |>
         e_color(c("#0072B2", "#D55E00", "#009E73")) |>
         e_grid(top = 70, left = 50, right = 30) |>
         e_y_axis(scale = TRUE, name = "% above (+) or below (−) an average month", nameLocation = "middle", nameGap = 45,
                  axisLabel = list(formatter = "{value}%")) |>
         e_x_axis(name = "Month", nameLocation = "middle", nameGap = 28) |>
         e_mark_area(serie = first, data = list(list(xAxis = "May", name = "Summer", itemStyle = list(color = "rgba(230,159,0,0.10)"),
                                                     label = list(color = "#8a6d00")), list(xAxis = "Sep")),
                     label = list(formatter = "{b}", position = "insideBottom")) |>
         e_mark_area(serie = first, data = list(list(xAxis = "Nov", name = "Winter", itemStyle = list(color = "rgba(0,114,178,0.08)"),
                                                     label = list(color = "#0b4f7a")), list(xAxis = "Dec")),
                     label = list(formatter = "{b}", position = "insideBottom")) |>
         e_mark_line(serie = first, data = list(yAxis = 0), title = "average month", title_position = "insideEndTop", symbol = "none",
                     lineStyle = list(color = "#777", type = "dashed", label = list(position = "insideEndTop", color = "#555")))
    for (i in seq_len(nrow(marker_months))) {
      e <- e |> e_mark_line(serie = first, data = list(xAxis = marker_months$m[i]), title = marker_months$label[i], symbol = "none",
                            lineStyle = list(color = "#555", type = "dotted"),
                            label = list(position = "end", fontSize = 10, color = "#333", lineHeight = 12))
    }
    e |>
      e_tooltip(trigger = "axis", formatter = htmlwidgets::JS(paste0(
        "function(ps){var H=", tip_js, "; var s='<b>'+ps[0].axisValue+'</b>';",
        "ps.forEach(function(p){var v=Number(p.value[1]); s+='<br>'+p.marker+p.seriesName+': '+(v>0?'+':'')+v.toFixed(1)+'%';});",
        "if(H[ps[0].axisValue]) s+='<br><i>'+H[ps[0].axisValue]+'</i>'; return s;}"))) |>
      e_legend(bottom = 0)
  })


  #4 Unemployment & price tiers -----------------------------------------
  un_panel <- reactive({
    d <- monthly |> in_area(input$un_ctype, input$un_county) |> in_company(input$un_company) |> filter(!is.na(county_fips), !is.na(price_tier))
    if (input$un_category != "All") d <- filter(d, category_group == input$un_category)
    if (input$un_year != "All") d <- filter(d, year(month) == as.integer(input$un_year))
    d |>
      group_by(county_fips, month) |>
      summarise(total = sum(dollars), tier = sum(dollars[price_tier == input$un_tier]), .groups = "drop") |>
      filter(total > 0) |>
      inner_join(unemp_month |> filter(!is.na(unemp_rate)), by = c("county_fips", "month")) |>
      left_join(counties |> select(county_fips, adults_21), by = "county_fips") |>
      mutate(share = 100 * tier / total) |>
      (\(x) { shiny::validate(need(nrow(x) > 24, "Too few sales for this company here to compare months.")); x })()
  })

  un_monthly <- reactive({
    un_panel() |>
      group_by(month) |>
      summarise(unemp = weighted.mean(unemp_rate, adults_21, na.rm = TRUE), share = 100 * sum(tier) / sum(total)) |>
      arrange(month) |>
      mutate(month_lab = format(month, if (input$un_year == "All") "%b %y" else "%b"))
  })

  output$un_share_title <- renderText(paste(input$un_tier, "brands' share of",
                                            if (input$un_company == "All") "liquor sales" else paste(input$un_company, "sales"), "by month"))

  output$un_rate <- renderEcharts4r({
    un_monthly() |>
      e_charts(month_lab) |>
      e_line(unemp, name = "Unemployment rate (%)", symbol = "circle", symbolSize = 5) |>
      e_x_axis(name = "Month", nameLocation = "middle", nameGap = 28,
               axisTick = list(alignWithLabel = TRUE), axisLabel = list(hideOverlap = TRUE)) |>
      e_color("#D55E00") |>
      e_y_axis(scale = TRUE, name = "Unemployment rate (%)", nameLocation = "middle", nameGap = 45,
               axisLabel = list(formatter = "{value}%")) |>
      e_grid(left = 70, right = 25, top = 15, bottom = 45) |>        # same margins on both charts, so the months line up
      e_tooltip(trigger = "axis", valueFormatter = htmlwidgets::JS("function(v){return Number(v).toFixed(1)+'%';}")) |>
      e_legend(show = FALSE) |>
      e_group("un_months")                                            # hover a month: both charts show it
  })

  output$un_share <- renderEcharts4r({
    un_monthly() |>
      e_charts(month_lab) |>
      e_line(share, name = "Share of sales (%)", symbol = "circle", symbolSize = 5) |>
      e_x_axis(name = "Month", nameLocation = "middle", nameGap = 28,
               axisTick = list(alignWithLabel = TRUE), axisLabel = list(hideOverlap = TRUE)) |>
      e_color(accent) |>
      e_y_axis(scale = TRUE, name = paste(input$un_tier, "share of sales (%)"), nameLocation = "middle", nameGap = 45,
               axisLabel = list(formatter = "{value}%")) |>
      e_grid(left = 70, right = 25, top = 15, bottom = 45) |>
      e_tooltip(trigger = "axis", valueFormatter = htmlwidgets::JS("function(v){return Number(v).toFixed(1)+'%';}")) |>
      e_legend(show = FALSE) |>
      e_group("un_months") |>
      e_connect_group("un_months")                                    # links this chart with the one above
  })


  #5 Stores missing your brands ------------------------------------------
  updateSelectizeInput(session, "mb_zip", choices = sort(unique(na.omit(store_info$store_zip))), server = TRUE)

  mb_all <- reactive({
    cat_rows <- store_vendor |> filter(category_group == input$mb_category)
    stores <- cat_rows |>
              group_by(store_number) |>
              summarise(drink_sales = sum(dollars), drink_last = max(last_order)) |>
              left_join(cat_rows |>
                        filter(vendor_in_scope == input$mb_company) |>
                        select(store_number, your_sales = dollars, your_last = last_order),
                        by = "store_number") |>
              mutate(your_sales = replace_na(your_sales, 0)) |>
              inner_join(store_info, by = "store_number") |>
              filter(drink_sales > 0, store_status == "Active") |>
              mutate(share = your_sales / drink_sales)
    list(stores = stores, target = 0.15)                                             # goal: 15% of the store's sales of this drink
  })

  mb_list <- reactive({
    s <- mb_all()$stores |> in_area(input$mb_ctype, input$mb_county)
    if (input$mb_stype != "All") s <- filter(s, store_type == input$mb_stype)
    if (length(input$mb_zip) > 0) s <- filter(s, store_zip %in% input$mb_zip)
    pool <- s
    s <- switch(input$mb_show,
                little  = filter(s, your_sales > 0, share < 0.10),
                none    = filter(s, your_sales == 0),
                stopped = filter(s, !is.na(your_last), your_last <= end_date - 60, drink_last > end_date - 60))
    s <- s |>
         left_join(zips |> select(store_zip = zip, zip_status = status), by = "store_zip") |>
         mutate(extra = pmax(0, mb_all()$target * drink_sales - your_sales)) |>
         arrange(desc(drink_sales))
    list(stores = s, pool = pool)
  })

  output$mb_kpis <- renderUI({
    l <- mb_list(); s <- l$stores
    layout_columns(
      value_box("Stores to visit", nrow(s), p("out of ", format(nrow(l$pool), big.mark = ","), " open stores selling ", tolower(input$mb_category), " in this area")),
      value_box(paste0("Their ", tolower(input$mb_category), " sales (last 12 months)"), fmt_money(sum(s$drink_sales)),
                p("what these stores bought in total, from all companies")),
      value_box("Extra sales if you reach 15% of it", fmt_money(sum(s$extra)),
                p("per year, at wholesale prices")))
  })

  output$mb_types <- renderEcharts4r({
    mb_list()$stores |>
      count(store_type, wt = drink_sales, name = "sales") |>
      arrange(sales) |>
      e_charts(store_type) |>
      e_bar(sales, name = "Yearly sales of the drink",
            label = list(show = TRUE, position = "right", formatter = htmlwidgets::JS(short_dollar_js("p.value[0]")))) |>
      e_flip_coords() |>
      e_color("#009E73") |>
      e_grid(left = 130, right = 60) |>
      e_x_axis(splitNumber = 3, axisLabel = list(formatter = htmlwidgets::JS(short_dollar_js("v", "v")))) |>
      e_tooltip(formatter = htmlwidgets::JS("function(p){var v = Number(p.value[0]); return p.name + ': ' + (v >= 1e6 ? '$' + (v/1e6).toFixed(1) + 'M' : '$' + (v/1e3).toFixed(0) + 'K');}")) |>
      e_legend(show = FALSE)
  })

  # one row per product: what the store buys from you, what to pitch, or what it stopped ordering
  mb_table_data <- reactive({
    yours  <- store_product |> filter(category_group == input$mb_category, vendor_in_scope == input$mb_company)
    stores <- mb_list()$stores |>
              transmute(store_number, drink_sales, share,
                        Store = paste0(store_name, " (#", store_number, ")"),
                        Area  = paste0(store_city, ", ", county),
                        ZIP   = store_zip,
                        `Store type` = store_type,
                        `ZIP status` = zip_status)

    if (input$mb_show == "little") {
      rows <- stores |>
              inner_join(yours |> filter(dollars > 0), by = "store_number") |>
              arrange(desc(drink_sales), desc(dollars)) |>
              transmute(Store, Area, ZIP, `Store type`, `Drink sales / yr` = round(drink_sales), `Your share` = round(100 * share, 1),
                        Product = str_to_title(item_description), `Product sales / yr` = round(dollars), Bottles = bottles,
                        `Last order` = last_order, `ZIP status`)
    }
    if (input$mb_show == "none") {
      # your 10 best sellers of this drink in Iowa (last 12 months); each store gets the 3 best it has not bought this year
      top10 <- yours |>
               group_by(item_description) |>
               summarise(iowa_sales = sum(dollars), stores_selling = sum(dollars > 0)) |>
               slice_max(iowa_sales, n = 10, with_ties = FALSE)
      rows <- stores |>
              cross_join(top10) |>
              anti_join(yours |> filter(dollars > 0), by = c("store_number", "item_description")) |>
              group_by(store_number) |>
              slice_max(iowa_sales, n = 3, with_ties = FALSE) |>
              ungroup() |>
              arrange(desc(drink_sales), desc(iowa_sales)) |>
              transmute(Store, Area, ZIP, `Store type`, `Drink sales / yr` = round(drink_sales),
                        `Product to pitch` = str_to_title(item_description), `Its Iowa sales / yr` = round(iowa_sales),
                        `Iowa stores selling it` = stores_selling, `ZIP status`)
    }
    if (input$mb_show == "stopped") {
      rows <- stores |>
              inner_join(yours, by = "store_number") |>
              arrange(desc(drink_sales), desc(last_order)) |>
              transmute(Store, Area, ZIP, `Store type`, `Drink sales / yr` = round(drink_sales),
                        Product = str_to_title(item_description), `Last order` = last_order,
                        `Store's sales of it 2023–26` = round(dollars_all), `ZIP status`)
    }
    rows
  })

  output$mb_table_sub <- renderText(switch(input$mb_show,
    little  = "One row per product of yours the store buys, with that product's sales there (last 12 months). Largest stores first.",
    none    = "One row per product to pitch: your 3 best sellers of this drink in Iowa that the store has not bought this year. Largest stores first.",
    stopped = "One row per product of yours the store used to buy, with its last order and the store's sales of it. Largest stores first."))

  output$mb_table <- renderReactable({
    d    <- mb_table_data()
    cols <- list(`Drink sales / yr`            = colDef(format = colFormat(prefix = "$", separators = TRUE, digits = 0)),
                 `Product sales / yr`          = colDef(format = colFormat(prefix = "$", separators = TRUE, digits = 0)),
                 `Its Iowa sales / yr`         = colDef(format = colFormat(prefix = "$", separators = TRUE, digits = 0)),
                 `Store's sales of it 2023–26` = colDef(minWidth = 150, format = colFormat(prefix = "$", separators = TRUE, digits = 0)),
                 `Your share`                  = colDef(format = colFormat(suffix = "%")),
                 Product                       = colDef(minWidth = 200),
                 `Product to pitch`            = colDef(minWidth = 200),
                 Store                         = colDef(minWidth = 200))
    reactable(d, searchable = TRUE, pagination = TRUE, defaultPageSize = 25, height = "calc(100vh - 500px)", compact = TRUE, highlight = TRUE,
              sortable = TRUE, showSortable = TRUE, showSortIcon = TRUE,   # click a column name: sorts one way, click again to reverse
              columns = cols[names(cols) %in% names(d)])          # each view has its own columns
  })

  output$mb_download <- downloadHandler(
    filename = \() paste0("call_list_", input$mb_company, "_", input$mb_category, ".csv"),
    content  = \(file) write_csv(mb_table_data(), file))


  #6 Under-served ZIPs & stores --------------------------------------------
  output$uz_method <- renderText({
    co  <- model_info$coef
    pct <- \(b) { x <- 100 * (exp(b) - 1); sprintf("%.0f%% %s", abs(x), if (x < 0) "less" else "more") }   # e.g. "35% less"
    paste0("From Jan–Nov of 2023–2025 we learned how many litres of spirits a county buys per adult aged 21+, given its income, ",
           "share of adults aged 21–34, unemployment, county type and whether it is on the state border (",
           model_info$nobs, " county-years, R² = ", round(model_info$r2, 2), "). ",
           "Check: trained on 2023–2024 only, it predicted 2025 county sales ", round(100 * back_test), "% accurately. ",
           "Rural counties buy ", pct(co[["county_typeRural"]]), " per adult than metro counties; 10 points more adults aged 21–34 means ",
           pct(0.1 * co[["young_share"]]), "; border counties buy ", pct(co[["borderTRUE"]]), "; unemployment had no clear effect. ",
           "That gives each county an expected amount for Jan–", format(end_date, "%b %Y"), ", scaled so Iowa's total matches. ",
           "Stores and ZIPs get their usual (Jan–Nov 2025) share of their county; a category or company gets its share of the state. ",
           "Data = what stores bought from the state (wholesale), not what shoppers paid.")
  })
  outputOptions(output, "uz_method", suspendWhenHidden = FALSE)   # it sits in a closed "Click to read" box, so fill it even while hidden

  uz_sel <- reactive({
    s <- store_ytd
    if (input$uz_category != "All") s <- filter(s, category_group == input$uz_category)
    if (input$uz_company  != "All") s <- filter(s, vendor_in_scope == input$uz_company)
    list(rows  = s,
         share = sum(s$litres) / sum(store_ytd$litres),     # the selection's share of all litres in Iowa this year
         price = sum(s$dollars) / sum(s$litres))            # state average $ per litre of the selection
  })

  #Every store: actual this year (for the selection) and expected
  uz_stores <- reactive({
    sel <- uz_sel()
    store_info |>
      left_join(sel$rows |> group_by(store_number) |> summarise(dollars = sum(dollars), litres = sum(litres)), by = "store_number") |>
      left_join(store_expected, by = "store_number") |>
      mutate(across(c(dollars, litres), \(x) replace_na(x, 0)),
             exp_litres  = expected_litres * sel$share,
             exp_dollars = exp_litres * sel$price,
             pct_below   = 1 - litres / exp_litres) |>
      filter(!is.na(exp_litres) | litres > 0)
  })

  add_gap <- \(df, price) df |> mutate(exp_dollars = exp_litres * price,
                                       gap_dollars = exp_dollars - sel_dollars,
                                       pct_below   = 1 - sel_litres / exp_litres)

  uz_counties <- reactive({
    uz_stores() |>
      group_by(county_fips) |>
      summarise(sel_litres = sum(litres), sel_dollars = sum(dollars)) |>
      right_join(counties |> select(county_fips, county, county_type, adults_21, expected_litres), by = "county_fips") |>
      mutate(across(c(sel_litres, sel_dollars), \(x) replace_na(x, 0)),
             exp_litres = expected_litres * uz_sel()$share) |>
      add_gap(uz_sel()$price) |>
      in_area(input$uz_ctype, "All")
  })

  uz_zips <- reactive({
    uz_stores() |>
      group_by(zip = store_zip) |>
      summarise(sel_litres = sum(litres), sel_dollars = sum(dollars), exp_litres = sum(exp_litres, na.rm = TRUE)) |>
      right_join(zips |> select(zip, county, county_fips, county_type, adults_21, stores, status), by = "zip") |>
      mutate(across(c(sel_litres, sel_dollars, exp_litres), \(x) replace_na(x, 0))) |>
      add_gap(uz_sel()$price) |>
      in_area(input$uz_ctype, input$uz_county)
  })

  uz_top <- reactive(uz_zips() |> filter(stores > 0, exp_litres > 0, gap_dollars > 0) |>
                     slice_max(gap_dollars, n = as.integer(input$uz_top), with_ties = FALSE) |>
                     mutate(rank = row_number()))

  uz_store_rows <- reactive({
    s <- uz_stores() |> in_area(input$uz_ctype, input$uz_county) |>
         left_join(zips |> select(store_zip = zip, zip_status = status), by = "store_zip")
    s <- filter(s, store_status == "Active")                                  # open stores only
    if (input$uz_stype != "All") s <- filter(s, store_type == input$uz_stype)
    s
  })

  #Map: all counties first; pick a county in the filter to zoom to its ZIPs and stores, or double-click a county for the pop-up

  output$uz_back <- renderUI(if (input$uz_county != "All") actionButton("uz_back_btn", "← All of Iowa", class = "btn-sm btn-primary me-2"))
  observeEvent(input$uz_back_btn, updateSelectInput(session, "uz_county", selected = "All"))

  output$uz_map_title <- renderText(if (input$uz_county == "All") "Sales gap by county (double-click a county to see its stores)" else
                                      paste("Sales gap by ZIP in", counties$county[counties$county_fips == input$uz_county], "County, with stores"))
  output$uz_map_sub <- renderText(if (input$uz_county == "All") "Darker red = larger % of expected litres missing. Numbers = top ZIPs to promote in. Click a county for its numbers; double-click it to open its stores." else
                                    "Darker red = larger % missing. Grey = people but no store. Dot colour = store type, bigger dot = more sales. Orange numbers = top ZIPs to promote in. Double-click the map for the county's store list. Use \"All of Iowa\" to go back.")

  #Store type colours (cool colours, so they stand out on the red ZIP areas)
  type_cols <- c("Convenience / Gas" = "#0072B2", "Grocery" = "#009E73", "Liquor / Tobacco" = "#6A3D9A",
                 "Other / Independent" = "#7F7F7F", "Pharmacy" = "#56B4E9", "Mass / Club" = "#CC79A7")

  pal <- colorBin("YlOrRd", domain = c(0, 1), bins = c(0, 0.05, 0.10, 0.20, 0.30, 0.40, 1.0001))
  gap_popup <- \(df, title) paste0("<b>", title, "</b><br>",
                                   "Adults 21+: ", format(df$adults_21, big.mark = ","), "<br>",
                                   "Actual so far: ", format(round(df$sel_litres), big.mark = ","), " L (", fmt_money(df$sel_dollars), ")<br>",
                                   "Expected: ", format(round(df$exp_litres), big.mark = ","), " L (", fmt_money(df$exp_dollars), ")<br>",
                                   "Below expected: ", if_else(is.finite(df$pct_below), fmt_pct(pmax(df$pct_below, 0), 1), "–"))

  output$uz_map <- renderLeaflet({
    # wait while County type and County disagree (just after County type changes, the County filter resets to All)
    if (input$uz_county != "All" && input$uz_ctype != "All")
      req(counties$county_type[counties$county_fips == input$uz_county] == input$uz_ctype)
    top_pts <- zip_shapes |> inner_join(uz_top(), by = "zip") |> st_point_on_surface()
    m <- leaflet(options = leafletOptions(doubleClickZoom = FALSE, minZoom = 6)) |>      # double-click opens the county pop-up, so no zoom; minZoom 6: cannot zoom out past the faded area
         addTiles() |>                                                         # OpenStreetMap tiles
         addPolygons(data = iowa_mask, fillColor = "#ffffff", fillOpacity = 0.85, stroke = FALSE)

    if (input$uz_county == "All") {
      shp <- county_shapes |> inner_join(uz_counties(), by = "county_fips")
      m <- m |> addPolygons(data = shp, layerId = ~county_fips, fillColor = ~pal(pmax(pct_below, 0)), fillOpacity = 0.75,
                            color = "#555", weight = 0.6, label = ~paste0(county, ": ", fmt_pct(pmax(pct_below, 0), 1), " below expected"),
                            popup = gap_popup(shp, paste(shp$county, "County")),
                            highlightOptions = highlightOptions(weight = 2, color = "#000"))
    } else {
      s <- uz_store_rows() |>
           mutate(fill  = unname(type_cols[store_type]),
                  size  = 3.5 + 4.5 * sqrt(dollars / max(dollars, 1)),                              # bigger dot = more sales this year
                  popup = paste0("<b>", store_name, "</b> (#", store_number, ")<br>", store_type, " · ", store_status, "<br>",
                                 "Sales so far this year: ", fmt_money(dollars), " · ", format(round(litres), big.mark = ","), " L<br>",
                                 "Expected: ", if_else(is.na(exp_litres), "new in 2026, no 2025 history",
                                                       paste0(format(round(exp_litres), big.mark = ","), " L (", fmt_money(exp_dollars), ")")), "<br>",
                                 "Below expected: ", if_else(is.na(pct_below), "–", fmt_pct(pmax(pct_below, 0), 1))))
      zip_types <- s |>
                   count(zip = store_zip, store_type) |>
                   group_by(zip) |>
                   summarise(types = paste0(n, " ", store_type, collapse = "<br>"))
      shp <- zip_shapes |> inner_join(uz_zips(), by = "zip") |> left_join(zip_types, by = "zip") |>
             mutate(fill = case_when(status == "No store" ~ "#cfcfcf",
                                     stores == 0 | exp_litres == 0 ~ "transparent",
                                     TRUE ~ pal(pmax(pct_below, 0))),
                    types = replace_na(types, "no store"))
      type_legend <- paste0("<div style='background:rgba(255,255,255,.92);padding:4px 8px;border-radius:6px;font-size:11px;line-height:1.35'>",
                            "<b>Store type</b><br>",
                            paste0("<span style='display:inline-block;width:10px;height:10px;border-radius:50%;background:", type_cols,
                                   ";margin-right:6px'></span>", names(type_cols), collapse = "<br>"),
                            "</div>")
      m <- m |>
           addPolygons(data = shp, layerId = ~paste0("zip_", zip), fillColor = ~fill, fillOpacity = 0.7, color = "#fff", weight = 1,
                       label = ~paste("ZIP", zip),
                       popup = paste0(gap_popup(shp, paste0("ZIP ", shp$zip, " · ", shp$status)), "<br><b>Stores:</b><br>", shp$types),
                       highlightOptions = highlightOptions(weight = 2, color = "#000")) |>
           addMapPane("stores", zIndex = 650) |>                                  # stores drawn above the rank numbers
           addCircleMarkers(data = s, lng = ~lng, lat = ~lat, radius = ~size, color = "#ffffff", weight = 2,
                            fillColor = ~fill, fillOpacity = 1, label = ~paste0(store_name, " · ", store_type), popup = ~popup,
                            options = pathOptions(pane = "stores")) |>
           addControl(HTML(type_legend), position = "topright")
    }
    box <- st_bbox(shp)                                                       # zoom to Iowa, or to the chosen county
    m <- m |> fitBounds(box[["xmin"]], box[["ymin"]], box[["xmax"]], box[["ymax"]])
    # orange rank numbers on the top ZIPs; skipped when no ZIP here is below expected (leaflet errors on an empty layer)
    if (nrow(top_pts) > 0) m <- m |>
      addLabelOnlyMarkers(data = top_pts, label = ~as.character(rank),
                          labelOptions = labelOptions(noHide = TRUE, direction = "left", offset = c(-6, -10), textOnly = FALSE,
                                                      style = list("font-weight" = "bold", "font-size" = "11px", "padding" = "0 5px",
                                                                   "background" = "#E69F00", "color" = "#000", "border" = "1px solid #fff")))
    m |>
      addLegend("bottomleft", pal = pal, values = c(0, 1), title = "% below expected",
                labFormat = labelFormat(suffix = "%", transform = \(x) round(100 * x)), opacity = 0.8) |>
      htmlwidgets::onRender("function(el, x){ this.on('dblclick', function(e){ Shiny.setInputValue('uz_map_dbl', {lat: e.latlng.lat, lng: e.latlng.lng}, {priority: 'event'}); }); }")
  })

  #County pop-up: double-click a county (or any place on the map) -> map of the county + its stores; click a store for its details
  uz_pop <- reactiveValues(county = NULL, store = NULL)

  observeEvent(input$uz_map_dbl, {
    sf_use_s2(FALSE)                                                          # county shapes are flat lon/lat
    pt  <- st_sfc(st_point(c(input$uz_map_dbl$lng, input$uz_map_dbl$lat)), crs = st_crs(county_shapes))
    hit <- county_shapes$county_fips[st_intersects(pt, county_shapes, sparse = FALSE)[1, ]]
    sf_use_s2(TRUE)
    if (length(hit) == 0) return()
    uz_pop$county <- hit[1]
    uz_pop$store  <- NULL
    showModal(modalDialog(
      title = textOutput("uz_pop_title", inline = TRUE), size = "xl", easyClose = TRUE, footer = modalButton("Close"),
      div(class = "d-flex flex-wrap gap-3",                                   # side by side on wide screens, stacked on narrow ones
          div(style = "flex: 7 1 380px; min-width: 0", leafletOutput("uz_pop_map", height = "460px")),
          div(style = "flex: 5 1 320px; min-width: 0; height: 460px; overflow: auto", uiOutput("uz_pop_side")))))
  })

  output$uz_pop_title <- renderText(paste(counties$county[counties$county_fips == uz_pop$county], "County"))

  uz_pop_stores <- reactive({
    req(uz_pop$county)
    s <- uz_stores() |>
         filter(county_fips == uz_pop$county) |>
         left_join(zips |> select(store_zip = zip, zip_status = status), by = "store_zip")
    s <- filter(s, store_status == "Active")                                  # open stores only
    arrange(s, desc(dollars))
  })

  uz_pop_box <- reactive(st_bbox(county_shapes[county_shapes$county_fips == uz_pop$county, ]))

  output$uz_pop_map <- renderLeaflet({
    s   <- uz_pop_stores() |> mutate(fill = unname(type_cols[store_type]), size = 5 + 6 * sqrt(dollars / max(dollars, 1)))
    shp <- zip_shapes |> inner_join(uz_zips(), by = "zip") |> filter(zip %in% s$store_zip) |>
           mutate(fill = if_else(exp_litres == 0, "transparent", pal(pmax(pct_below, 0))))
    box <- uz_pop_box()
    leaflet() |>
      addTiles() |>
      addMapPane("sel", zIndex = 700) |>                                       # the clicked store is drawn on top
      addPolygons(data = shp, fillColor = ~fill, fillOpacity = 0.6, color = "#fff", weight = 1, label = ~paste("ZIP", zip)) |>
      addPolygons(data = county_shapes[county_shapes$county_fips == uz_pop$county, ], fill = FALSE, color = "#333", weight = 2) |>
      addCircleMarkers(data = s, lng = ~lng, lat = ~lat, layerId = ~store_number, radius = ~size, color = "#fff", weight = 1.5,
                       fillColor = ~fill, fillOpacity = 1, label = ~paste0(store_name, " · ", store_type)) |>
      fitBounds(box[["xmin"]], box[["ymin"]], box[["xmax"]], box[["ymax"]]) |>
      addControl(HTML(paste0("<div style='background:rgba(255,255,255,.92);padding:4px 8px;border-radius:6px;font-size:11px;line-height:1.35'><b>Store type</b><br>",
                             paste0("<span style='display:inline-block;width:10px;height:10px;border-radius:50%;background:", type_cols,
                                    ";margin-right:6px'></span>", names(type_cols), collapse = "<br>"),
                             "</div>")), position = "bottomleft")
  })

  #Pick a store from the list or the map; the arrow goes back to the list
  observeEvent(input$uz_pop_pick, {
    uz_pop$store <- as.character(input$uz_pop_pick)
    p <- filter(uz_pop_stores(), as.character(store_number) == uz_pop$store)
    if (nrow(p) == 1) leafletProxy("uz_pop_map") |> setView(p$lng, p$lat, zoom = 14)
  })
  observeEvent(input$uz_pop_map_marker_click, {
    id <- input$uz_pop_map_marker_click$id                                    # the black selected dot has no id: ignore it
    if (!is.null(id)) uz_pop$store <- as.character(id)
  })

  #The clicked store turns black (big dot on top), so it is easy to find; going back removes it
  observeEvent(uz_pop$store, ignoreNULL = FALSE, {
    proxy <- leafletProxy("uz_pop_map") |> clearGroup("sel")
    if (length(uz_pop$store) != 1) return()                                   # nothing picked: filter() would fail
    p <- filter(uz_pop_stores(), as.character(store_number) == uz_pop$store)
    if (nrow(p) == 1)
      proxy |> addCircleMarkers(data = p, lng = ~lng, lat = ~lat, group = "sel", radius = 11, color = "#ffffff", weight = 2.5,
                                fillColor = "#000000", fillOpacity = 1, label = ~store_name, options = pathOptions(pane = "sel"))
  })
  observeEvent(input$uz_pop_back, {
    uz_pop$store <- NULL
    box <- uz_pop_box()
    leafletProxy("uz_pop_map") |> fitBounds(box[["xmin"]], box[["ymin"]], box[["xmax"]], box[["ymax"]])
  })

  output$uz_pop_side <- renderUI({
    s <- uz_pop_stores()
    if (length(uz_pop$store) != 1) {
      return(div(div(class = "chart-sub mb-2", paste0(nrow(s), " stores. Click a store for its details; largest first.")),
                 reactableOutput("uz_pop_list")))
    }
    p <- filter(s, as.character(store_number) == uz_pop$store)
    if (nrow(p) == 0) return(div(actionButton("uz_pop_back", "\u2190 All stores", class = "btn-sm btn-outline-primary"), p("This store is not in the current filter.")))
    top <- store_product |>
           filter(store_number == p$store_number, dollars > 0) |>
           group_by(item_description, category_group) |>
           summarise(dollars = sum(dollars), .groups = "drop") |>
           slice_max(dollars, n = 6, with_ties = FALSE)
    fact <- \(k, v) tags$tr(tags$td(class = "text-muted", k), tags$td(class = "text-end", v))
    div(actionButton("uz_pop_back", "\u2190 All stores", class = "btn-sm btn-outline-primary mb-2"),
        h5(class = "mb-0", p$store_name),
        div(class = "chart-sub mb-2", paste0("#", p$store_number, " \u00b7 ", p$store_city, " \u00b7 ZIP ", p$store_zip)),
        tags$table(class = "table table-sm",
          fact("Store type", p$store_type),
          fact("Status", p$store_status),
          fact("ZIP status", p$zip_status),
          fact("Sales so far this year", paste0(fmt_money(p$dollars), " \u00b7 ", format(round(p$litres), big.mark = ","), " L")),
          fact("Expected", if (is.na(p$exp_litres)) "new in 2026, no 2025 history" else paste0(fmt_money(p$exp_dollars), " \u00b7 ", format(round(p$exp_litres), big.mark = ","), " L")),
          fact("Compared with expected", if (is.na(p$pct_below)) "\u2013" else sprintf("%.0f%% %s", 100 * abs(p$pct_below), if (p$pct_below >= 0) "below" else "above"))),
        div(class = "chart-title mt-2", "Top products here (last 12 months)"),
        tags$table(class = "table table-sm",
                   lapply(seq_len(nrow(top)), \(i) fact(paste0(str_to_title(top$item_description[i]), " (", top$category_group[i], ")"), fmt_money(top$dollars[i])))))
  })

  output$uz_pop_list <- renderReactable({
    d <- uz_pop_stores() |>
         transmute(id = store_number, Store = store_name, Type = store_type, `Sales ($)` = round(dollars),
                   `Vs expected` = if_else(is.na(pct_below), NA_real_, round(-100 * pct_below)))
    reactable(d, compact = TRUE, highlight = TRUE, pagination = FALSE, sortable = TRUE, showSortable = TRUE,
              onClick = htmlwidgets::JS("function(rowInfo){ Shiny.setInputValue('uz_pop_pick', rowInfo.values.id, {priority: 'event'}); }"),
              rowStyle = list(cursor = "pointer"),
              columns = list(id = colDef(show = FALSE), Store = colDef(minWidth = 170),
                             `Sales ($)` = colDef(format = colFormat(prefix = "$", separators = TRUE)),
                             `Vs expected` = colDef(cell = htmlwidgets::JS("function(c){ return c.value == null ? '\u2013' : (c.value > 0 ? '+' : '') + c.value + '%'; }"))))
  })


  output$uz_top_title <- renderText(paste("Top", input$uz_top, "ZIPs to promote in"))

  output$uz_top_chart <- renderEcharts4r({
    d <- uz_top()
    shiny::validate(need(nrow(d) > 0, "No ZIP in this selection is below expected."))
    d <- d |> mutate(label = paste0(rank, ". ZIP ", zip, " (", county, ")")) |> arrange(desc(rank))
    rows <- seq_len(nrow(d))
    e_charts() |>
      e_list(list(
        grid    = list(left = 150, right = 50, top = 10, bottom = 26),
        tooltip = list(trigger = "item"),
        xAxis   = list(type = "value",
                       axisLabel = list(formatter = htmlwidgets::JS("function(v){return v >= 1e6 ? '$' + (v/1e6).toFixed(1) + 'M' : '$' + (v/1000).toFixed(0) + 'K';}"))),
        yAxis   = list(type = "category", data = as.list(d$label)),     # a list, so one ZIP is still an array
        series  = list(
          list(type = "scatter", name = "Actual", symbolSize = 11, itemStyle = list(color = accent),
               data = lapply(rows, \(i) list(round(d$sel_dollars[i]), d$label[i])),
               markLine = list(symbol = "none", silent = TRUE, label = list(show = FALSE),
                               lineStyle = list(color = "#C8C8C8", type = "solid", width = 3),
                               data = lapply(rows, \(i) list(list(coord = list(d$sel_dollars[i], d$label[i])),
                                                             list(coord = list(d$exp_dollars[i], d$label[i])))))),
          list(type = "scatter", name = "Expected (similar areas)", symbolSize = 11, itemStyle = list(color = "#8C8C8C"),
               data = lapply(rows, \(i) list(value = list(round(d$exp_dollars[i]), d$label[i]),
                                             label = list(show = TRUE, position = "right", color = "#C77700", fontWeight = "bold",
                                                          formatter = paste0("-", round(100 * d$pct_below[i]), "%"))))))))
  })

  uz_store_table_data <- reactive({
    uz_store_rows() |>
      filter(!is.na(pct_below), pct_below >= 0.2) |>
      arrange(desc(exp_litres - litres)) |>
      transmute(Store = paste0(store_name, " (#", store_number, ")"),
                Area  = paste0(store_city, ", ", county),
                ZIP   = store_zip,
                `Store type` = store_type,
                `Sales so far ($)` = round(dollars),
                `Expected ($)` = round(exp_dollars),
                `Litres so far` = round(litres),
                `Expected litres` = round(exp_litres),
                `% below expected` = round(100 * pct_below),
                `ZIP status` = zip_status)
  })

  output$uz_store_sub <- renderText({
    all <- uz_store_rows() |> filter(!is.na(pct_below))
    paste0(nrow(uz_store_table_data()), " of ", nrow(all), " stores are 20%+ below expected (Jan–", format(end_date, "%b %Y"),
           "). Biggest gap first.")
  })

  output$uz_store_table <- renderReactable({
    reactable(uz_store_table_data(), searchable = TRUE, pagination = TRUE, defaultPageSize = 25, height = "100%", compact = TRUE, highlight = TRUE,
              sortable = TRUE, showSortable = TRUE, showSortIcon = TRUE,
              columns = list(`Sales so far ($)` = colDef(format = colFormat(prefix = "$", separators = TRUE)),
                             `Expected ($)` = colDef(format = colFormat(prefix = "$", separators = TRUE)),
                             `Litres so far` = colDef(format = colFormat(separators = TRUE)),
                             `Expected litres` = colDef(format = colFormat(separators = TRUE)),
                             `% below expected` = colDef(format = colFormat(suffix = "%")),
                             Store = colDef(minWidth = 200)))
  })

  output$uz_zip_download <- downloadHandler(
    filename = \() "zips_vs_expected.csv",
    content  = \(file) write_csv(uz_zips() |>
                                 select(zip, county, county_type, adults_21, stores, status,
                                        actual_litres = sel_litres, expected_litres = exp_litres,
                                        actual_dollars = sel_dollars, expected_dollars = exp_dollars, pct_below) |>
                                 arrange(desc(pct_below)), file))

  output$uz_store_download <- downloadHandler(
    filename = \() "stores_below_expected.csv",
    content  = \(file) write_csv(uz_store_table_data(), file))
}

shinyApp(ui, server)
