# Iowa Liquor Sales Dashboard

DATA 6200 final project: an R Shiny dashboard for spirits Key Account Managers in Iowa.

**Live app:** [https://jds190424.shinyapps.io/iowa-liquor-dashboard/]

## Requirements

- R 4.3 or newer (we used R 4.6.2)
- Packages:

```r
install.packages(c("tidyverse", "sf", "readxl", "httr2", "tigris", "jsonlite",
                   "shiny", "bslib", "echarts4r", "leaflet", "reactable"))
```

- A free BLS API key (for the unemployment data). Put it in your `.Renviron` file as
  `BLS_KEY=your_key_here`, then restart R. Do not type the key into the script.

## How to run

1. Put `iowa_dashboard.R` in a folder and set that folder as the working directory.
2. Run the whole script: in RStudio, open `iowa_dashboard.R` and click **Source** (top right of the editor), or press Ctrl + Shift + S.

The first run downloads and cleans the raw data, which takes about 15 minutes. After that, the dashboard opens on its own.

## AI usage

We used Claude while building the dashboard. The logic of the project is our own: the data pre-processing, the questions each page answers, the choice of features and filters, and the design decisions were all made by our group.

AI was used mainly to improve the visuals and to help with debugging:

- **Charts and layout:** improving the features for charts such as dotted guide line for two line charts on top of each other for better comparision and writing the CSS that styles the page layout.
- **Debugging:** finding and fixing errors, such as the blank page that appeared when the County and County type filters did not match. AI helped us link the two filters so that only valid combinations can be picked.
- **Deployment:** our full script gave errors on shinyapps.io, because it downloads and processes the raw data when it starts. AI helped us split the same code into a data part (`build_data.R`, which saves small ready-made tables) and an app part (`deploy/app.R`, which only reads those tables), and walked us through the `rsconnect` steps to publish it. The app logic did not change; it was only split so it could be hosted.

We reviewed and tested all AI-assisted code ourselves.
