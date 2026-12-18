# Run from the edgebuildings checkout with Rscript inst/floorspace.R [version].
library(mredgebuildings)
library(dplyr)
pkgload::load_all()

args <- commandArgs(trailingOnly = TRUE)
version <- if (length(args)) args[[1]] else "2.12_highres_FS"
scenarios <- paste0("SSP", 1:5)

# Load country-level drivers in the format expected by EDGE-B.
readDriver <- function(type, ...) {
  data <- as.data.frame(calcOutput(type, ..., aggregate = FALSE))
  transmute(data,
            region = as.character(Region),
            period = as.integer(as.character(Year)),
            variable = as.character(Data1),
            value = Value)
}

history <- readDriver("FloorspacePast")
coefficients <- readDriver("FloorspacePast", returnPars = TRUE)
surface <- readDriver("Surface") %>% transmute(region, variable = "surface", value)
population <- readDriver("Population", scenario = "SSPs")
gdpInput <- readDriver("GDP", scenario = "SSPs", average2020 = FALSE)

# Each country inherits the scenario settings of its EDGE region.
config <- readConfig(config = "inst/config/config_remind.csv",
                     default = "inst/config/default.csv",
                     regiongroups = "inst/config/region_groups.csv",
                     subtype = "scenario")
regions <- buildRegionalMapping()
countries <- data.frame(EDGE_EUR_ETP = regions$iso)

toCountries <- function(settings) {
  index <- match(regions$EDGE_EUR_ETP, settings$region)
  stopifnot(!anyNA(index))
  mutate(settings[index, ], region = regions$iso)
}

projectFloorspace <- function(scen) {
  cfg <- config[scen, , drop = FALSE]
  assumptions <- toCountries(buildScenInput(cfg, "scen_assump", regions))
  speeds <- toCountries(buildScenInput(cfg, "scen_assump_speed", regions))

  # Only regional overrides need expansion. Scalar settings apply everywhere.
  for (parameter in c("gdpBoost", "floorspaceCap")) {
    setting <- cfg[[parameter]][[1]]
    if (is.data.frame(setting)) cfg[[parameter]][[1]] <- toCountries(setting)
  }

  pop <- population %>%
    filter(variable == scen, between(period, min(history$period), 2100)) %>%
    mutate(scenario = scen, variable = "pop")
  gdp <- gdpInput %>%
    filter(variable == scen, period %in% pop$period) %>%
    mutate(scenario = scen, variable = "gdp") %>%
    getGDP(config = cfg, regionmap = countries)

  # Follow calcDensity for countries with zero recorded surface area.
  density <- getDensity(pop = pop, surface = surface)
  valid <- is.finite(density$value)
  density$value[!valid] <- mean(density$value[valid])

  getFloorspace(config = cfg, floorspacePast = history, floorspaceCoefs = coefficients,
                gdppop = getGDPpop(pop, gdp), density = density, pop = pop,
                regionmap = countries, scenAssump = assumptions, scenAssumpSpeed = speeds)
}

# Export only absolute floorspace using the standard REMIND variable names.
reporting <- read.csv("inst/reporting/mappings/remind.csv") %>%
  filter(startsWith(reportingVariable, "floorspace"))

output <- bind_rows(lapply(scenarios, projectFloorspace)) %>%
  inner_join(reporting, by = c("variable" = "edgeVariable")) %>%
  select(scenario, region, variable = reportingVariable, period, value)

directory <- file.path(getConfig("sourcefolder"), "EdgeBuildings", version)
dir.create(directory, recursive = TRUE, showWarnings = FALSE)
write.csv(output, file.path(directory, "EDGE_buildings.csv"), row.names = FALSE)
