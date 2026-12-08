#' Graph of Population by Country and Year
#'
#' Takes one or more country names and returns a line graph of population
#' from 1950 to 2020. Each country is shown in its own panel, arranged in
#' two columns, with its own y-axis scale.
#'
#' @param country_name A character vector of one or more country names
#'   matching the `Country` column of `worldpop_clean`.
#' @return A `ggplot` object showing population (in thousands) over time,
#'   with one panel per country.
#'
#' @examples
#' # Single country
#' CountryPopulation("United States")
#'
#' # Compare several countries in a grid of panels
#' CountryPopulation(c("United States", "United Kingdom",
#'                     "Russian Federation", "China"))
#'
#' # The result is a ggplot, so it can be customized
#' CountryPopulation("Brazil") + ggplot2::ggtitle("Brazil")
#'
#' @importFrom dplyr filter %>%
#' @import ggplot2
#' @export
CountryPopulation <- function(country_name) {
  ggplot(data = WorldPopulation %>% filter(Country %in% country_name),
         aes(x = Year, y = Population, color = Country)) +
    geom_line(linewidth = 1) +
    facet_wrap(~ Country, ncol = 2, scales = "free_y") +
    labs(title = "Population Growth from 1950 to 2020",
         x = "Year",
         y = "Population (thousands)") +
    theme_minimal() +
    theme(plot.title = element_text(hjust = 0.5))
}
