#' Country Population Growth Plot
#'
#' This function takes a country name as input and generates a plot
#' showing the population growth of that country from 1950 to 2020 using the WorldPopulation dataset.
#'
#' @param country_name A string that specifies the name of the country for which to display population growth.
#'
#' @return A plot of the population growth of the specified country from 1950 to 2020.
#'
#' @examples
#' CountryPopulation("China")
#' CountryPopulation("Germany")
#'
#' @import ggplot2
#' @import dplyr
#' @import magrittr
#' @export
CountryPopulation <- function(country_name) {
  if (!(country_name %in% WorldPopulation$Country)) {
    stop("Country not found in the dataset.")
  }

  ggplot(data = WorldPopulation %>% filter(Country == country_name),
         aes(x = Year, y = Population)) +
    geom_line(color = "black", linewidth = 1) +
    labs(title = paste("Population Growth of", country_name, "(1950-2020)"),
         x = "Year", y = "Population") +
    theme_minimal() +
    theme(plot.title = element_text(hjust = 0.5, size = 12, face = "bold"),
          axis.title.x = element_text(size = 12, margin = margin(t = 15)),
          axis.title.y = element_text(size = 12, margin = margin(r = 15)),
          panel.grid.major= element_blank(),
          panel.grid.minor = element_blank(),
          axis.line = element_line(color = "black"))
}

