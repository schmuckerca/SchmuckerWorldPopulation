#' Create a Population Graph for a Country
#'
#' This function takes WorldPopulation data and country_name as an input name and returns the
#' population against time graph for that country. Population is on the y axis and Year is on the x axis.
#'
#' @import From ggplot2 ggplot aes geom_line labs theme element_text
#' @import From dplyr filter
#' @import from maggritr %>%
#'
#' @param WorldPopulation, A dataframe with country population data from 1950-2020. There are
#' three columns; Year, Country, and Population.
#'
#' @param country_name, The name of the country to include in the population graph
#'
#' @return Line graph of that selected country with population over time (1950-2020)
#'
#' @examples
#' CountryPopulation(WorldPopulation, "Burundi")
#'
#' @export
CountryPopulation <- function(WorldPopulation, country_name) {

  if(!country_name %in% WorldPopulation$Country) {
    stop("Error, Country Not Found in WorldPopulation Data")
  }

  graph <- ggplot2::ggplot(
    dplyr::filter(WorldPopulation,
                  Country %in% country_name),
                  ggplot2::aes(x = Year, y = Population)) +
    ggplot2::geom_line() +
    ggplot2::labs(
      title = paste("Population of", country_name),
      x = "Year",
      y = "Population") +
    ggplot2::theme(plot.title = ggplot2::element_text(size = 10))

  return(graph)
}

