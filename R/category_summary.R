#' Summarise spending by category
#' @export
category_summary <- function(data){
  aggregate(amount ~ category, data, sum)
}
