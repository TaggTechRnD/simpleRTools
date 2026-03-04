#' Financial summary
#' @export
financial_summary <- function(data){

  message(Sys.time(), " : Running financial summary")

  total_spend <- sum(data$amount[data$amount > 0], na.rm = TRUE)
  total_refund <- sum(data$amount[data$amount < 0], na.rm = TRUE)

  data.frame(
    total_spend = total_spend,
    total_refund = total_refund,
    net = total_spend + total_refund
  )

}
