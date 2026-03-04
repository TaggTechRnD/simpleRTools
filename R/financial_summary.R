#' Financial summary
#' @export
financial_summary <- function(data){

  message(Sys.time(), " : Running financial summary")

  total_spend <- sum(data$amount[data$amount > 0], na.rm = TRUE)
  total_refund <- sum(data$amount[data$amount < 0], na.rm = TRUE)

  category_summary <- aggregate(
    amount ~ category,
    data = data,
    FUN = sum
  )

  top_expenses <- head(
    data[order(-data$amount), ],
    5
  )

  list(
    totals = data.frame(
      total_spend = total_spend,
      total_refund = total_refund,
      net = total_spend + total_refund
    ),
    category_summary = category_summary,
    top_expenses = top_expenses
  )
}

fake_data001 <- data.frame(amount = c(15,45,-15,2))
