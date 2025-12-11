#' Get DataFrame Structure Summary
#'
#' Creates a safe summary of a dataframe's structure without exposing any actual data values.
#' Shows column names, data types, and for factors, the number of levels (but not the level names).
#'
#' @param df A data frame to summarize
#'
#' @return A data frame with columns:
#' \itemize{
#'   \item column_name: Name of each column in the input dataframe
#'   \item class: The primary class of each column (e.g., "numeric", "character", "factor", "Date")
#'   \item type: The underlying storage type (e.g., "double", "integer", "character")
#'   \item n_levels: For factor columns, the number of levels; NA for non-factor columns
#' }
#'
#' @examples
#' # Get structure of a dataframe without exposing data
#' get_df_structure(mtcars)
#' 
#' # Use output to share dataframe structure safely
#' my_structure <- get_df_structure(my_sensitive_data)
#' print(my_structure)
#'
#' @export
get_df_structure <- function(df) {
  data.frame(
    column_name = names(df),
    class = sapply(df, function(x) class(x)[1]),
    type = sapply(df, typeof),
    n_levels = sapply(df, function(x) if(is.factor(x)) nlevels(x) else NA),
    row.names = NULL
  )
}