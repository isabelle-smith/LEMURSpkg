

#' @title Read-in and lightly clean a Qualtrics CSV.
#'
#' @param full_file_path String: file path to CSV file from Qualtrics. Assumes headers and 2 rows of Qualtrics info are present.
#' @param col_types_spec *Optional.* A list, string, or [readr::cols()] specification of column types. Also accepts `NULL`.
#'    Use [readr::spec_csv()] as a helper. Defaults to character  for all columns.
#' @param unique_id String(s): column(s) corresponding to unique identifier. Must be present in file.
#' @param filter_id Boolean: whether or not to filter out NAs in the `unique_id` column. Defaults to `TRUE`.
#' @param drop_cols *Optional.* String(s): columns to remove. Not required to be present in file.
#' @param num_vars *Optional.* String(s): columns to convert to numeric via [as.numeric()]. Not required to be present in file.
#' @param int_vars *Optional.* String(s): columns to convert to integer via [as.integer()]. Not required to be present in file.
#' @param key_df Data frame with columns `uvmid` and `record_id`; used only if `"uvmid"` is included in `unique_id`.
#'
#' @details
#' Columns assumed present in file: `unique_id`, StartDate, EndDate, Duration (in seconds). Ideally, columns Finished and Progress also exist.
#'
#' Qualtrics columns that are removed: Status, IPAddress, RecipientLastName, RecipientFirstName, RecipientEmail, ExternalReference, LocationLatitude, LocationLongitude, ResponseId, ResponseID, DistributionChannel, UserLanguage.
#'
#' Qualtrics columns that are kept: StartDate, EndDate, Progress, Duration (in seconds), Finished, RecordedDate, SurveyID (if present), and any user-created others.
#'
#' @returns Data frame without columns listed in `drop_cols`, certain Qualtrics columns, and rows that have NA in `unique_id`.
#'
#' @importFrom rlang .data
#' @export
#'
#' @seealso [readr::read_csv()] (also [base::make.names()] and [base::make.unique()]; used for name repair)
#'
#' @examples
#'
#' ## PID
#' df_p <- fn_read_qualtrics_data(LEMURSpkg_example("LEMURS_qualtrics_file_P.csv"),
#'                                unique_id="PID")
#'
#'
#' ## record_id
#' df_r <- fn_read_qualtrics_data(LEMURSpkg_example("LEMURS_qualtrics_file_R.csv"),
#'                                unique_id="record_id")
#'
#'
#' ## uvmid
#'df_u <- fn_read_qualtrics_data(LEMURSpkg_example("LEMURS_qualtrics_file_U.csv"),
#'                               unique_id=c("uvmid","uvmSurveyID"),
#'                               key_df=LEMURSpkg::LEMURS_key_df)
#'


fn_read_qualtrics_data <- function(full_file_path,
                                   col_types_spec=list(.default = "c"),
                                   unique_id,
                                   filter_id=TRUE,
                                   drop_cols=c(),
                                   num_vars=c(),
                                   int_vars=c(),
                                   key_df=NULL) {


  ## ~ ~ ~ ~ ~ ~ ~ << update this manually! >> ~ ~ ~ ~ ~ ~ ~
  possible_unique_ids <- list("PID",
                              "record_id",
                              "uvmid",
                              c("uvmid","uvmSurveyID"))
  ## ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~ ~



  ## file error stop + + + + + + + + + + + + + +
  if ( !file.exists(full_file_path) ) {

    err_message <- paste("[fn_read_qualtrics_data]\n",
                         "file not found:\n",
                         full_file_path,
                         sep="")

    stop(err_message)

  } ## + + + + + + + + + + + + + + + + + + + + +



  ## helper fx(s) _ _ _ _ _ _ _ _ _ _ _ _ _ _

  ## post: https://www.reddit.com/r/rstats/s/NSb2eg6Cj5
  ## comment: https://www.reddit.com/r/rstats/comments/16vbzaf/comment/k2r6a4q/
  ## monad: https://youtu.be/bK-Tz-GLfOs?si=gSY2lh9CJQ2VMDTI

  do_if <- function(df, cond, f){
    if(cond) f(df) else df
  }

  ## _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _ _



  ## column names only...
  df_names <- readr::read_csv(full_file_path,
                              col_names = FALSE,
                              n_max = 1,
                              progress = FALSE,
                              show_col_types = FALSE) |> as.vector(mode="character")



  ## stop for `unique_id` values + + + + + + + + + + + + + + + + + + + + +

  if( !(list(unique_id) %in% possible_unique_ids) ) { stop("ERROR: function cannot accept `unique_id` value") }

  if( !all(unique_id %in% df_names) ) { stop("ERROR: `unique_id` column(s) missing from file") }

  ## + + + + + + + + + + + + + + + + + + + + + + + + + + + + + + + + + + +


  ## checking if row #s needed:
  if ( "orig_row_num" %in% df_names ) {
    add_row_num <- FALSE

  } else {
    add_row_num <- TRUE
  }



  ## full dataframe...
  df <- readr::read_csv(full_file_path,
                        col_names = df_names, ## column names from above
                        skip = 3,
                        name_repair = ~make.unique(make.names(.x, unique = FALSE), sep="_"), ## anonymous function on `.x`
                        col_types = col_types_spec,
                        progress = FALSE,
                        show_col_types = FALSE) |>


    ## drop columns (Qualtrics info) {all}
    dplyr::select(-dplyr::any_of( c("Status", "IPAddress",                              ## kept: StartDate, EndDate, Progress,
                                    "RecipientLastName", "RecipientFirstName",          ##       Duration (in seconds), Finished,
                                    "RecipientEmail", "ExternalReference",              ##       RecordedDate, SurveyID
                                    "LocationLatitude", "LocationLongitude",            ##
                                    "ResponseId", "ResponseID",                         ##
                                    "DistributionChannel", "UserLanguage") )) |>        ## also: uvmid, uvmSurveyID / PID / SC0, Score / etc.


    ## rename to remove spaces/parentheses {all}
    dplyr::rename(dplyr::any_of( c(Duration = "Duration..in.seconds.") )) |>


    ## drop any other columns:
    do_if(length(drop_cols) > 0,
          function(df) dplyr::select(df, -dplyr::any_of(drop_cols)) ) |>


    ## change listed columns types:
    do_if(length(num_vars) > 0,
          function(df) dplyr::mutate(df, dplyr::across(.cols=dplyr::any_of(num_vars), .fns=as.numeric)) ) |>
    do_if(length(int_vars) > 0,
          function(df) dplyr::mutate(df, dplyr::across(.cols=dplyr::any_of(int_vars), .fns=as.integer)) ) |>


    ## change date columns from strings to POSIXct {all}:
    dplyr::mutate(DateSt = as.POSIXct(.data$StartDate, format="%Y-%m-%d %H:%M:%S"),
                  DateEn = as.POSIXct(.data$EndDate, format="%Y-%m-%d %H:%M:%S"),
                  .keep="unused") |>


    ## make column of day (without time):
    dplyr::mutate(DaySt = as.Date(.data$DateSt, format="%Y-%m-%d %H:%M:%S"),
                  DayEn = as.Date(.data$DateEn, format="%Y-%m-%d %H:%M:%S")) |>


    ## move columns to the left-hand side:
    dplyr::relocate(dplyr::any_of( c("DateSt", "DateEn", "DaySt", "DayEn",
                                     "Finished", "Progress", "Duration") )) |>


    ## renaming {PID}:
    do_if( all(unique_id=="PID"),
          function(df) dplyr::rename(df, record_id=.data$PID) ) |>


    ## filter out id NAs {PID or record_id}:
    do_if( ( filter_id==TRUE & all((unique_id=="PID") | (unique_id=="record_id")) ),
          function(df)  dplyr::filter(df, dplyr::if_any(dplyr::matches("^record_id$"), ~!is.na(.x))) ) |>


    ## move columns to the front of the dataframe {PID or record_id}:
    do_if( all((unique_id=="PID") | (unique_id=="record_id")),
          function(df)  dplyr::relocate(df, dplyr::any_of( c("record_id") )) ) |>


    ## filter out NAs {uvmSurveyID}:
    do_if( ( filter_id==TRUE & any(unique_id=="uvmSurveyID") ),
           function(df) dplyr::filter(df, !is.na(.data$uvmSurveyID)) ) |>


    ## filter out NAs {uvmSurveyID}:
    do_if( ( filter_id==TRUE & any(unique_id=="uvmid") ),
           function(df) dplyr::filter(df, !is.na(.data$uvmid)) ) |>

    ## filter, add, and move {uvmid}:
    do_if( any(unique_id=="uvmid"),
          function(df) {

            df |>

              dplyr::filter( !is.na(.data$uvmid) ) |>                                     ## filter out `uvmid` NAs

              dplyr::left_join(y=key_df, by="uvmid") |>                                   ## add `record_id` (left_join keeps all rows in `df`)

              dplyr::relocate(dplyr::any_of( c("uvmSurveyID", "uvmid", "record_id") ))    ## move columns to the front of the dataframe

          } ) |>

    do_if(add_row_num==TRUE,
          function(df) dplyr::mutate(df, orig_row_num = dplyr::row_number(), .before=1) )



  ## return value + + + + + + + + + + + + + +

  return(as.data.frame(df))

  ## + + + + + + + + + + + + + + + + + + + + +


}

