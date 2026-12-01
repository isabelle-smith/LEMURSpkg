
---
title: "Possible Functions"
author: "Isabelle Smith"
output:
  word_document: default
  pdf_document: default
  html_document: default
---

&nbsp;

devtools::install_github("isabelletsmith/LEMURSpkg")

```
data_function <-function(df, vartype=c("a","b")){
    
    do_if <- function(df, cond, f){
        if(cond) f(df) else df
    }
    
    
    df |>
        
        mutate(varC = .data$varA + .data$varB) |>
        
        do_if(vartype == "a",
              function(df) {
                  
                  df |>
                      filter(!is.na(.data$varA)) |>
                      relocate(varA, varC)
              }) |>
        
        do_if(vartype == "b",
              function(df) relocate(df, varB, varC)
              ) |>
        
        dplyr::filter(!is.na(.data$id_col))
}
```

## CASEMAKER

used: p1  

```
## GOAL: survey sections with missing timestamps become NAs

casemaker <- function(prefix){
 
  case <- glue("across(starts_with('{prefix}') & !ends_with('_timestamp'),
               ~case_when(is.na(`{prefix}_timestamp`)~NA, TRUE~.))")
  
  return(list(parse_expr(case)))
  
}
```





&nbsp;

## P3 FIND DUPLICATES

used: p3

```
p3df_find_duplicates <- function(df) {
  
  if (length(unique(df$uvmSurveyID))==1){ ## only 1 SurveyID value
    
    ## finding duplicated IDs
    df_di <- df |>
      count(uvmid, record_id) |>
      filter(n>1) |>
      mutate(di = uvmid)
    
    ## keeping only the duplicated IDs
    df_dr <- df[df$uvmid %in% df_di$di,]
    
    
  } else { ## multiple SurveyID values
    
    ## finding duplicated survey/uvmid combinations
    df_di <- df |>
      group_by(uvmSurveyID) |>
      count(uvmid, record_id) |>
      filter(n>1) |>
      ungroup() |>
      mutate(di = paste(uvmSurveyID, uvmid, sep="_"))
    
    ## keeping only the duplicated combinations
    df_dr <- df[paste(df$uvmSurveyID, df$uvmid, sep="_") %in% df_di$di,]
    
    
  }
  
  ## sorting/ordering the rows
  df_dr_s <- df_dr |>
    arrange(uvmSurveyID, record_id, uvmid, desc(Finished), desc(Progress), desc(Duration))
  
  ## returning the final dataframe
  return(df_dr_s)
  
}
```





&nbsp;

##  READING IN DATA

1. made `fn_read_qualtrics_data` [2026.07.13]

2. do I want `fn_output_qualtrics_data`? [below]

```
#
# assign(paste0("p0df_", p3_names[i],"_0"),       ## assign df
#        df)
#
# p0df_0_list[[i]] <- df                          ## append to list
#
#
# nm <- names(df)
#
# assign(paste0("nm_", p0_names[i]),              ## names array
#        nm)
# assign(paste0("nm_", p0_names[i], "_txt"),      ## text names array
#        grep("(_TEXT)$", nm, value=TRUE))
#
```

3. SCRATCH:

p3 version

```
for (i in 1:length(p3_files)){

  df <- read.csv(paste0(path_to_masswearables,
                        path_to_phase3,
                        "raw/",
                        p3_files[i])) |>
    slice(-c(1,2)) |>                                                      ## drop rows 1+2 (Qualtrics info)
    
    filter(uvmid!="" & !is.na(uvmSurveyID)) |>                             ## drop rows where uvmid="" (NAs) or uvmSurveyID=NA
    
    select(-c(Status, IPAddress,                                           ## drop columns (Qualtrics info)
              RecipientLastName, RecipientFirstName,
              RecipientEmail, ExternalReference,                           ## kept:
              LocationLatitude, LocationLongitude,                         ##       StartDate, EndDate, Progress, Duration..in.seconds., Finished,
              DistributionChannel, UserLanguage)) |>                       ##       RecordedDate, ResponseId, ResponseID, SurveyID, uvmid, uvmSurveyID
    
    mutate(across(.cols=all_of(numvars_allp3), .fns=as.numeric)) |>        ## change listed columns to numeric (from string)
    
    mutate(DateSt=as.POSIXct(StartDate, format="%Y-%m-%d %H:%M:%S"),       ## change date columns from strings to POSIXct
           DateEn=as.POSIXct(EndDate, format="%Y-%m-%d %H:%M:%S"),
           .keep="unused") |>
    
    rename(Duration=`Duration..in.seconds.`) |>                             ## rename column to remove periods
    
    full_join(record_to_uvm_id_df, by=join_by(uvmid)) |>                    ## adding `record_id` (full_join keeps all rows)
    
    relocate(c(uvmSurveyID, record_id, uvmid,                               ## move columns to the front of the dataframe
               DateSt, DateEn,
               Finished, Progress, Duration))
  
  
  ## output:
  assign(paste0("p3df_", p3_names[i],"_0"),       ## assign df
         df)
  
  p3df_0_list[[i]] <- df                          ## append to list
  
  
  nm <- names(df)
  
  assign(paste0("nm_", p3_names[i]),              ## names array
         nm)
  assign(paste0("nm_", p3_names[i], "_txt"),      ## text names array
         grep("(_TEXT)$", nm, value=TRUE))
  
  
}
```

p4 version
```
for (i in 1:length(p4_files)){
  
  df <- read.csv(paste0(path_to_masswearables,
                        path_to_phase4,
                        "raw/",
                        p4_files[i])) |>
    
    slice(-c(1,2)) |>                                                      ## drop rows 1+2 (Qualtrics info)
    
    filter(PID!="") |>                                                     ## drop rows where PID="" (NAs)
    
    select(-c(Status, IPAddress,                                           ## drop columns (Qualtrics info)
              RecipientLastName, RecipientFirstName,
              RecipientEmail, ExternalReference,                           ## kept:
              LocationLatitude, LocationLongitude,                         ##       StartDate, EndDate, Progress, Duration..in.seconds., Finished,
              DistributionChannel, UserLanguage)) |>                       ##       RecordedDate, ResponseId, ResponseID, SurveyID, PID
    
    mutate(DateSt=as.POSIXct(StartDate, format="%Y-%m-%d %H:%M:%S"),       ## change date columns from strings to POSIXct
           DateEn=as.POSIXct(EndDate, format="%Y-%m-%d %H:%M:%S"),
           .keep="unused") |>
    
    rename(record_id=PID,                                                  ## rename columns (for clarity & to remove periods)
           Duration=`Duration..in.seconds.`) |>
    
    mutate(across(.cols=all_of(numvars_allp4), .fns=as.numeric)) |>        ## change listed columns to numeric (from string)
    
    relocate(c(record_id, DateSt, DateEn,                                  ## move columns to the front of the dataframe
               Finished, Progress, Duration))
  
  
  ## output:
  assign(paste0("p4df_", p4_names[i],"_0"),       ## assign df
         df)
  
  
  p4df_0_list[[i]] <- df                          ## append to list
  p4df_r_list[[i]] <- unique(df$record_id)        ## record_id
  
  
  nm <- names(df)
  
  assign(paste0("nm_", p4_names[i]),              ## names array
         nm)
  assign(paste0("nm_", p4_names[i], "_txt"),      ## text names array
         grep("(_TEXT)$", nm, value=TRUE))
  
  
}
```






&nbsp;

## OLD num_to_hex

```
fn_num_to_hex <- function(num) {

  ## checking . . . . . . . . . . . . . . . . . . . . . . . . . . . .

  if (typeof(num) != "integer") { num <- as.integer(floor(num + 0.5)) }

  if (num <= 0) { return(NA_character_) }

  ## function . . . . . . . . . . . . . . . . . . . . . . . . . . . .

  hex <- ""

  while (num > 0) {
    num <- num - 1
    r <- num %% 26
    hex <- paste0(LETTERS[r + 1], hex)
    num <- num %/% 26
  }

  return(hex)

}
```






&nbsp;

## keep_one_attempt EX1

```
set.seed(777)
xdf = data.frame(letter=sample(LETTERS[1:3], 20, replace=T),
                 number=1:20,
                 values=sample(1:5, 20, replace=T, prob=c(1,2.5,3.5,2,1)/10))

hist(xdf$values, breaks=0:5,cex.main = 1,
     main=expression(paste("Distribution of variable `",
                           bold(values),
                           "` from dataframe `",
                           bold(xdf),
                           "`.")),
     xlab="Values", ylab="Count")

xdf_keep <- xdf |>
    group_by(letter) |>
    arrange(number) |>
    mutate(keep_one = if_else(row_number() == 1, 1L, 0L)) |>
    ungroup()

xdf_edit <- xdf |>
    arrange(number) |>
    distinct(letter, .keep_all=T)

```






&nbsp;

## keep_one_attempt EX2

```
set.seed(777)
xdf1 <- data.frame(var1=sample(c(LETTERS, NA_character_), 15),
                   var2=1:15)
xdf2 <- xdf1
xdf3 <- data.frame(var1=sample(c(LETTERS, NA_character_), 15),
                   var2=1:15)
```






&nbsp;

## keep_one_attempt ONE

```
edit_df <- df |>
      dplyr::arrange(!!!rlang::parse_exprs(date_col)) |>
      dplyr::distinct(!!!rlang::parse_exprs(group_col), .keep_all=T)
```






&nbsp;

## keep_one_attempt TWO

```
edit_df <- df |>
    dplyr::group_by(!!!rlang::parse_exprs(group_col)) |>
    dplyr::arrange(!!!rlang::parse_exprs(date_col)) |>
    dplyr::mutate(firstbydate = dplyr::row_number() == 1) |>
    dplyr::ungroup() # |>
    # dplyr::arrange(!!!rlang::parse_exprs(id_cols), !!!rlang::parse_exprs(date_col))
```






&nbsp;

## OLD equal_with_na

```
fn_equal_with_na <- function(x1, x2){

  if (is.na(x1) && is.na(x2)) return(TRUE)

  if (is.na(x1) || is.na(x2)) return(one_na_eq)

  return(x1 == x2)
  
}
```






&nbsp;

## NEXT













