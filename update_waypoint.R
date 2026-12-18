#!/usr/bin/env Rscript
# Install once: install.packages(c('DBI','RSQLite','httr2','jsonlite','dplyr'))
suppressPackageStartupMessages({library(DBI); library(RSQLite); library(httr2); library(jsonlite); library(dplyr)})
ids <- c(hospitals='xubh-q36u', mortality='ynj2-r877', readmissions='632h-zaca')
selected <- list(mortality=c('COMP_HIP_KNEE','Hybrid_HWM','MORT_30_AMI','MORT_30_CABG','MORT_30_COPD','MORT_30_HF','MORT_30_PN','PSI_03','PSI_12'),readmissions=c('EDAC_30_AMI','EDAC_30_HF','Hybrid_HWR','OP_35_ADM','READM_30_AMI','READM_30_COPD','READM_30_HF','READM_30_PN'))
cols <- list(hospitals=c('facility_id','facility_name','citytown','state','lat','lng','address','zip_code','countyparish','telephone_number','hospital_type','hospital_ownership','hospital_overall_rating','hospital_overall_rating_footnote','emergency_services'), measures=c('measure_id','measure_name','measure_direction'),hospital_results=c('facility_id','measure_id','score','compared_to_national','denominator','lower_estimate','higher_estimate','footnote','start_date','end_date','score_raw','evidence_available','number_of_patients','number_of_patients_returned'))
keys <- list(hospitals='facility_id',measures='measure_id',hospital_results=c('facility_id','measure_id','start_date','end_date'))
number <- function(x) {
 x <- as.character(x); x[x %in% c('','NA','Not Available','Not Applicable')] <- NA_character_
 n <- suppressWarnings(as.numeric(x))
 if (any(!is.na(x) & (is.na(n) | !is.finite(n)))) stop('Invalid numeric source value')
 n
}
validate <- function(x, k) {
 if (!nrow(x) || anyNA(x[k]) || any(as.matrix(x[k]) == '') || anyDuplicated(x[k])) stop('Empty table, missing or duplicate keys')
}
fetch <- function(name, folder) {
 offset <- 0L; total <- NULL; pages <- list()
 repeat {
  req <- request(paste0('https://data.cms.gov/provider-data/api/1/datastore/query/',ids[[name]],'/0')) |>
   req_url_query(limit=500,offset=offset,`conditions[0][property]`='state',`conditions[0][value]`='MD',`conditions[0][operator]`='=') |>
   req_timeout(90) |> req_retry(max_tries=4)
  page <- resp_body_json(req_perform(req),simplifyVector=FALSE)
  write_json(page,file.path(folder,paste0(name,'_',offset,'.json')),auto_unbox=TRUE,pretty=TRUE)
  count <- as.integer(page$count)
  if (length(count)!=1 || is.na(count)) stop('Invalid API count')
  if (is.null(total)) total <- count
  if (count != total) stop('API count changed during download; rerun')
  batch <- bind_rows(page$results)
  if (!nrow(batch)) break
  if (anyNA(batch$state) || any(batch$state!='MD')) stop('Unexpected state')
  pages[[length(pages)+1L]] <- batch; offset <- offset+nrow(batch)
  if (offset>=total) break
 }
 result <- bind_rows(pages)
 if (!nrow(result) || nrow(result)!=total) stop('Incomplete API download')
 result
}
prepare <- function(raw, old_h) {
 validate(raw$hospitals,'facility_id')
 results <- list(); measures <- list()
 for (source in names(selected)) {
  x <- raw[[source]]
  if (length(setdiff(selected[[source]],x$measure_id))) stop('Selected measures missing or renamed')
  x <- x[x$measure_id %in% selected[[source]],,drop=FALSE]
  match_h <- match(x$facility_id,raw$hospitals$facility_id)
  if (anyNA(match_h)) stop('Clinical hospital missing from general information')
  x <- x[raw$hospitals$hospital_type[match_h]!='Psychiatric',,drop=FALSE]
  m <- unique(x[c('measure_id','measure_name')]); m$measure_direction <- 'lower'; measures[[source]] <- m
  for (k in setdiff(cols$hospital_results,names(x))) x[[k]] <- NA_character_
  x$score_raw <- x$score
  for (k in c('score','denominator','lower_estimate','higher_estimate')) x[[k]] <- number(x[[k]])
  for (k in c('start_date','end_date')) {
   parsed <- as.Date(x[[k]],format='%m/%d/%Y')
   if (anyNA(parsed) || any(format(parsed,'%m/%d/%Y')!=x[[k]])) stop('Invalid date')
  }
  x$evidence_available <- as.integer(!is.na(x$score))
  results[[source]] <- x[cols$hospital_results]
 }
 r <- bind_rows(results); m <- unique(bind_rows(measures))
 h <- raw$hospitals[raw$hospitals$facility_id %in% r$facility_id,,drop=FALSE]
 h$hospital_overall_rating <- number(h$hospital_overall_rating)
 previous <- match(h$facility_id,old_h$facility_id)
 same <- !is.na(previous)
 for (k in c('address','citytown','state','zip_code')) same <- same & !is.na(h[[k]]) & !is.na(old_h[[k]][previous]) & h[[k]]==old_h[[k]][previous]
 same[is.na(same)] <- FALSE
 h$lat <- ifelse(same,old_h$lat[previous],NA_real_)
 h$lng <- ifelse(same,old_h$lng[previous],NA_real_)
 list(hospitals=h[cols$hospitals],measures=m[cols$measures],hospital_results=r)
}
main <- function() {
 args <- commandArgs(trailingOnly=TRUE)
 if ('--help' %in% args) {
  cat('Rscript update_waypoint.R [--db path/to/waypoint.sqlite] [--check]\n  --offline-dir DIR: test using three named JSON API envelopes\n'); return(invisible(NULL))
 }
 script <- sub('^--file=','',grep('^--file=',commandArgs(),value=TRUE)[1])
 db <- file.path(dirname(normalizePath(script)),'waypoint.sqlite'); check <- FALSE; offline <- NULL
 i <- 1L
 while(i<=length(args)) {
  if (args[i]=='--check') check <- TRUE else if(args[i] %in% c('--db','--offline-dir')) {
   opt <- args[i]; i <- i+1L
   if(i>length(args)) stop('Missing option value')
   if(opt=='--db') db <- args[i] else offline <- args[i]
  } else stop('Unknown option: ',args[i])
  i <- i+1L
 }
 if(!file.exists(db)) stop('Database does not exist: ',db)
 db <- normalizePath(db)
 stamp <- paste0(format(Sys.time(),'%Y%m%dT%H%M%OS6',tz='UTC'),'Z_',Sys.getpid())
 folder <- file.path(dirname(db),'refresh_logs',stamp); dir.create(folder,recursive=TRUE)
 # Download before taking a write lock. Snapshot comparison happens inside the transaction.
 raw <- setNames(lapply(names(ids),function(n) {
  if(is.null(offline)) fetch(n,folder) else bind_rows(fromJSON(file.path(offline,paste0(n,'.json')),simplifyVector=FALSE)$results)
 }),names(ids))
 con <- dbConnect(SQLite(),db,flags=if(check) SQLITE_RO else SQLITE_RW)
 on.exit(dbDisconnect(con),add=TRUE)
 dbExecute(con,'PRAGMA foreign_keys=ON'); dbExecute(con,'PRAGMA busy_timeout=30000')
 dbExecute(con,if(check) 'BEGIN' else 'BEGIN IMMEDIATE')
 committed <- FALSE
 on.exit(if(!committed) try(dbRollback(con),silent=TRUE),add=TRUE,after=FALSE)
 old <- lapply(names(cols),function(t) {
  if(!setequal(dbListFields(con,t),cols[[t]])) stop('Unexpected schema: ',t)
  x <- dbReadTable(con,t)[cols[[t]]]; validate(x,keys[[t]]); x
 }); names(old) <- names(cols)
 fresh <- prepare(raw,old$hospitals); report <- list()
 for(t in names(cols)) {
  x <- fresh[[t]]; y <- old[[t]]; k <- keys[[t]]; validate(x,k)
  common <- inner_join(x,y,by=k,suffix=c('.new','.old'))
  changed_rows <- rep(FALSE,nrow(common))
  for(c in setdiff(cols[[t]],k)) {
   a <- common[[paste0(c,'.new')]]; b <- common[[paste0(c,'.old')]]
   equal <- (is.na(a) & is.na(b)) | (!is.na(a) & !is.na(b) & a==b)
   changed_rows <- changed_rows | !equal
  }
  report[[t]] <- list(added=nrow(anti_join(x,y,by=k)),removed=nrow(anti_join(y,x,by=k)),changed=sum(changed_rows))
 }
 changed <- any(unlist(report)>0)
 report$changed <- changed; report$mode <- if(check) 'check' else 'update'
 report$needs_geocoding <- fresh$hospitals$facility_id[is.na(fresh$hospitals$lat)|is.na(fresh$hospitals$lng)]
 if(changed && !check) {
  backup <- file.path(dirname(db),paste0(tools::file_path_sans_ext(basename(db)),'.backup_',stamp,'.sqlite'))
  # SQLite's backup API includes WAL content; do not copy the database file directly.
  src <- dbConnect(SQLite(),db,flags=SQLITE_RO)
  dest <- dbConnect(SQLite(),backup)
  tryCatch(sqliteCopyDatabase(src,dest),finally={dbDisconnect(dest); dbDisconnect(src)})
  report$backup <- backup
  for(t in c('hospital_results','measures','hospitals')) dbExecute(con,paste('DELETE FROM',t))
  for(t in names(cols)) dbAppendTable(con,t,fresh[[t]])
  if(nrow(dbGetQuery(con,'PRAGMA foreign_key_check'))) stop('Foreign key validation failed')
 }
 dbCommit(con); committed <- TRUE
 write_json(report,file.path(folder,'report.json'),auto_unbox=TRUE,pretty=TRUE)
 cat(toJSON(report,auto_unbox=TRUE,pretty=TRUE),'\n')
 cat(if(changed && !check) 'Database updated successfully.\n' else 'No changes applied.\n')
 cat('Report:',file.path(folder,'report.json'),'\n')
}
tryCatch(main(),error=function(e) {message('FAILED: ',conditionMessage(e),' (uncommitted database changes are rolled back)');quit(status=1)})
