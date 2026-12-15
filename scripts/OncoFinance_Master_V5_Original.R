# OncoFinance V5 — Scientific Validation Edition (all R; source once)
# Bacem Saada / Ghazoua Ouerghi / Dhekra Ben Amara
# V5 is a NEW isolated snapshot. Old runs, old handoffs and raw files are retained.
# This file contains the master + COVID + advanced + robustness modules.
local({
V5_PROJECT <- 'D:/Papers/2027/OncoFinance_Q1'
V5_ROOT <- file.path(V5_PROJECT,'V5_validation')
if(!dir.exists(V5_PROJECT))stop('Existing OncoFinance project not found: ',V5_PROJECT)
# Before copying, pin previous successful V4.1 run (not any V5 output).
old <- sort(list.dirs(file.path(V5_PROJECT,'runs'),recursive=FALSE,full.names=TRUE),decreasing=TRUE)
old <- old[vapply(old,function(x)all(file.exists(file.path(x,c('01_data/economic_panel_D.csv','01_data/fda_annotated.csv','02_audit/source_manifest.csv')))),logical(1))]
V5_OLD_RUN <- if(length(old))old[1]else ''
for(d in c('00_raw','07_review'))dir.create(file.path(V5_ROOT,d),recursive=TRUE,showWarnings=FALSE)
# Copy only absent source files; never overwrite old or V5 cached files.
copy_absent <- function(from,to){
 fs<-list.files(from,recursive=TRUE,full.names=FALSE,all.files=FALSE)
 for(f in fs){src<-file.path(from,f);dst<-file.path(to,f);if(!file.exists(dst)){dir.create(dirname(dst),recursive=TRUE,showWarnings=FALSE);if(!file.copy(src,dst))stop('Cache copy failed: ',src)}}
}
copy_absent(file.path(V5_PROJECT,'00_raw'),file.path(V5_ROOT,'00_raw'))
# Retain review evidence already recorded by the authors, without treating it as new.
for(n in c('biomarker_review.csv','other_fda_review.csv')){
 f<-file.path(V5_PROJECT,'07_review',n);g<-file.path(V5_ROOT,'07_review',n)
 if(file.exists(f)&&!file.exists(g))stopifnot(file.copy(f,g))
}
for(part in c('D','B')){
 f<-file.path(V5_PROJECT,'07_review',paste0('link_review_V4_',part,'.csv'));g<-file.path(V5_ROOT,'07_review',paste0('link_review_V5_',part,'.csv'))
 if(file.exists(f)&&!file.exists(g))stopifnot(file.copy(f,g))
}
# Master is executed in its own environment to avoid name collisions with add-ons.
cat('\n===== V5 MASTER =====\n')
local({
# =============================================================================
# ONCOFINANCE | Q1-oriented reproducible research pipeline | v5.0 (formulation-aware validation; provisional)
# Bacem Saada / Ghazoua Ouerghi / Dhekra Ben Amara (proposed research team)
# Run in RStudio with Source, or Rscript OncoFinance_Master.R
# No API key, sequencing data, or paid database required for primary analysis.
# All outputs are research drafts until source/cohort/linkage review is complete.
# =============================================================================

# 00. CONFIGURATION -----------------------------------------------------------
CFG <- list(
  root = V5_ROOT,
  years = 2020:2024,
  cutoff = as.Date('2026-12-09'), # fixed follow-up cutoff, not today's date
  refresh = FALSE,              # reuse immutable cached inputs; TRUE makes a new snapshot
  chembl = TRUE,                # optional current pharmacology; failures do not block economics
  part_b = TRUE,                # secondary HCPCS audit; separate from Part D
  bootstrap_B = 500L,           # product-cluster bootstrap, descriptive model uncertainty
  seed = 20261209L,
  min_events = 30L,             # screening threshold, not a sample size calculation
  manual_cms_d = '',            # optional path to identical official CMS CSV if download fails
  manual_cms_b = '',
  cms_b_url = '',               # optional official annual 2024 CSV override
  include_tiff = TRUE,          # include all figure formats in handoff
  review_signed = FALSE         # only change after independent author review, never just to bypass gates
)
if(getRversion() < '4.1.0') stop('R 4.1 or newer is required; R 4.4+ recommended.')
options(timeout = 300, stringsAsFactors = FALSE, repos = c(CRAN='https://cloud.r-project.org'))
stopifnot(CFG$cutoff >= as.Date(paste0(max(CFG$years),'-12-31')),identical(CFG$years,2020:2024))
set.seed(CFG$seed)
PKG <- c('dplyr','tidyr','purrr','stringr','readr','tibble','rvest','xml2','httr2',
         'jsonlite','digest','ggplot2','scales','survival','broom','writexl','zip')
missing_pkgs <- setdiff(PKG, rownames(installed.packages()))
if(length(missing_pkgs)) install.packages(missing_pkgs, dependencies = NA)
missing_pkgs <- PKG[!vapply(PKG, requireNamespace, logical(1), quietly=TRUE)]
if(length(missing_pkgs)) stop('Missing packages: ', paste(missing_pkgs, collapse=', '))
suppressPackageStartupMessages(invisible(lapply(PKG, library, character.only=TRUE)))
`%||%` <- function(a,b) if(is.null(a) || length(a)==0) b else a
if(CFG$refresh) CFG$root <- paste0(CFG$root,'_snapshot_',format(Sys.time(),'%Y%m%d_%H%M%S'))
RUN_ROOT <- file.path(CFG$root,'runs',paste0(format(Sys.time(),'%Y%m%d_%H%M%S'),'_',Sys.getpid()))
D <- function(x) if(grepl('^(00_raw|07_review)(/|$)',x)) file.path(CFG$root,x) else file.path(RUN_ROOT,x)
for(x in c('00_raw','01_data','02_audit','03_tables','04_figures','05_models','06_report','07_review')) dir.create(D(x), recursive=TRUE, showWarnings=FALSE)
writeLines(RUN_ROOT,file.path(CFG$root,'LATEST_RUN.txt'))
LOG <- D('02_audit/run.log')
logmsg <- function(...) { x <- paste(format(Sys.time(),'%Y-%m-%d %H:%M:%S'),paste(...,collapse=' ')); cat(x,'\n'); cat(x,'\n',file=LOG,append=TRUE) }
logmsg('START V5.0 | root:',CFG$root)
writeLines(capture.output(dput(CFG)),D('02_audit/config.txt'))
writeLines(capture.output(sessionInfo()),D('02_audit/sessionInfo.txt'))
writeLines(c('DRAFT OUTPUTS ONLY','No missing values are replaced with zero unless mathematically identified.','Financial results are aggregate gross spending, not indication-specific spending, waste, or net prices.'),D('06_report/READ_FIRST.txt'))
AUDIT <- tibble(stage=character(),status=character(),detail=character())
SOURCES <- tibble(file=character(),url=character(),sha256=character(),retrieved=character(),mode=character())
record <- function(stage,status,detail='') {
  AUDIT <<- bind_rows(AUDIT,tibble(stage=stage,status=status,detail=as.character(detail)))
  readr::write_csv(AUDIT,D('02_audit/stage_status.csv')); logmsg(stage,status,detail)
}
write <- function(x,name,folder='03_tables') {
  stopifnot(is.data.frame(x)); readr::write_csv(x,D(file.path(folder,paste0(name,'.csv')))); invisible(x)
}
review_csv <- function(x,name) {
  p <- D(file.path('07_review',paste0(name,'.csv')))
  if(!file.exists(p)) readr::write_csv(x,p)
  p
}
fail <- function(stage,detail) { record(stage,'BLOCKED',detail); NULL }
step <- function(name,fn) tryCatch({ ans <- fn(); if(!is.null(ans)) record(name,'OK'); ans },error=function(e) fail(name,conditionMessage(e)))
archive <- function(path,url,mode) {
  stamp <- file.info(path)$mtime
  SOURCES <<- bind_rows(SOURCES,tibble(file=basename(path),url=url,sha256=digest::digest(file=path,algo='sha256'),retrieved=format(stamp,tz='UTC',usetz=TRUE),mode=mode)) |> distinct()
  write(SOURCES,'source_manifest','02_audit')
}
fetch <- function(url,name,manual='',min_bytes=100L) {
  p <- D(file.path('00_raw',name))
  if(nzchar(manual)) {
    if(!file.exists(manual)) stop('Manual input not found: ',manual)
    if(!file.exists(p)) { if(!file.copy(manual,p)) stop('Cannot copy manual input') }
    if(digest::digest(file=p,algo='sha256')!=digest::digest(file=manual,algo='sha256')) stop('Manual file differs from cache; start a new snapshot')
    archive(p,url,'user_supplied_unverified_origin'); return(p)
  }
  if(file.exists(p) && file.info(p)$size>=min_bytes) { archive(p,url,'cache'); return(p) }
  tmp <- paste0(p,'.partial'); on.exit(unlink(tmp),add=TRUE)
  is_chembl <- grepl('^https://www\\.ebi\\.ac\\.uk/chembl/',url) | startsWith(url,'https://rxnav.nlm.nih.gov/')
  req <- httr2::request(url) |> httr2::req_user_agent('OncoFinance academic research (R; public data)') |> httr2::req_timeout(if(is_chembl) 20 else 180) |> httr2::req_retry(max_tries=if(is_chembl) 1 else 3)
  httr2::req_perform(req,path=tmp)
  if(!file.exists(tmp)||file.info(tmp)$size<min_bytes) stop('Empty or truncated download: ',url)
  if(!file.rename(tmp,p)) stop('Unable to commit download')
  archive(p,url,'download'); p
}
# API requests are cached individually; hash is independent of human names.
api_json <- function(url) {
  p <- fetch(url,paste0('api_',digest::digest(url,algo='sha256'),'.json'),min_bytes=2L)
  jsonlite::fromJSON(p,simplifyVector=FALSE)
}
`or_na` <- function(x) if(is.null(x)||!length(x)) NA_character_ else as.character(x)[1]
clean <- function(x) stringr::str_squish(as.character(x))
key <- function(x) {
  x <- tolower(clean(x)); x <- gsub('[®™*]','',x); x <- gsub('[^a-z0-9]+',' ',x); trimws(x)
}
# Do NOT strip salts or biologic suffixes globally: identity is audited instead.
strip_bio_suffix <- function(x) sub(' [a-z]{4}$','',x)
num <- function(x) {
  x <- trimws(as.character(x)); x[x %in% c('','NA','N/A','NULL','*','-','--','Suppressed','suppressed')] <- NA_character_
  x <- gsub('[,$]','',x); suppressWarnings(as.numeric(x))
}
parse_date <- function(x) {
  x <- stringr::str_extract(as.character(x),'\\b(?:[0-9]{1,2}/[0-9]{1,2}/[0-9]{4}|[0-9]{4}-[0-9]{2}-[0-9]{2})\\b')
  z <- as.Date(rep(NA_character_,length(x))); a <- !is.na(x)&grepl('/',x); b <- !is.na(x)&!a
  z[a] <- as.Date(x[a],'%m/%d/%Y'); z[b] <- as.Date(x[b],'%Y-%m-%d'); z
}
slug <- function(x) gsub(' ','_',key(x))
first_col <- function(n,pattern,required=TRUE) {
  i <- grep(pattern,n,ignore.case=TRUE,perl=TRUE)
  if(length(i)!=1L) { if(required) stop('Expected exactly one column matching ',pattern,'; found: ',paste(n[i],collapse=', ')); return(NA_integer_) }; i
}
# 01. FDA REGULATORY COHORT ----------------------------------------------------
FDA <- c(converted='https://www.fda.gov/drugs/cancer-approvals/verified-clinical-benefit-cancer-accelerated-approvals',
         withdrawn='https://www.fda.gov/drugs/cancer-approvals/withdrawn-cancer-accelerated-approvals',
         ongoing='https://www.fda.gov/drugs/cancer-approvals/ongoing-cancer-accelerated-approvals',
         other='https://www.fda.gov/drugs/cancer-approvals/other-cancer-accelerated-approvals')
# FDA's fourth table contains e.g. schedule/formulation changes. Archive it,
# never implicitly treat it as an independent new indication or ignore it.
read_fda <- function(status,url) {
  f <- fetch(url,paste0('FDA_',status,'.html'))
  tabs <- rvest::html_elements(xml2::read_html(f),'table')
  ans <- list()
  for(i in seq_along(tabs)) {
    tb <- rvest::html_table(tabs[[i]],fill=TRUE,trim=TRUE)
    n <- key(names(tb)); if(!any(grepl('indication',n))||!any(grepl('drug name',n))) next
    drug <- first_col(n,'^drug name'); ind <- first_col(n,'indication')
    aa <- first_col(n,'^(accelerated approval|aa) date')
    ev <- switch(status,converted=first_col(n,'traditional approval date'),withdrawn=first_col(n,'withdrawal date'),NA_integer_)
    pmr <- first_col(n,'post marketing requirement',FALSE); due <- first_col(n,'original projected completion',FALSE)
    cur <- first_col(n,'current status',FALSE)
    col <- function(j) if(is.na(j)) rep(NA_character_,nrow(tb)) else as.character(tb[[j]])
    ans[[length(ans)+1L]] <- tibble(drug_raw=clean(col(drug)),indication=clean(col(ind)),approval_raw=col(aa),resolution_raw=col(ev),pmr=col(pmr),original_completion=col(due),other_status=col(cur),source_status=status,source_url=url,source_table=i,source_row=seq_len(nrow(tb)))
  }
  if(!length(ans)) stop('FDA table schema not recognized: ',status)
  z <- bind_rows(ans); if(nrow(z)==0) stop('FDA table has zero data rows')
  write(z,paste0('fda_raw_',status),'01_data'); z
}
fda_parts <- lapply(names(FDA),function(s) step(paste0('FDA_',s),function() read_fda(s,FDA[[s]])))
names(fda_parts) <- names(FDA)
fda_ok <- all(!vapply(fda_parts[1:3],is.null,logical(1)))
if(!is.null(fda_parts$other)) review_csv(fda_parts$other |> mutate(review_decision='',review_reason=''),'other_fda_review')
reg <- NULL
if(fda_ok) reg <- step('FDA_cohort',function(){
  z <- bind_rows(fda_parts[1:3]) |> mutate(approval_date=parse_date(approval_raw),resolution_date=parse_date(resolution_raw),
     brand=clean(str_remove(drug_raw,'\\s*\\(.*$')),
     ingredient=clean(str_match(drug_raw,'\\(([^()]*)\\)')[,2]),
     product_id=key(brand),ingredient_key=key(ingredient),
     indication_id=vapply(paste(product_id,approval_date,key(indication),sep='|'),digest::digest,character(1),algo='sha256',serialize=FALSE))
  invalid <- z |> filter(is.na(approval_date)|is.na(product_id)|product_id==''|is.na(indication)|indication==''| (source_status!='ongoing' & (is.na(resolution_date)|resolution_date<approval_date)))
  write(invalid,'fda_invalid_rows','02_audit')
  if(nrow(invalid)>0) stop('FDA date/text parsing errors; review fda_invalid_rows.csv')
  dup <- z |> group_by(indication_id) |> filter(n()>1) |> ungroup()
  write(dup,'fda_duplicate_indications','02_audit')
  conflict <- dup |> group_by(indication_id) |> summarise(nstatus=n_distinct(source_status),ndates=n_distinct(resolution_date),.groups='drop') |> filter(nstatus>1|ndates>1)
  if(nrow(conflict)) stop('Conflicting FDA indication records, cannot silently deduplicate')
  z <- z |> distinct(indication_id,.keep_all=TRUE) |> filter(approval_date<=CFG$cutoff) |>
    mutate(status=if_else(!is.na(resolution_date)&resolution_date>CFG$cutoff,'ongoing',source_status),
      event=case_when(status=='converted'~1L,status=='withdrawn'~2L,TRUE~0L),
      end_date=if_else(event==0L,CFG$cutoff,resolution_date),
      followup_days=as.integer(end_date-approval_date),approval_year=as.integer(format(approval_date,'%Y')))
  # Broad plausibility checks (not proof of full capture).
  if(nrow(z)<100 || n_distinct(z$source_status)<3 || min(z$approval_year)>2005) stop('Unexpectedly small or truncated FDA cohort; verify source snapshot')
  write(z,'fda_cohort','01_data'); z
})
# 02. MOLECULAR ELIGIBILITY: transparent rule-based candidates ------------------
# Match contextual marker text. Not a pharmacological target classifier.
RULES <- c(EGFR='\\bEGFR\\b|epidermal growth factor receptor',ALK='\\bALK\\b|anaplastic lymphoma kinase',
 ROS1='\\bROS1\\b',RET='\\bRET\\b|rearranged during transfection',MET='\\bMET\\s+(exon|alteration|mutation|amplification)|c-MET',
 KRAS='\\bKRAS\\b',BRAF='\\bBRAF\\b',ERBB2='\\bHER2\\b|HER-2|\\bERBB2\\b|human epidermal growth factor receptor 2',
 NTRK='\\bNTRK[123]?\\b|neurotrophic tyrosine receptor kinase',BRCA1_2='\\bBRCA[12]?\\b',
 FGFR='\\bFGFR[1234]?\\b|fibroblast growth factor receptor',IDH='\\bIDH[12]\\b',
 PIK3CA='\\bPIK3CA\\b',ESR1='\\bESR1\\b',KIT='\\bKIT\\b|c-Kit',PDGFRA='\\bPDGFRA\\b',
 CD19='\\bCD19\\b',CD20='\\bCD20\\b',CD22='\\bCD22\\b',CD30='\\bCD30\\b',BCMA='\\bBCMA\\b|B.cell maturation antigen',
 CD274='PD[- ]?L1|programmed death.ligand 1',MSI_MMR='microsatellite instability|\\bMSI.H\\b|mismatch repair deficient|\\bdMMR\\b',
 TMB='tumor mutational burden|\\bTMB.H\\b',HRD='homologous recombination deficien|\\bHRD\\b',
 NRG1='\\bNRG1\\b',HLA='\\bHLA\\b',MAGEA4='MAGE.A4',FOLR1='folate receptor.alpha|\\bFR.alpha\\b')
CONTEXT <- 'mutation|mutant|fusion|rearrange|positive|express|amplif|alteration|deficien|biomarker|as detected|as determined|test|high|exon|wild.type|negative'
annotate <- function(text){
  hits <- names(RULES)[vapply(RULES,function(p) str_detect(text,regex(p,ignore_case=TRUE)),logical(1))]
  context <- str_detect(text,regex(CONTEXT,ignore_case=TRUE))
  candidate <- if(!length(hits)) 'No marker detected by rules' else if(!context) 'Uncertain context' else if(length(hits)>1) 'Multiple candidates' else 'Single candidate'
  tibble(marker_candidates=paste(hits,collapse=';'),marker_rule_class=candidate,context_flag=context)
}
if(!is.null(reg)) reg <- step('molecular_annotation',function(){
  z <- bind_cols(reg,map_dfr(reg$indication,annotate))
  p <- review_csv(z |> select(indication_id,drug_raw,indication,marker_candidates,marker_rule_class) |> mutate(validated_marker='',validated_class='',reviewer='',review_note=''),'biomarker_review')
  rev <- read_csv(p,show_col_types=FALSE,col_types=cols(.default=col_character()))
  stopifnot(!anyDuplicated(rev$indication_id))
  z <- left_join(z,rev |> select(indication_id,validated_marker,validated_class,reviewer),by='indication_id') |>
    mutate(marker_reviewed=!is.na(reviewer)&reviewer!=''&validated_class %in% c('genetic','expression','genomic_signature','none','multiple','unknown'),
      marker_display=if_else(marker_reviewed,coalesce(validated_marker,'Unspecified'),if_else(marker_candidates=='','Unclassified',marker_candidates)))
  write(z,'fda_annotated','01_data'); z
})
# 03. PHARMACOLOGICAL TARGETS | optional ChEMBL API -----------------------------
# API records are contemporary; DO NOT use as approval-time predictor variables.
CHEMBL <- 'https://www.ebi.ac.uk/chembl/api/data/'
chembl_list <- function(endpoint,filter,field) {
  url <- paste0(CHEMBL,endpoint,'.json?',filter,'&limit=100&offset=0'); all <- list(); npage <- 0L
  repeat {
    j <- api_json(url); if(is.null(j[[field]])) stop('Unexpected ChEMBL response')
    all <- c(all,j[[field]]); npage <- npage+1L; nxt <- j$page_meta$`next`
    if(is.null(nxt)||!nzchar(nxt)) break
    if(npage>=20L) stop('ChEMBL pagination safety limit')
    url <- if(startsWith(nxt,'http')) nxt else paste0('https://www.ebi.ac.uk',nxt)
  }; all
}
chembl_one <- function(ingredient,product){
  empty <- function(s) tibble(product_id=product,ingredient=ingredient,chembl_id=NA_character_,target_id=NA_character_,target_name=NA_character_,action=NA_character_,mechanism=NA_character_,mapping=s)
  if(is.na(ingredient)||!nzchar(ingredient)||str_detect(ingredient,'[/+,;]| and ')) return(empty('unresolved_or_combination'))
  tryCatch({
    a <- chembl_list('molecule',paste0('pref_name__iexact=',URLencode(ingredient,reserved=TRUE)),'molecules')
    ids <- unique(vapply(a,function(x) or_na(x$molecule_chembl_id),character(1))); ids <- ids[!is.na(ids)]
    if(length(ids)!=1) return(empty(if(length(ids)) 'ambiguous' else 'no_exact_name'))
    m <- chembl_list('mechanism',paste0('molecule_chembl_id=',ids),'mechanisms')
    if(!length(m)) { z <- empty('no_mechanism'); z$chembl_id <- ids; return(z) }
    map_dfr(m,function(x){
      tid <- or_na(x$target_chembl_id); t <- if(!is.na(tid)) tryCatch(api_json(paste0(CHEMBL,'target/',tid,'.json')),error=function(e) list()) else list()
      tibble(product_id=product,ingredient=ingredient,chembl_id=ids,target_id=tid,target_name=or_na(t$pref_name),action=or_na(x$action_type),mechanism=or_na(x$mechanism_of_action),mapping='exact_preferred_name')
    })
  },error=function(e) empty(paste0('API_error: ',conditionMessage(e))))
}
# 04. CMS PART D: official 2024 release, includes 2020-24 ------------------------
CMS_D <- 'https://data.cms.gov/sites/default/files/2026-06/98218f98-166c-4723-8438-c344a4ef96a6/DSD_PTD_RY26_P04_V10_DY24_BGM.csv'
CMS_D_API <- 'https://data.cms.gov/data-api/v1/dataset/da5ff50b-e5da-42de-b68b-6cfac1f64f35/data'
# API fallback validates pagination, uniqueness later, and stops on errors.
get_cms_api <- function(endpoint=CMS_D_API){
  blocks <- list(); limit <- 1000L; offset <- 0L; hashes <- character()
  for(page in seq_len(101L)) {
    j <- api_json(paste0(endpoint,'?size=',limit,'&offset=',offset))
    if(is.list(j)&&!is.null(names(j))&&'data'%in%names(j)) j <- j$data
    if(!is.list(j)||(!is.null(names(j))&&length(j))) stop('Unexpected CMS API page format')
    if(!length(j)) {
      if(!length(blocks)) stop('CMS API returned zero records on first page')
      return(bind_rows(blocks))
    }
    b <- bind_rows(lapply(j,function(row) as_tibble(lapply(row,function(x) if(is.null(x)) NA_character_ else as.character(x)))))
    if(nrow(b)>limit||!nrow(b)) stop('Unexpected CMS page size')
    h <- digest::digest(b,algo='sha256')
    if(h%in%hashes) stop('CMS API repeated page; pagination not trustworthy')
    if(length(blocks)&&!identical(names(b),names(blocks[[1]]))) stop('CMS API schema changed across pages')
    hashes <- c(hashes,h); blocks[[length(blocks)+1L]] <- b; offset <- offset+nrow(b)
  }
  stop('CMS API pagination exceeded safety limit')
}
cms_d <- step('CMS_D_download',function(){
  p <- tryCatch(fetch(CMS_D,'CMS_PartD_2024.csv',CFG$manual_cms_d),error=function(e){logmsg('CSV failed:',conditionMessage(e));NULL})
  if(!is.null(p)) read_csv(p,show_col_types=FALSE,col_types=cols(.default=col_character()),name_repair='minimal') else if(nzchar(CFG$manual_cms_d)) stop('Manual CMS file failed; inspect run.log') else get_cms_api()
})
normalize_names <- function(x) { names(x) <- slug(names(x)); if(anyDuplicated(names(x))) stop('Duplicate normalized columns'); x }
# All-manufacturer rows only. Do not add manufacturer-level records to totals.
# Different brands remain separate; exact matches use product brand or uniquely mapped generic.
# Quarantine ALL rows sharing an ambiguous normalized aggregate key. Do not sum or choose one.
partition_keys <- function(x,ids){
  flag <- duplicated(x[ids]) | duplicated(x[ids],fromLast=TRUE)
  list(keep=x[!flag,,drop=FALSE],quarantine=x[flag,,drop=FALSE])
}
stopifnot({
  toy <- tibble(brand_key=c('a','a','b'),generic_key=c('x','x','y'),cms_row=1:3)
  test <- partition_keys(toy,c('brand_key','generic_key'))
  identical(test$keep$cms_row,3L)&&identical(test$quarantine$cms_row,1:2)
})
record('CMS_duplicate_quarantine_unit_test','PASS')
CMS_QUARANTINE <- list(D=NULL,B=NULL)
# V4.1: compute scalar-control branches BEFORE tibble construction.
# tibble evaluates columns sequentially; a column named 'part' would mask
# the scalar function argument and turn an if() condition into a vector.
cms_year_block <- function(x, year_value, part_code){
  stopifnot(is.character(part_code),length(part_code)==1L,part_code%in%c('D','B'),
            length(year_value)==1L)
  n_rows <- nrow(x)
  raw_spend <- x[[paste0('tot_spndng_',year_value)]]
  stopifnot(length(raw_spend)==n_rows)
  get_numeric_column <- function(nm) {
    if(nm%in%names(x)) num(x[[nm]]) else rep(NA_real_,n_rows)
  }
  code_values <- if(identical(part_code,'B')) as.character(x$hcpcs_cd) else rep(NA_character_,n_rows)
  stopifnot(length(code_values)==n_rows)
  tibble(part=rep(part_code,n_rows),cms_row=x$cms_row,
    brand=clean(x$brnd_name),generic=clean(x$gnrc_name),
    brand_key=x$brand_key,generic_key=x$generic_key,
    billing_code=code_values,year=rep(year_value,n_rows),
    spend_raw=as.character(raw_spend),spend=num(raw_spend),
    claims=get_numeric_column(paste0('tot_clms_',year_value)),
    beneficiaries=get_numeric_column(paste0('tot_benes_',year_value)))
}
# Multi-row fixtures reproduce the exact V4 failure; never enter research data.
cms_reshape_selftest <- function(){
  toy <- tibble(cms_row=1:3,brnd_name=c('a','b','c'),gnrc_name=c('x','y','z'),
    brand_key=c('a','b','c'),generic_key=c('x','y','z'),
    hcpcs_cd=c('J0001','J0002','J0003'),
    tot_spndng_2020=c('100.50','0',NA_character_),
    tot_spndng_2021=c('200','50','*'),tot_clms_2020=c('2','0',NA_character_))
  d <- map_dfr(2020:2021,function(y) cms_year_block(toy,y,'D'))
  b <- map_dfr(2020:2021,function(y) cms_year_block(toy,y,'B'))
  stopifnot(nrow(d)==6L,nrow(b)==6L,all(d$part=='D'),all(b$part=='B'),
    all(is.na(d$billing_code)),identical(b$billing_code,rep(toy$hcpcs_cd,2)),
    identical(d$spend,c(100.5,0,NA_real_,200,50,NA_real_)),
    identical(b$spend,d$spend),all(is.na(d$beneficiaries)),
    !anyDuplicated(d[c('cms_row','year')]),!anyDuplicated(b[c('billing_code','year')]))
  TRUE
}
stopifnot(cms_reshape_selftest())
record('CMS_multirow_reshape_unit_test','PASS')
financial_long <- function(raw,part){
  x <- normalize_names(raw); id <- if(part=='D') c('brnd_name','gnrc_name','mftr_name') else c('hcpcs_cd','brnd_name','gnrc_name')
  # Preserve original published labels; accept explicit legacy field aliases only.
  if(part=='B') {
    aliases <- c(brand_nm='brnd_name',generic_nm='gnrc_name')
    for(old in names(aliases)) if(old%in%names(x)&&!aliases[[old]]%in%names(x)) names(x)[names(x)==old] <- aliases[[old]]
  }
  spendcols <- paste0('tot_spndng_',CFG$years)
  if(!all(c(id,spendcols)%in%names(x))) stop('CMS schema mismatch: ',paste(setdiff(c(id,spendcols),names(x)),collapse=', '))
  if(part=='D') {
    x <- x |> filter(key(mftr_name)=='overall'); if(nrow(x)<500) stop('Unexpectedly few Overall CMS Part D rows')
  }
  x <- x |> mutate(cms_row=row_number(),brand_key=key(brnd_name),generic_key=key(gnrc_name))
  ids <- if(part=='D') c('brand_key','generic_key') else 'hcpcs_cd'
  n_input <- nrow(x)
  pieces <- partition_keys(x,ids)
  # Missing identities are not usable for exact joins; retain them in quarantine as well.
  invalid <- !complete.cases(pieces$keep[ids]) | Reduce(`|`,lapply(pieces$keep[ids],function(v) !is.na(v)&trimws(v)==''))
  duplicates <- pieces$quarantine
  quarantine <- bind_rows(duplicates |> mutate(quarantine_reason='duplicate_normalized_aggregate_key'),pieces$keep[invalid,,drop=FALSE] |> mutate(quarantine_reason='missing_aggregate_identity'))
  CMS_QUARANTINE[[part]] <<- quarantine
  write(duplicates,paste0('cms_',part,'_duplicate_keys'),'02_audit')
  write(quarantine,paste0('cms_',part,'_quarantine'),'02_audit')
  x <- pieces$keep[!invalid,,drop=FALSE]
  stopifnot(nrow(x)+nrow(quarantine)==n_input,!anyDuplicated(x[ids]))
  write(tibble(part=part,aggregate_rows=n_input,quarantined_rows=nrow(quarantine),retained_rows=nrow(x)),paste0('cms_',part,'_schema_counts'),'02_audit')
  if(nrow(quarantine)) record(paste0('CMS_',part,'_quarantine'),'WARNING',paste(nrow(quarantine),'aggregate rows excluded; no imputation or summation'))
  if(!nrow(x)) stop('No safe CMS rows remain')
  z <- map_dfr(CFG$years,function(y) cms_year_block(x,y,part)) |>
    mutate(spend_state=case_when(is.na(spend)~'missing_or_suppressed',
      spend<0~'invalid_negative',spend==0~'reported_zero',TRUE~'observed'))
  stopifnot(nrow(z)==nrow(x)*length(CFG$years),
    !anyDuplicated(z[c('cms_row','year')]),all(z$part==part))
  if(identical(part,'B')) stopifnot(!anyNA(z$billing_code),
    !anyDuplicated(z[c('billing_code','year')]))
  if(identical(part,'D')) stopifnot(all(is.na(z$billing_code)))
  if(any(z$spend_state=='invalid_negative')) stop('Negative annual gross spending needs source audit')
  if(any(!is.na(z$spend)&!is.finite(z$spend))) stop('Nonfinite spending')
  write(z,paste0('cms_',part,'_long'),'01_data'); z
}
fd <- if(!is.null(cms_d)) step('CMS_D_schema',function() financial_long(cms_d,'D')) else NULL
# Part B is separate; no summing across Parts D/B or multiple products in an HCPCS.
# Pinned official annual 2024 dataset (federal catalog metadata checked 10 Dec 2026).
# Avoid the obsolete CKAN package_show endpoint. Use API, or explicit local/CSV override.
CMS_B_API <- 'https://data.cms.gov/data-api/v1/dataset/76a714ad-3a2c-43ac-b76d-9dadf8f7d890/data'
CMS_B_PAGE <- 'https://data.cms.gov/summary-statistics-on-use-and-payments/medicare-medicaid-spending-by-drug/medicare-part-b-spending-by-drug'
fb <- NULL
if(CFG$part_b) fb <- step('CMS_B_secondary',function(){
  raw <- if(nzchar(CFG$manual_cms_b)||nzchar(CFG$cms_b_url)) {
    u <- if(nzchar(CFG$cms_b_url)) CFG$cms_b_url else CMS_B_PAGE
    p <- fetch(u,'CMS_PartB_2024.csv',CFG$manual_cms_b)
    read_csv(p,show_col_types=FALSE,col_types=cols(.default=col_character()))
  } else get_cms_api(CMS_B_API)
  if(nrow(raw)<100L) stop('Unexpectedly few annual Part B records; inspect source')
  write(tibble(dataset='2024 annual Part B',source=CMS_B_API,raw_rows=nrow(raw)),'cms_B_acquisition','02_audit')
  financial_long(raw,'B')
})
# 05. PRODUCT IDENTITY LINKAGE -------------------------------------------------
# Strict primary: unique FDA brand match with compatible ingredient, or a
# reviewer-approved match. No fuzzy join. Generic suggestions are audit only.
# A product identifier here is a normalized FDA brand, not a unique NDA/route.

# V5: evidence-constrained same-brand ingredient equivalence. No general salt stripping,
# biosimilar merging, generic-only auto-linking, or automatic HCPCS attribution.
# Label evidence is provisional research mapping, not an independent signed decision.
V5_ALIAS <- tibble::tribble(
 ~product_id, ~cms_generic_key, ~fda_ingredient_key, ~evidence_url, ~first_market_year,
 'calquence','acalabrutinib maleate','acalabrutinib','https://dailymed.nlm.nih.gov/dailymed/drugInfo.cfm?setid=b1409184-3267-4d8c-8f17-4e01f69828b1',2022L,
 'alecensa','alectinib hcl','alectinib','https://dailymed.nlm.nih.gov/dailymed/drugInfo.cfm?setid=42c49deb-713b-427a-9670-08af08adcffb',NA_integer_,
 'lenvima','lenvatinib mesylate','lenvatinib','https://dailymed.nlm.nih.gov/dailymed/drugInfo.cfm?setid=f4bedd21-efde-44c6-9d9c-b48b78d7ed1e',NA_integer_,
 'mekinist','trametinib dimethyl sulfoxide','trametinib','https://dailymed.nlm.nih.gov/dailymed/lookup.cfm?setid=0002ad27-779d-42ab-83b5-bc65453412a1',NA_integer_,
 'rubraca','rucaparib camsylate','rucaparib','https://dailymed.nlm.nih.gov/dailymed/drugInfo.cfm?setid=0295d202-1cfe-7659-e063-6294a90a476e',NA_integer_,
 'tabrecta','capmatinib hydrochloride','capmatinib','https://dailymed.nlm.nih.gov/dailymed/drugInfo.cfm?setid=455892c3-d144-4ba8-9ab4-79cabff9876d',NA_integer_,
 'vitrakvi','larotrectinib sulfate','larotrectinib','https://dailymed.nlm.nih.gov/dailymed/drugInfo.cfm?setid=9525f887-a055-4e33-8e92-898d42828cd1',NA_integer_)
write(V5_ALIAS,'V5_label_alias_register','02_audit')
# Exact RxNorm lookup. Require one exact RxCUI, one base IN, and a single ingredient
# on both sides. A PIN-to-IN relationship is evidence; it is not a brand match.
# Any ambiguity, failure, absent IN or compound remains pending review.
rx_memo <- new.env(parent=emptyenv())
rx_base <- function(s){
 if(is.na(s)||!nzchar(s))return(list(base='',id='',state='empty'))
 k <- key(s); if(exists(k,rx_memo,inherits=FALSE))return(get(k,rx_memo,inherits=FALSE))
 result <- tryCatch({
   q <- sub(' hcl$',' hydrochloride',k)
   u <- paste0('https://rxnav.nlm.nih.gov/REST/rxcui.json?search=0&name=',utils::URLencode(q,reserved=TRUE))
   j <- api_json(u); ids <- unique(as.character(unlist(j$idGroup$rxnormId,use.names=FALSE)))
   if(length(ids)!=1L) list(base='',id=paste(ids,collapse=';'),state='no_unique_exact_rxcui') else {
     v <- paste0('https://rxnav.nlm.nih.gov/REST/rxcui/',ids,'/related.json?tty=IN')
     rel <- api_json(v); g <- rel$relatedGroup$conceptGroup
     props <- unlist(lapply(g,function(a) if(identical(a$tty,'IN')) a$conceptProperties else NULL),recursive=FALSE)
     b <- unique(vapply(props,function(a)as.character(a$rxcui)[1],character(1)))
     b <- b[!is.na(b)&nzchar(b)]
     list(base=if(length(b)==1L)b else '',id=ids,state=if(length(b)==1L)'unique_IN' else 'no_unique_IN')
   }
 },error=function(e)list(base='',id='',state=paste0('API_error: ',conditionMessage(e))))
 assign(k,result,rx_memo);result
}
# Multiple CMS rows for one brand can be combined provisionally ONLY for the
# documented Calquence capsule/tablet pair (distinct Overall brand+generic rows).
# Other multirow mappings require explicit independent decisions. An observed
# sum is not evidence of a full claims-level total. Never sum beneficiary counts.
augment_candidates <- function(z){
 z <- z |> mutate(cms_generic_key=key(cms_generic),fda_ingredient_key=fda_ingredients)
 z <- left_join(z,V5_ALIAS,by=c('product_id','cms_generic_key','fda_ingredient_key'))
 z$identity_evidence <- ifelse(z$rule=='brand_and_generic_exact','exact_brand_ingredient',ifelse(z$brand_exact&!is.na(z$evidence_url),'label_same_active_moiety','unresolved'))
 z$rxnorm_cms_id <- ''; z$rxnorm_fda_id <- '';z$rxnorm_base_id <- '';z$rxnorm_state <- 'not_needed'
 todo <- which(z$brand_exact & z$identity_evidence=='unresolved' & !grepl(';',z$fda_ingredients,fixed=TRUE))
 consecutive_errors <- 0L
 for(i in todo){
   if(consecutive_errors>=3L){z$rxnorm_state[i]<-'not_attempted_after_three_errors';next}
   a<-rx_base(z$cms_generic[i]);b<-rx_base(z$fda_ingredients[i]);z$rxnorm_cms_id[i]<-a$id;z$rxnorm_fda_id[i]<-b$id
   z$rxnorm_state[i]<-paste(a$state,b$state,sep=' | ')
   consecutive_errors <- if(grepl('API_error',z$rxnorm_state[i],fixed=TRUE)) consecutive_errors+1L else 0L
   if(nzchar(a$base)&&identical(a$base,b$base)){
     z$rxnorm_base_id[i]<-a$base;z$identity_evidence[i]<-'rxnorm_exact_shared_single_IN';z$evidence_url[i]<-paste0('https://rxnav.nlm.nih.gov/REST/rxcui/',a$id,'/related.json?tty=IN')
   }
 }
 z$identity_provisional <- z$brand_exact & z$identity_evidence %in% c('exact_brand_ingredient','label_same_active_moiety','rxnorm_exact_shared_single_IN')
 z
}

make_link <- function(fin,reg,part){
  prod <- reg |> filter(approval_date<=as.Date(paste0(max(CFG$years),'-12-31'))) |>
    group_by(product_id) |> summarise(fda_brand=first(brand),ingredients=paste(sort(unique(ingredient_key[!is.na(ingredient_key)&ingredient_key!=''])),collapse=';'),.groups='drop')
  rows <- fin |> distinct(cms_row,brand,generic,brand_key,generic_key,billing_code)
  q <- CMS_QUARANTINE[[part]]
  affected <- prod[0,]
  if(!is.null(q)&&nrow(q)) {
    qb <- unique(q$brand_key[!is.na(q$brand_key)&q$brand_key!=''])
    qg <- unique(q$generic_key[!is.na(q$generic_key)&q$generic_key!=''])
    affected <- prod |> filter(product_id%in%qb|vapply(strsplit(ingredients,';',fixed=TRUE),function(v) any(v%in%qg),logical(1)))
  }
  write(affected,paste0('quarantine_affected_products_',part),'02_audit')
  candidates <- map_dfr(seq_len(nrow(rows)),function(i){
    r <- rows[i,]; b <- which(prod$product_id==r$brand_key)
    g <- which(vapply(strsplit(prod$ingredients,';',fixed=TRUE),function(v) !is.na(r$generic_key)&&r$generic_key!=''&&r$generic_key%in%v,logical(1)))
    if(!length(b)&&!length(g)) return(NULL)
    ids <- unique(c(b,g)); map_dfr(ids,function(j){
      ing <- strsplit(prod$ingredients[j],';',fixed=TRUE)[[1]]
      exact <- !is.na(r$generic_key)&&r$generic_key%in%ing
      tibble(cms_row=r$cms_row,cms_brand=r$brand,cms_generic=r$generic,billing_code=r$billing_code,product_id=prod$product_id[j],fda_brand=prod$fda_brand[j],fda_ingredients=prod$ingredients[j],
             brand_exact=j%in%b,generic_exact=exact,rule=if(j%in%b&&exact&&length(ing)==1) 'brand_and_generic_exact' else if(j%in%b) 'brand_only_review' else 'generic_only_review')
    })
  })
  if(!nrow(candidates)) stop('No candidate product matches; check FDA/CMS name schema')
  if(part=='D') candidates <- augment_candidates(candidates) else candidates <- candidates |> mutate(identity_provisional=FALSE,identity_evidence='HCPCS_independent_review_required',first_market_year=NA_integer_,evidence_url=NA_character_)
  write(candidates,paste0('link_candidates_',part),'02_audit')
  p <- review_csv(candidates |> mutate(decision='',reviewer='',reason=''),paste0('link_review_V5_',part))
  rv <- read_csv(p,show_col_types=FALSE,col_types=cols(.default=col_character())) |> mutate(cms_row=as.integer(cms_row))
  if(anyDuplicated(rv[c('cms_row','product_id')])) stop('Duplicated review decisions')
  identity <- c('cms_row','product_id','cms_brand','cms_generic','billing_code','fda_ingredients')
  if(!all(identity%in%names(rv))) stop('Review file identity schema changed; preserve and regenerate template')
  z <- candidates |> left_join(rv |> select(all_of(identity),decision,reviewer,reason),by=identity) |>
    mutate(reviewed=!is.na(reviewer)&nzchar(reviewer)&!is.na(reason)&nzchar(reason)&decision%in%c('approve','reject'),
      accept=case_when(reviewed&decision=='reject'~FALSE,reviewed&decision=='approve'~TRUE,TRUE~identity_provisional))
  if(part=='D'){
    # Same-brand product group with multiple provisional rows: retain only the
    # explicitly documented two-formulation Calquence pair, or reviewed links.
    # If an unreviewed new row would create an ambiguous total, retain original
    # strict link(s) but flag incomplete coverage for independent reconciliation.
    multi <- z |> filter(accept) |> count(product_id) |> filter(n>1L) |> pull(product_id)
    valid_cal <- z |> filter(accept,product_id=='calquence') |> pull(cms_generic) |> key()
    cal_ok <- length(valid_cal)==2L && setequal(valid_cal,c('acalabrutinib','acalabrutinib maleate'))
    z <- z |> mutate(multirow_hold=product_id%in%multi & !(product_id=='calquence' & cal_ok) & !reviewed & identity_evidence!='exact_brand_ingredient',accept=accept&!multirow_hold)
    # More than one remaining row outside the Calquence exception must be fully reviewed.
    unsafe <- z |> filter(accept) |> group_by(product_id) |> summarise(n=n(),all_reviewed=all(reviewed),.groups='drop') |> filter(n>1L,!all_reviewed,!(product_id=='calquence'&cal_ok)) |> pull(product_id)
    z <- z |> mutate(multirow_hold=multirow_hold|product_id%in%unsafe,accept=accept&!product_id%in%unsafe)
  }
  # Same CMS aggregate must never be allocated to multiple FDA products.
  conflict <- z |> filter(accept) |> count(cms_row) |> filter(n>1)
  write(conflict,paste0('link_conflicts_',part),'02_audit')
  z <- z |> mutate(conflict=cms_row%in%conflict$cms_row,accept=accept&!conflict)
  # A product touched by quarantine cannot be treated as a complete linked total.
  z <- z |> mutate(quarantine_affected=product_id%in%affected$product_id,accept=accept&!quarantine_affected)
  # Part B HCPCS may aggregate distinct products; do not auto-accept even exact strings.
  if(part=='B') z <- z |> mutate(accept=accept&reviewed&decision=='approve')
  write(z,paste0('link_decisions_',part),'02_audit')
  # Candidate financial impact by exact CMS row, without double counting in assigned totals.
  impact <- fin |> select(cms_row,year,spend) |> inner_join(z |> select(cms_row,product_id,cms_brand,cms_generic,rule,identity_evidence,accept,reviewed,evidence_url),by='cms_row',relationship='many-to-many')
  write(impact,paste0('V5_candidate_row_years_',part),'02_audit')
  priority <- impact |> group_by(cms_row,product_id,cms_brand,cms_generic,rule,identity_evidence,accept,reviewed,evidence_url) |> summarise(observed_years=sum(!is.na(spend)),candidate_2024=if(any(year==2024&!is.na(spend)))sum(spend[year==2024],na.rm=TRUE)else NA_real_,candidate_total=if(all(is.na(spend)))NA_real_ else sum(spend,na.rm=TRUE),.groups='drop') |> arrange(reviewed,desc(candidate_2024))
  write(priority,paste0('V5_review_priority_',part),'02_audit')

  if(part=='D'){
    write(z |> filter(brand_exact,!accept) |> select(cms_row,product_id,cms_brand,cms_generic,rule,identity_evidence,reviewed,decision,reason), 'V5_same_brand_unresolved','02_audit')
    write(z |> filter(!brand_exact,!accept),'V5_other_brand_candidates','02_audit')
  }
  a <- z |> filter(accept) |> select(cms_row,product_id,rule,reviewed,identity_evidence,first_market_year)
  stopifnot(!anyDuplicated(a$cms_row))
  coverage <- prod |> left_join(a |> count(product_id,name='accepted_rows'),by='product_id') |> mutate(accepted_rows=coalesce(accepted_rows,0L))
  write(coverage,paste0('link_coverage_',part),'02_audit')
  # Unresolved candidate dollar totals are NOT assignable to a product; sum each CMS row once.
  unresolved <- fin |> filter(cms_row%in%setdiff(unique(z$cms_row),a$cms_row))
  write(unresolved,paste0('unresolved_candidate_finance_',part),'02_audit')
  # Candidate-only Part B coverage is reported even when no link is independently approved.
  write(z |> count(rule,reviewed,accept,name='candidate_rows'),paste0('table_linkage_audit_',part))
  list(accepted=a,coverage=coverage,decisions=z,unresolved=unresolved)
}
ld <- if(!is.null(fd)&&!is.null(reg)) step('Part_D_linkage',function() make_link(fd,reg,'D')) else NULL
lb <- if(!is.null(fb)&&!is.null(reg)) step('Part_B_linkage',function() make_link(fb,reg,'B')) else NULL
# 06. EXPOSURE ENGINE ----------------------------------------------------------
# Approval inclusive; event resolution exclusive; censor date inclusive for
# calendar exposure. Date arithmetic is exact, including leap years.
union_days <- function(starts,ends,lo,hi){
  a <- pmax(as.numeric(starts),as.numeric(lo)); b <- pmin(as.numeric(ends),as.numeric(hi))
  keep <- !is.na(a)&!is.na(b)&b>a; a <- a[keep]; b <- b[keep]
  if(!length(a)) return(0L)
  ix <- order(a,b); a <- a[ix]; b <- b[ix]; left <- a[1]; right <- b[1]; total <- 0
  if(length(a)>1L) for(i in 2:length(a)) {
    if(a[i]<=right) right <- max(right,b[i]) else {total <- total+right-left; left <- a[i]; right <- b[i]}
  }; as.integer(total+right-left)
}
# Unit tests use toy intervals ONLY, never appended to research data.
selftest <- function(){
  lo <- as.Date('2024-01-01'); hi <- as.Date('2025-01-01')
  stopifnot(union_days(lo,hi,lo,hi)==366L,
    union_days(c(lo,lo+5),c(lo+10,lo+15),lo,hi)==15L,
    union_days(c(lo-10,hi+1),c(lo+2,hi+3),lo,hi)==2L,
    union_days(lo,lo,lo,hi)==0L,
    union_days(as.Date(character()),as.Date(character()),lo,hi)==0L)
  TRUE
}
stopifnot(selftest()); record('interval_unit_tests','PASS')
product_year <- NULL
if(!is.null(reg)) product_year <- step('exposure_panel',function(){
  hist <- reg |> filter(approval_date<=as.Date(paste0(max(CFG$years),'-12-31'))) |>
    mutate(exposure_end=if_else(event==0L,CFG$cutoff+1,resolution_date))
  groups <- split(hist,hist$product_id)
  out <- map_dfr(groups,function(z) map_dfr(CFG$years,function(y){
    lo <- as.Date(paste0(y,'-01-01')); hi <- as.Date(paste0(y+1,'-01-01')); days <- as.integer(hi-lo)
    past <- z |> filter(approval_date<hi); if(!nrow(past)) return(NULL)
    n <- union_days(past$approval_date,past$exposure_end,lo,hi)
    summed <- sum(pmax(0,pmin(as.numeric(past$exposure_end),as.numeric(hi))-pmax(as.numeric(past$approval_date),as.numeric(lo))))
    endpending <- any(past$approval_date<=hi-1&past$exposure_end>hi-1)
    # Never use biomarker info from indications first approved after the year.
    if('marker_reviewed'%in%names(past)) {
      markers <- sort(unique(unlist(strsplit(past$marker_display,';',fixed=TRUE))))
      markers <- markers[!is.na(markers)&markers!=''&markers!='Unclassified']
      complete_review <- all(past$marker_reviewed)
    } else {markers <- character();complete_review <- FALSE}
    molecular <- if(!length(markers)) 'Unclassified' else if(length(markers)>1) 'Multiple markers' else markers[1]
    tibble(product_id=z$product_id[1],fda_brand=z$brand[1],year=y,calendar_days=days,pending_days=n,
      summed_indication_days=summed,overlap_days=summed-n,pending_fraction=n/days,
      any_pending=n>0,all_year_pending=n==days,year_end_pending=endpending,
      prior_aa_indications=nrow(past),marker_group=molecular,biomarker_review_complete=complete_review)
  }))
  stopifnot(all(out$pending_days>=0&out$pending_days<=out$calendar_days),all(out$overlap_days>=0),!anyDuplicated(out[c('product_id','year')]))
  write(out,'product_year_regulatory','01_data'); out
})
# 07. ECONOMIC PANEL AND PARTIAL IDENTIFICATION --------------------------------
CPI <- tibble(year=2020:2024,cpi=c(258.811,270.970,292.655,304.702,313.689))
CPI$source <- 'https://www.bls.gov/regions/mid-atlantic/data/ConsumerPriceIndexAnnualandSemiAnnual_Table.htm'
write(CPI,'cpi_u_annual','01_data')
# Fixed, published BLS annual national CPI-U values, not a price prediction.
# Expenditure includes gross claims, not rebates. Missing/suppressed rows
# remain missing; when any component missing, complete product total is NA.
sum_known <- function(x) if(!length(x)||anyNA(x)) NA_real_ else sum(x)
sum_observed <- function(x) if(!length(x)||all(is.na(x))) NA_real_ else sum(x,na.rm=TRUE)
ratio <- function(a,b) ifelse(is.na(b)|b<=0,NA_real_,a/b)
make_panel <- function(fin,link,part){
  a <- fin |> inner_join(link$accepted,by='cms_row')
  if(part=='D'){
    before <- a |> filter(!is.na(first_market_year),year<first_market_year)
    if(any(!is.na(before$spend)&before$spend!=0)) stop('Observed nonzero expenditure predates documented formulation marketing; adjudicate first_market_year')
    write(before,'V5_pre_market_structural_exclusions','02_audit')
    a <- a |> filter(is.na(first_market_year)|year>=first_market_year)
    write(a |> select(cms_row,product_id,year,brand,generic,spend,identity_evidence,reviewed),'V5_accepted_components_D','01_data')
    stopifnot(!anyDuplicated(a[c('cms_row','year')]))
  }
  agg <- a |> group_by(product_id,year) |> summarise(n_cms_rows=n(),n_missing=sum(is.na(spend)),spend=sum_known(spend),observed_component_spend=sum_observed(spend),all_links_reviewed=all(reviewed),.groups='drop')
  p <- product_year |> left_join(agg,by=c('product_id','year')) |> mutate(part=part,
    link_state=case_when(is.na(n_cms_rows)~'no_accepted_link',n_missing>0~'missing_or_suppressed_component',TRUE~'observed_complete_linked_rows')) |>
    left_join(CPI |> select(year,cpi),by='year') |>
    mutate(spend_2024_usd=spend*313.689/cpi,
      product_any_usd=if_else(any_pending,spend,0),product_year_end_usd=if_else(year_end_pending,spend,0),
      product_all_year_usd=if_else(all_year_pending,spend,0),
      temporal_lower_usd=if_else(all_year_pending,spend,0),temporal_upper_usd=if_else(any_pending,spend,0),
      uniform_timing_scenario_usd=spend*pending_fraction,
      indication_lower_usd=0,indication_upper_usd=if_else(any_pending,spend,0))
  # Avoid an implied observed zero in financial metrics if spending is missing.
  metrics <- c('product_any_usd','product_year_end_usd','product_all_year_usd','temporal_lower_usd','temporal_upper_usd','uniform_timing_scenario_usd','indication_lower_usd','indication_upper_usd')
  # Explicit column-wise replacement avoids tibble multi-column recycling ambiguity.
  p <- p |> mutate(across(all_of(metrics),function(x) replace(x,is.na(spend),NA_real_)))
  incomplete <- link$decisions |> filter(brand_exact,!accept,!(reviewed&decision=='reject')) |> distinct(product_id) |> pull(product_id)
  p <- p |> mutate(unresolved_same_brand=product_id%in%incomplete,
                    link_state=if_else(unresolved_same_brand&!is.na(spend),'observed_subtotal_unresolved_same_brand',link_state))
  k <- p |> filter(!is.na(spend)); stopifnot(all(k$temporal_lower_usd<=k$uniform_timing_scenario_usd+1e-6),all(k$uniform_timing_scenario_usd<=k$temporal_upper_usd+1e-6),!anyDuplicated(p[c('product_id','year')]))
  write(p,paste0('economic_panel_',part),'01_data'); p
}
pd <- if(!is.null(product_year)&&!is.null(ld)) step('Part_D_panel',function() make_panel(fd,ld,'D')) else NULL
if(!is.null(lb)&&!nrow(lb$accepted)) record('Part_B_panel','SKIPPED','HCPCS link review required; candidates exported, no spending attributed')
pb <- if(!is.null(product_year)&&!is.null(lb)&&nrow(lb$accepted)>0) step('Part_B_panel',function() make_panel(fb,lb,'B')) else NULL
hhi <- function(x) { x <- x[!is.na(x)]; if(!length(x)||sum(x)<=0) return(NA_real_); sum((x/sum(x))^2)*10000 }
top_share <- function(x,n=5L){x<-x[!is.na(x)]; if(!length(x)||sum(x)<=0) return(NA_real_);sum(head(sort(x,decreasing=TRUE),n))/sum(x)}
annual_summary <- function(p){
  p |> group_by(part,year) |> summarise(eligible_products=n(),observed_products=sum(!is.na(spend)),unobserved_products=sum(is.na(spend)),
    pending_products=sum(any_pending),observed_pending_products=sum(any_pending&!is.na(spend)),
    observed_cohort_spend=sum_observed(spend),observed_cohort_spend_2024=sum_observed(spend_2024_usd),
    any_pending_product_spend=sum_observed(product_any_usd),year_end_product_spend=sum_observed(product_year_end_usd),all_year_product_spend=sum_observed(product_all_year_usd),
    temporal_lower=sum_observed(temporal_lower_usd),temporal_upper=sum_observed(temporal_upper_usd),uniform_timing_scenario=sum_observed(uniform_timing_scenario_usd),
    indication_lower=sum_observed(indication_lower_usd),indication_upper=sum_observed(indication_upper_usd),
    hhi_all=hhi(spend),hhi_pending=hhi(spend[any_pending]),top5_pending_share=top_share(spend[any_pending]),.groups='drop') |>
    mutate(any_pending_spend_share=ratio(any_pending_product_spend,observed_cohort_spend),year_end_spend_share=ratio(year_end_product_spend,observed_cohort_spend),
      any_pending_product_spend_2024=any_pending_product_spend*313.689/CPI$cpi[match(year,CPI$year)],
      year_end_missed_usd=any_pending_product_spend-year_end_product_spend)
}
annual_d <- if(!is.null(pd)) step('Part_D_annual',function(){z<-annual_summary(pd);write(z,'table_annual_part_d');z}) else NULL
annual_b <- if(!is.null(pb)) step('Part_B_annual',function(){z<-annual_summary(pb);write(z,'table_annual_part_b_SEPARATE');z}) else NULL
# 08. MOLECULAR STRATIFICATION, CONCENTRATION, ACCOUNTING DECOMPOSITION ---------
# Mutually exclusive product-year groups prevent financial multiplication.
# Rule labels are provisional; validated annotations needed for conclusions.
marker_fin <- NULL
if(!is.null(pd)&&any(!is.na(pd$spend))) marker_fin <- step('Part_D_molecular_finance',function(){
  z <- pd |> group_by(year,marker_group) |> summarise(products=n(),observed_products=sum(!is.na(spend)),
    reviewed_products=sum(biomarker_review_complete),gross_spend=sum_observed(spend),pending_product_spend=sum_observed(product_any_usd),
    temporal_lower=sum_observed(temporal_lower_usd),temporal_upper=sum_observed(temporal_upper_usd),.groups='drop')
  write(z,'table_molecular_finance_provisional'); z
})
if(!is.null(pd)) step('Part_D_sensitivity',function(){
  # Reviewed-only linkage and marker alternatives, using observed cells.
  subsets <- list(primary=pd,reviewed_links=pd |> filter(all_links_reviewed%in%TRUE),reviewed_markers=pd |> filter(biomarker_review_complete))
  z <- imap_dfr(subsets,function(x,n) if(nrow(x)) annual_summary(x) |> mutate(scenario=n) else NULL)
  write(z,'table_sensitivity_subsets');
  # Observed common-product decomposition. No assumption that missing=zero.
  decomp <- map_dfr(CFG$years[-1],function(y){
    a <- pd |> filter(year==y-1,!is.na(spend)) |> select(product_id,spend0=spend,pending0=any_pending)
    b <- pd |> filter(year==y,!is.na(spend)) |> select(product_id,spend1=spend,pending1=any_pending)
    j <- inner_join(a,b,by='product_id');
    tibble(year=y,common_observed=nrow(j),newly_observed=nrow(anti_join(b,a,by='product_id')),no_longer_observed=nrow(anti_join(a,b,by='product_id')),
      spending_change_common=sum(j$spend1-j$spend0),
      exposure_spending_change_common=sum(j$spend1*j$pending1-j$spend0*j$pending0),
      spending_component=sum((j$spend1-j$spend0)*(as.numeric(j$pending0)+as.numeric(j$pending1))/2),
      status_component=sum((as.numeric(j$pending1)-as.numeric(j$pending0))*(j$spend0+j$spend1)/2))
  })
  stopifnot(all(abs(decomp$exposure_spending_change_common-decomp$spending_component-decomp$status_component)<1e-4*pmax(1,abs(decomp$exposure_spending_change_common))))
  write(decomp,'table_common_product_decomposition'); z
})
# 09. COMPETING RISKS: Aalen-Johansen with tied events --------------------------
# Cohort: approvals through 2024; follow through fixed cutoff. Ongoing censored.
# Nonparametric implementation: CIF_k(t)=sum S(t-) d_k(t)/Y(t).
aj <- function(time,event){
  if(!length(time)||anyNA(time)||anyNA(event)||any(time<0)||any(!event%in%0:2)) stop('Invalid competing-risk input')
  times <- sort(unique(time)); n <- length(time); risk <- n; s <- 1; c1 <- 0; c2 <- 0
  rows <- vector('list',length(times))
  for(i in seq_along(times)){
    tt<-times[i]; e<-event[time==tt]; d1<-sum(e==1);d2<-sum(e==2);c0<-sum(e==0)
    c1<-c1+s*d1/risk;c2<-c2+s*d2/risk;s<-s*(1-(d1+d2)/risk)
    rows[[i]]<-tibble(days=tt,risk=risk,converted=d1,withdrawn=d2,censored=c0,cif_conversion=c1,cif_withdrawal=c2,event_free=s)
    risk<-risk-length(e)
  };z<-bind_rows(rows);stopifnot(all(abs(z$cif_conversion+z$cif_withdrawal+z$event_free-1)<1e-8));z
}
# Check tied competing events, plus censoring at same time.
test_aj <- aj(c(1,1,1,2),c(1,2,0,1));stopifnot(abs(test_aj$cif_conversion[1]-.25)<1e-8,abs(test_aj$cif_withdrawal[1]-.25)<1e-8,abs(tail(test_aj$cif_conversion,1)-.75)<1e-8)
record('competing_risk_unit_tests','PASS')
landmarks <- function(curve,times=c(365,1096,1826)) map_dfr(times,function(t){
  prev <- curve |> filter(days<=t); supported <- t<=max(curve$days)
  tibble(days=t,at_risk_before=sum((curve$converted+curve$withdrawn+curve$censored)[curve$days>=t]),
    cif_conversion=if(!supported) NA_real_ else if(nrow(prev)) tail(prev$cif_conversion,1) else 0,
    cif_withdrawal=if(!supported) NA_real_ else if(nrow(prev)) tail(prev$cif_withdrawal,1) else 0)
})
cohort <- if(!is.null(reg)) reg |> filter(approval_year<=max(CFG$years)) else NULL
curve <- NULL; landmark_table <- NULL
if(!is.null(cohort)&&nrow(cohort)) {
  curve <- step('Aalen_Johansen',function(){z<-aj(cohort$followup_days,cohort$event);write(z,'table_cumulative_incidence');z})
  if(!is.null(curve)) landmark_table <- step('cluster_bootstrap',function(){
    lm <- landmarks(curve); groups <- split(cohort,cohort$product_id); ids <- names(groups)
    if(length(ids)<10||CFG$bootstrap_B<1) {write(lm,'table_landmarks');return(lm)}
    set.seed(CFG$seed)
    draws <- map_dfr(seq_len(CFG$bootstrap_B),function(b){x<-bind_rows(groups[sample(ids,length(ids),replace=TRUE)]);landmarks(aj(x$followup_days,x$event)) |> mutate(draw=b)})
    q <- function(x,p) if(sum(!is.na(x))<.8*CFG$bootstrap_B) NA_real_ else as.numeric(quantile(x,p,na.rm=TRUE))
    ci <- draws |> group_by(days) |> summarise(conversion_lo=q(cif_conversion,.025),conversion_hi=q(cif_conversion,.975),withdrawal_lo=q(cif_withdrawal,.025),withdrawal_hi=q(cif_withdrawal,.975),.groups='drop')
    lm <- left_join(lm,ci,by='days');write(lm,'table_landmarks');lm
  })
  step('regulatory_descriptive',function(){
    z<-cohort |> mutate(approval_era=cut(approval_year,c(1991,2004,2014,2019,2024),include.lowest=TRUE)) |> count(approval_era,status,name='indications');write(z,'table_regulatory_outcomes');z
  })
}
# 10. MODELLING GATE -----------------------------------------------------------
# This is an association model, not a causal effect or validated prediction.
# No current ChEMBL features or regulatory outcome information as predictors.
# Only run if marker validation is complete and enough events exist; otherwise
# export gate reasons. A full AI module requires prespecified sample-size and
# temporal/group validation; deliberately NOT auto-fit on a small cohort.
if(!is.null(cohort)&&nrow(cohort)) step('modelling_gate',function(){
  reviewed <- 'marker_reviewed'%in%names(cohort)&&all(cohort$marker_reviewed)
  counts <- table(factor(cohort$event,levels=0:2)); gate <- tibble(
    indications=nrow(cohort),products=n_distinct(cohort$product_id),conversion_events=as.integer(counts[2]),withdrawal_events=as.integer(counts[3]),all_markers_reviewed=reviewed,
    cause_specific_model_allowed=reviewed&&all(counts[2:3]>=CFG$min_events)&&CFG$review_signed,
    prediction_allowed=FALSE,prediction_reason='Requires separate prespecified sample-size, temporal split, grouped validation and calibration protocol')
  write(gate,'model_gate','02_audit')
  if(!gate$cause_specific_model_allowed) {record('cause_specific_models','SKIPPED','Review and event gates not met');return(gate)}
  z <- cohort |> mutate(marker_binary=case_when(validated_class%in%c('genetic','expression','genomic_signature','multiple')~'marker',validated_class=='none'~'none',TRUE~NA_character_),approval_era=(approval_year-2010)/10) |> filter(!is.na(marker_binary))
  if(n_distinct(z$marker_binary)<2||any(table(factor(z$event,levels=0:2))[2:3]<CFG$min_events)) {record('cause_specific_models','SKIPPED','Insufficient validated complete cases');return(gate)}
  for(k in 1:2){
    fit <- survival::coxph(survival::Surv(followup_days,event==k)~marker_binary+approval_era+cluster(product_id),data=z,ties='efron',x=TRUE)
    if(any(!is.finite(coef(fit)))) stop('Nonfinite model coefficients')
    saveRDS(fit,D(paste0('05_models/cause_specific_',k,'.rds')))
    write(broom::tidy(fit,exponentiate=TRUE,conf.int=TRUE),paste0('table_cause_specific_',k))
    writeLines(capture.output(survival::cox.zph(fit)),D(paste0('05_models/PH_check_',k,'.txt')))
  };gate
})
# 11. PUBLICATION-QUALITY FIGURES ------------------------------------------------
# Draft watermark in captions; remove only after source/author validation.
THEME <- theme_minimal(base_size=12) + theme(panel.grid.minor=element_blank(),plot.title.position='plot',plot.caption.position='plot',plot.caption=element_text(size=8,colour='grey35',hjust=0),legend.position='bottom',axis.title=element_text(face='bold'))
C1 <- '#2166AC'; C2 <- '#B2182B'; C3 <- '#238B75'; C4 <- '#D89032'
CAP <- 'Research draft | FDA Project Confirm + CMS (where applicable); observed linked records only.'
USD <- scales::label_number(scale=1e-9,suffix='B',prefix='$',accuracy=.1)
fig <- function(g,n,w=8,h=5){
  ggsave(D(paste0('04_figures/',n,'.pdf')),g,width=w,height=h,device='pdf')
  ggsave(D(paste0('04_figures/',n,'.png')),g,width=w,height=h,dpi=300,bg='white')
  ggsave(D(paste0('04_figures/',n,'.tiff')),g,width=w,height=h,dpi=600,compression='lzw',bg='white')
  invisible(g)
}
if(!is.null(cohort)&&nrow(cohort)) step('figure_regulatory_outcomes',function(){
  z<-cohort |> count(approval_year,status)
  fig(ggplot(z,aes(approval_year,n,fill=status))+geom_col()+scale_fill_manual(values=c(converted=C3,withdrawn=C2,ongoing=C4))+labs(title='Accelerated oncology approval cohort',x='Approval year',y='Indications',fill='Status at cutoff',caption=CAP)+THEME,'F01_regulatory_cohort',9,5)
})
if(!is.null(curve)) step('figure_competing_risk',function(){
  z <- bind_rows(tibble(days=0,cif_conversion=0,cif_withdrawal=0),curve |> select(days,cif_conversion,cif_withdrawal)) |> pivot_longer(-days,names_to='outcome',values_to='probability')
  fig(ggplot(z,aes(days/365.25,probability,colour=outcome))+geom_step(linewidth=1)+scale_colour_manual(values=c(cif_conversion=C3,cif_withdrawal=C2),labels=c('Conversion','Withdrawal'))+scale_y_continuous(labels=label_percent(),limits=c(0,1))+labs(title='Cumulative incidence of regulatory resolution',x='Years since accelerated approval',y='Cumulative incidence',colour=NULL,caption=paste(CAP,'Ongoing indications are right-censored; competing outcomes not treated as independent Kaplan-Meier events.'))+THEME,'F02_competing_risk',8,5)
})
if(!is.null(product_year)) step('figure_exposure_heatmap',function(){
  pro<-product_year |> group_by(product_id) |> summarise(days=sum(pending_days),.groups='drop') |> slice_max(days,n=35,with_ties=FALSE)
  z<-product_year |> semi_join(pro,by='product_id') |> left_join(pro,by='product_id')
  fig(ggplot(z,aes(factor(year),reorder(fda_brand,days),fill=pending_fraction))+geom_tile(colour='white')+scale_fill_gradient(low='#F4F7FB',high=C2,limits=c(0,1),labels=label_percent())+labs(title='Regulatory uncertainty by product and year',subtitle='35 products with longest total observed pending duration',x='Calendar year',y=NULL,fill='Fraction of year',caption=paste(CAP,'Blank = not yet in historical cohort.'))+THEME,'F03_exposure_heatmap',8,10)
})
if(!is.null(annual_d)&&any(annual_d$observed_products>0)) {
  step('figure_spending',function(){
    z<-annual_d |> select(year,observed_cohort_spend,any_pending_product_spend,year_end_product_spend,all_year_product_spend) |> pivot_longer(-year,names_to='measure',values_to='dollars')
    fig(ggplot(z,aes(year,dollars,colour=measure))+geom_line(linewidth=1)+geom_point(size=2.5)+scale_colour_manual(values=c(observed_cohort_spend='grey30',any_pending_product_spend=C1,year_end_product_spend=C4,all_year_product_spend=C3),labels=c(all_year_product_spend='Full-year pending products',any_pending_product_spend='Any pending day',observed_cohort_spend='All observed cohort products',year_end_product_spend='Pending at year end'))+scale_x_continuous(breaks=CFG$years)+scale_y_continuous(labels=USD)+labs(title='Medicare Part D gross expenditure',x='Year',y='Nominal USD',colour=NULL,caption=paste(CAP,'Not spending attributable to pending indications.'))+THEME,'F04_annual_spending',9,5)
  })
  step('figure_bounds',function(){
    fig(ggplot(annual_d,aes(year))+geom_ribbon(aes(ymin=temporal_lower,ymax=temporal_upper),fill=C1,alpha=.2)+geom_line(aes(y=temporal_lower),colour=C1,linewidth=.7)+geom_line(aes(y=temporal_upper),colour=C1,linewidth=.7)+geom_line(aes(y=uniform_timing_scenario),colour=C2,linetype=2,linewidth=1)+geom_point(aes(y=uniform_timing_scenario),colour=C2)+scale_x_continuous(breaks=CFG$years)+scale_y_continuous(labels=USD)+labs(title='Temporal partial-identification bounds',subtitle='Shaded interval: bounds; dashed: equal-daily-spending scenario',x='Year',y='Nominal gross spending (USD)',caption=paste(CAP,'Conditional on observed linked spending and complete regulatory histories. Not an indication-specific estimate.'))+THEME,'F05_temporal_bounds',8,5)
  })
  step('figure_concentration',function(){
    z<-annual_d |> select(year,hhi_all,hhi_pending) |> pivot_longer(-year,names_to='group',values_to='hhi')
    fig(ggplot(z,aes(year,hhi,colour=group))+geom_line(linewidth=1)+geom_point(size=2.5)+scale_colour_manual(values=c(hhi_all=C1,hhi_pending=C2),labels=c('All observed products','Pending products'))+scale_x_continuous(breaks=CFG$years)+labs(title='Concentration of observed pharmaceutical spending',x='Year',y='HHI (0–10,000)',colour=NULL,caption=paste(CAP,'Spending portfolio concentration, not a competition-market definition.'))+THEME,'F06_concentration',8,5)
  })
  step('figure_coverage',function(){
    z<-annual_d |> select(year,observed_products,unobserved_products) |> pivot_longer(-year,names_to='coverage',values_to='n')
    fig(ggplot(z,aes(factor(year),n,fill=coverage))+geom_col()+scale_fill_manual(values=c(observed_products=C3,unobserved_products='grey75'),labels=c('Observed linked spending','Unobserved / unmatched'))+labs(title='Financial linkage coverage',x='Year',y='Eligible products',fill=NULL,caption=paste(CAP,'Absence from Part D or missing claims is not coded as zero.'))+THEME,'F07_linkage_coverage',8,5)
  })
}
if(!is.null(marker_fin)) step('figure_molecular',function(){
  top<-marker_fin |> group_by(marker_group) |> summarise(s=sum(gross_spend,na.rm=TRUE),.groups='drop') |> slice_max(s,n=12,with_ties=FALSE)
  z<-marker_fin |> semi_join(top,by='marker_group')
  fig(ggplot(z,aes(factor(year),marker_group,fill=gross_spend))+geom_tile(colour='white')+scale_fill_viridis_c(labels=USD,na.value='grey85')+labs(title='Spending across provisional molecular groups',subtitle='Top 12 groups by observed spending; mutually exclusive product-year strata',x='Year',y=NULL,fill='Gross spending',caption=paste(CAP,'Rule-based labels require independent review; not target-specific expenditure.'))+THEME,'F08_molecular_spending_PROVISIONAL',9,6)
})
if(!is.null(pd)) step('figure_top_products',function(){
  z<-pd |> filter(year==max(CFG$years),any_pending,!is.na(spend)) |> slice_max(spend,n=15,with_ties=FALSE)
  if(!nrow(z)) return(NULL)
  fig(ggplot(z,aes(spend,reorder(fda_brand,spend),fill=pending_fraction))+geom_col()+scale_fill_gradient(low=C4,high=C2,limits=c(0,1),labels=label_percent())+scale_x_continuous(labels=USD)+labs(title='Highest-spending products with pending indications',subtitle=paste('Medicare Part D,',max(CFG$years)),x='Gross product expenditure',y=NULL,fill='Pending fraction',caption=paste(CAP,'Not expenditure allocated to a particular indication.'))+THEME,'F09_top_pending_products',8,6)
})
chem <- NULL
if(CFG$chembl&&!is.null(reg)) chem <- step('ChEMBL_targets',function(){
  pro <- reg |> filter(approval_year<=max(CFG$years)) |> distinct(product_id,ingredient)
  failures <- 0L
  z <- map2_dfr(pro$ingredient,pro$product_id,function(a,b){
    if(failures>=3L) return(tibble(product_id=b,ingredient=a,chembl_id=NA_character_,target_id=NA_character_,target_name=NA_character_,action=NA_character_,mechanism=NA_character_,mapping='not_attempted_after_API_failures'))
    logmsg('ChEMBL',b); Sys.sleep(0.15); ans <- chembl_one(a,b)
    if(any(startsWith(ans$mapping,'API_error:'))) failures <<- failures+1L else failures <<- 0L
    ans
  })
  write(z,'chembl_pharmacological_targets','01_data')
  write(z |> distinct(product_id,ingredient,mapping) |> count(mapping,name='product_ingredient_records'),'table_chembl_mapping_coverage')
  if(any(grepl('API_error:|not_attempted_after',z$mapping))) record('ChEMBL_access','WARNING','Some requests failed or were not attempted after three consecutive failures; no missing targets inferred')
  z
})


# V5 validation outputs: compare the earlier run to the corrected run; no mixed snapshots.
step('V5_validation',function(){
 if(is.null(pd)||!any(!is.na(pd$spend)))stop('No V5 Part D panel')
 accepted <- read_csv(D('01_data/V5_accepted_components_D.csv'),show_col_types=FALSE)
 cal <- accepted |> filter(product_id=='calquence')
 if(!all(c('acalabrutinib','acalabrutinib maleate')%in%key(cal$generic))) stop('Calquence two-formulation correction not established')
 cal_tot <- cal |> group_by(year) |> summarise(components=n(),observed=sum(!is.na(spend)),total=sum_known(spend),.groups='drop')
 check <- cal_tot |> inner_join(pd |> filter(product_id=='calquence') |> select(year,panel_total=spend),by='year')
 stopifnot(nrow(check)==5L,all(is.finite(check$total)),all(is.finite(check$panel_total)),all(abs(check$total-check$panel_total)<.01),all(check$total>=0))
 write(check,'V5_calquence_reconciliation')
 # Conservation: each source row-year contributes to at most one FDA product.
 recon <- accepted |> group_by(product_id,year) |> summarise(source_total=sum_known(spend),.groups='drop') |> inner_join(pd |> select(product_id,year,panel_total=spend),by=c('product_id','year'))
 stopifnot(!anyDuplicated(accepted[c('cms_row','year')]),all(is.na(recon$source_total)==is.na(recon$panel_total)),all(abs(recon$source_total-recon$panel_total)<.01,na.rm=TRUE))
 write(recon,'V5_spending_conservation','02_audit')
 # Imbruvica: FDA Project Confirm lists May 18, 2023; formal FR date December 18.
 # Keep the pre-existing definition for primary results; calculate alternative timing only.
 im <- reg |> filter(product_id=='imbruvica')
 write(im |> select(indication_id,indication,approval_date,resolution_date,event,source_url),'V5_imbruvica_indication_history','02_audit')
 iw <- im |> filter(event==2L,grepl('mantle cell|marginal zone',indication,ignore.case=TRUE))
 stopifnot(nrow(iw)==2L,all(iw$resolution_date==as.Date('2023-05-18')))
 en <- im$end_date; en[im$indication_id%in%iw$indication_id] <- as.Date('2023-12-18')
 en[im$event==0L] <- en[im$event==0L]+1
 legal <- union_days(im$approval_date,en,as.Date('2023-01-01'),as.Date('2024-01-01'))
 primary <- product_year |> filter(product_id=='imbruvica',year==2023)
 write(tibble(product_id='imbruvica',year=2023,primary_date='2023-05-18',legal_date='2023-12-18',primary_pending_days=primary$pending_days,legal_pending_days=legal,primary_any=primary$any_pending,legal_any=legal>0,legal_fraction=legal/365,source='https://www.govinfo.gov/content/pkg/FR-2023-12-18/html/2023-27662.htm'),'V5_imbruvica_date_sensitivity')
 # Recompute the alternative 2023 uniform-timing measure; other years unaffected.
 p2023 <- pd |> filter(year==2023,!is.na(spend))
 legal_fraction <- ifelse(p2023$product_id=='imbruvica',legal/365,p2023$pending_fraction)
 write(tibble(year=2023,primary_uniform=sum(p2023$spend*p2023$pending_fraction),legal_uniform=sum(p2023$spend*legal_fraction),gross=sum(p2023$spend),primary_any=sum(p2023$spend*p2023$any_pending),legal_any=sum(p2023$spend*ifelse(p2023$product_id=='imbruvica',legal>0,p2023$any_pending))),'V5_imbruvica_finance_sensitivity')
 # Prior versus new spend and exposure, using same source/cohort snapshots.
 if(nzchar(V5_OLD_RUN)){
   old <- read_csv(file.path(V5_OLD_RUN,'01_data/economic_panel_D.csv'),show_col_types=FALSE)
   old_manifest <- read_csv(file.path(V5_OLD_RUN,'02_audit/source_manifest.csv'),show_col_types=FALSE)
   gethash<-function(s) unique(s$sha256[s$file=='CMS_PartD_2024.csv'])
   if(length(gethash(old_manifest))!=1L||!identical(gethash(old_manifest),gethash(SOURCES)))stop('Prior/current CMS source hash mismatch')
   oldreg <- read_csv(file.path(V5_OLD_RUN,'01_data/fda_annotated.csv'),show_col_types=FALSE)
   stopifnot(setequal(oldreg$indication_id,reg$indication_id))
   for(src in c('FDA_converted.html','FDA_withdrawn.html','FDA_ongoing.html','FDA_other.html')){
     h0<-unique(old_manifest$sha256[old_manifest$file==src]);h1<-unique(SOURCES$sha256[SOURCES$file==src]);stopifnot(length(h0)==1L,identical(h0,h1))
   }

   x<-old |> select(product_id,year,old_spend=spend,old_pending=any_pending) |> full_join(pd |> select(product_id,fda_brand,year,new_spend=spend,new_pending=any_pending,unresolved_same_brand),by=c('product_id','year'))
   x<-x |> mutate(change=if_else(!is.na(old_spend)&!is.na(new_spend),new_spend-old_spend,NA_real_),coverage_change=case_when(is.na(old_spend)&!is.na(new_spend)~'newly_observed',!is.na(old_spend)&is.na(new_spend)~'no_longer_observed',!is.na(old_spend)&!is.na(new_spend)~'both',TRUE~'neither'))
   write(x,'V5_old_new_product_year')
   summarize_v <- function(z,tag){z |> filter(!is.na(spend)) |> group_by(year) |> summarise(products=n_distinct(product_id),gross=sum(spend),pending=sum(spend*any_pending),share=pending/gross,.groups='drop') |> mutate(version=tag)}
   v<-bind_rows(summarize_v(old,'V4.1 exact links'),summarize_v(pd,'V5 formulation-aware'))
   write(v,'V5_old_new_annual')
   bal_ids <- intersect(old |> filter(!is.na(spend)) |> count(product_id) |> filter(n==5L) |> pull(product_id),pd |> filter(!is.na(spend)) |> count(product_id) |> filter(n==5L) |> pull(product_id))
   bv <- bind_rows(summarize_v(old |> filter(product_id%in%bal_ids),'V4.1 exact links'),summarize_v(pd |> filter(product_id%in%bal_ids),'V5 formulation-aware'))
   write(bv,'V5_common_balanced_old_new_annual')
   ep <- function(d){d |> filter(year %in% c(2020:2022,2024)) |> mutate(period=ifelse(year==2024,'Post','Emergency')) |> group_by(version,period) |> summarise(share=sum(pending)/sum(gross),gross=sum(gross),.groups='drop') |> pivot_wider(names_from=period,values_from=c(share,gross)) |> mutate(change_pp=100*(share_Post-share_Emergency))}
   write(ep(bv),'V5_common_balanced_change')
   strict_ids <- setdiff(bal_ids,unique(pd$product_id[pd$unresolved_same_brand %in% TRUE]))
   if(length(strict_ids)>0L){
     sv <- bind_rows(summarize_v(old |> filter(product_id%in%strict_ids),'V4.1 exact links'),summarize_v(pd |> filter(product_id%in%strict_ids),'V5 formulation-aware'))
     write(ep(sv),'V5_common_balanced_exclude_unresolved_brand')
   }

   g<-ggplot(v,aes(year,share,colour=version))+geom_line(linewidth=1.1)+geom_point(size=2.8)+scale_y_continuous(labels=scales::label_percent(),limits=c(0,1))+scale_x_continuous(breaks=2020:2024)+scale_colour_manual(values=c('V4.1 exact links'='#66788A','V5 formulation-aware'='#137F78'))+labs(title='S02 | Effect of formulation-aware linkage',subtitle='Same FDA cohort and CMS release; observed coverage may differ',x=NULL,y='Pending-product share of observed gross spending',colour=NULL,caption='Exploratory comparison. Different linkage rules change coverage; not indication-level spending.')+theme_minimal(base_size=12)+theme(legend.position='bottom',plot.title=element_text(face='bold'),plot.caption=element_text(hjust=0,size=8))
   for(ext in c('pdf','png','tiff')){
    dest<-D(paste0('04_figures/S02_linkage_impact.',ext));if(ext=='tiff')ggsave(dest,g,width=10,height=6,dpi=600,compression='lzw',bg='white')else ggsave(dest,g,width=10,height=6,dpi=300,bg='white')
   }
 }
 TRUE
})

# 12. AUDIT AND HANDOFF --------------------------------------------------------
# Explicit source and analysis gates. A successful run is NOT a publication claim.
get_review <- function(name){p<-D(file.path('07_review',paste0(name,'.csv')));if(file.exists(p))read_csv(p,show_col_types=FALSE,col_types=cols(.default=col_character()))else NULL}
other_review <- get_review('other_fda_review')
other_complete <- !is.null(other_review)&&!is.null(fda_parts$other)&&nrow(other_review)==nrow(fda_parts$other)&&all(other_review$review_decision%in%c('exclude_schedule','include_separate_review','duplicate','other_documented')&!is.na(other_review$review_reason)&other_review$review_reason!='')
# Inclusion of new Other records requires an explicit protocol amendment and code change.
other_resolved <- other_complete&&!any(other_review$review_decision=='include_separate_review')
reviewed_molecular <- !is.null(cohort)&&'marker_reviewed'%in%names(cohort)&&all(cohort$marker_reviewed)
link_reviewed <- !is.null(ld)&&nrow(ld$accepted)>0&&isTRUE(all(ld$decisions$reviewed))
financial_observed <- !is.null(pd)&&any(!is.na(pd$spend))
gates <- tibble(gate=c('FDA three tables extracted','FDA Other table retrieved','Other records resolved by author review','CMS Part D acquired and schema checked','At least one product-year financial observation','Every candidate linkage reviewed','All cohort biomarkers reviewed','Independent source/cohort completeness review signed','Prediction protocol and validation','Publication readiness'),
  passed=c(!is.null(reg),!is.null(fda_parts$other),other_resolved,!is.null(fd),financial_observed,link_reviewed,reviewed_molecular,CFG$review_signed,FALSE,FALSE),
  requirement=c('Verify counts, date definitions, cohort history and official general AA crosscheck','Audit schedule/formulation and unusual indications','Document decisions; if new indications are required, amend code before reporting','Verify hash and 2024 release; no secondary substitute','Coverage must be reported; missing is not zero','Review exact, ambiguous, generic-only and unmatched candidates','Independent indication-level biomarker annotation','Document ethics, literature novelty, all product histories and CRediT','Optional; separate design required, do not claim AI results','Always FALSE in this draft pipeline; author and journal checks are external'))
write(gates,'submission_gates','02_audit')
# Explicit output inventory; distinguish missing, generated and review-gated outputs.
expected <- c('01_data/fda_cohort.csv','01_data/fda_annotated.csv','01_data/product_year_regulatory.csv',
  '01_data/economic_panel_D.csv','01_data/economic_panel_B.csv','01_data/chembl_pharmacological_targets.csv',
  '03_tables/table_annual_part_d.csv','03_tables/table_annual_part_b_SEPARATE.csv','03_tables/table_landmarks.csv',
  '03_tables/table_molecular_finance_provisional.csv','05_models/cause_specific_1.rds','05_models/cause_specific_2.rds')
fig_stems <- c('F01_regulatory_cohort','F02_competing_risk','F03_exposure_heatmap','F04_annual_spending','F05_temporal_bounds','F06_concentration','F07_linkage_coverage','F08_molecular_spending_PROVISIONAL','F09_top_pending_products')
expected <- c(expected,as.vector(outer(paste0('04_figures/',fig_stems),c('.pdf','.png','.tiff'),paste0)))
# Copy review templates into the run (raw cache stays local). Never overwrite shared decisions.
review_dir <- D('02_audit/review_snapshot'); dir.create(review_dir,showWarnings=FALSE)
review_files <- list.files(D('07_review'),pattern='\\.csv$',full.names=TRUE)
if(length(review_files)) file.copy(review_files,review_dir,overwrite=FALSE)
# Spreadsheet convenience: CSVs remain canonical. Excel export is optional.
step('excel_export',function(){
  paths<-list.files(D('03_tables'),pattern='\\.csv$',full.names=TRUE)
  if(!length(paths)) {
    record('excel_export','SKIPPED','No manuscript table CSVs in this run; inspect earlier stages')
    return(NULL)
  }
  nm<-make.unique(substr(tools::file_path_sans_ext(basename(paths)),1,26),sep='_')
  sheets<-setNames(lapply(paths,function(p)read_csv(p,show_col_types=FALSE)),nm)
  writexl::write_xlsx(sheets,D('06_report/OncoFinance_Tables.xlsx'));TRUE
})
expected <- c(expected,'06_report/OncoFinance_Tables.xlsx')
write(tibble(path=expected,created=vapply(expected,function(x)file.exists(D(x)),logical(1))), 'expected_output_inventory','02_audit')
# Narrative uses only values actually generated by this run.
lines <- c('# OncoFinance: automated research handoff','',paste('Run:',format(Sys.time(),tz='UTC',usetz=TRUE)),paste('Fixed follow-up cutoff:',CFG$cutoff),'',
           '**NOT SUBMISSION READY.** This report is a draft and does not establish novelty, complete regulatory histories, causal effects, net payer cost, or spending attributable to specific indications.','')
if (!is.null(cohort)) {
  lines<-c(lines,'## Regulatory cohort',paste('Indications:',nrow(cohort),'; products:',n_distinct(cohort$product_id)),paste('Converted:',sum(cohort$event==1),'; withdrawn:',sum(cohort$event==2),'; censored:',sum(cohort$event==0)),'')
} else {
  lines<-c(lines,'## Regulatory cohort','BLOCKED: no full extracted FDA cohort. No pilot substitution.','')
}
if(!is.null(annual_d)){
  money<-function(x)ifelse(is.na(x),'NA',paste0('$',formatC(x,format='f',digits=0,big.mark=',')))
  lines<-c(lines,'## Part D: observed linked financial cohort','| Year | Observed / eligible products | Observed gross spending | Any-pending product spending | Temporal lower | Temporal upper |','|---|---:|---:|---:|---:|---:|',
    vapply(seq_len(nrow(annual_d)),function(i){r<-annual_d[i,];paste0('| ',r$year,' | ',r$observed_products,' / ',r$eligible_products,' | ',money(r$observed_cohort_spend),' | ',money(r$any_pending_product_spend),' | ',money(r$temporal_lower),' | ',money(r$temporal_upper),' |')},character(1)),
    '','Bounds apply only to observed matched amounts, conditional on complete histories; they are not whole-program or indication-specific bounds. Uniform spending is a scenario, not an identified value.','')
}else lines<-c(lines,'## Part D','BLOCKED: full financial integration unavailable. No synthetic or secondary spending inserted.','')
if(is.null(fb)) {
  lines <- c(lines,'## Part B','BLOCKED: annual source not acquired or schema invalid.','')
} else {
  lines <- c(lines,'## Part B (separate HCPCS analysis)',paste('Retained HCPCS codes:',n_distinct(fb$billing_code)),
    paste('Candidate links:',if(is.null(lb)) 0L else nrow(lb$decisions)),paste('Independently approved links:',if(is.null(lb)) 0L else nrow(lb$accepted)),
    'Part B is not combined with Part D. Unreviewed billing-code candidates are not treated as product expenditure.','')
}
lines<-c(lines,'## Next paper-development step','1. Read stage_status.csv, submission_gates.csv, source_manifest.csv and all linkage/coverage audits.','2. Independently verify FDA counts, historical indication completeness and product links; adjudicate biomarker and Other records.','3. Check spending dictionary, missingness and coverage. Review manuscript scope and preregister the protocol before confirmatory interpretation.','4. Re-run on the same cache after review; compare runs and record protocol changes.','5. Share the compact handoff ZIP with the analysis reviewer. Raw source files remain local.','')
writeLines(lines,D('06_report/Research_Handoff.md'))
writeLines(capture.output(sessionInfo()),D('02_audit/sessionInfo.txt'))
record('handoff','OK','Research outputs are drafts; no automatic submission approval')
# Self-contained compact handoff: no raw files or large API caches.
# Use utils::zip when system zip is available; R package zip fallback if not.
step('handoff_zip',function(){
  root_run <- dirname(D('06_report')); out<-file.path(root_run,'OncoFinance_Handoff.zip')
  paths<-unlist(lapply(c('01_data','02_audit','03_tables','04_figures','05_models','06_report'),function(x)list.files(D(x),recursive=TRUE,full.names=TRUE)))
  # Exclude large raw-normalized all-CMS financial file; reproducible source manifest retained.
  paths<-paths[!grepl('cms_[BD]_long\\.csv$',paths)]
  # Include PDF, PNG and TIFF unless explicitly disabled.
  if(!CFG$include_tiff) paths<-paths[!grepl('\\.tiff$',paths,ignore.case=TRUE)]
  if(!requireNamespace('zip',quietly=TRUE))install.packages('zip')
  zip::zipr(out,files=paths,root=root_run,include_directories=FALSE,mode='mirror')
  stopifnot(file.exists(out),file.info(out)$size>0)
  if(!file.copy(out,file.path(CFG$root,'OncoFinance_Handoff_LATEST.zip'),overwrite=TRUE)) logmsg('WARNING: Latest alias not copied; use timestamped ZIP')
  logmsg('Handoff ZIP:',out);out
})
logmsg('FINISHED. Open:',D('06_report/Research_Handoff.md'))
cat('\n==============================================\n',
    'ONCOFINANCE RUN FINISHED (DRAFT)\n',
    'Root: ',CFG$root,'\n',
    'Read: ',D('06_report/Research_Handoff.md'),'\n',
    'Audit: ',D('02_audit/stage_status.csv'),'\n',
    'Gates: ',D('02_audit/submission_gates.csv'),'\n',
    'Share: ',file.path(dirname(D('06_report')),'OncoFinance_Handoff.zip'),' (if ZIP step succeeded)\n',
    '==============================================\n',sep='')


}) # master
V5_MASTER_RUN <- readLines(file.path(V5_ROOT,'LATEST_RUN.txt'),warn=FALSE)[1]
required <- c('01_data/economic_panel_D.csv','01_data/fda_annotated.csv','01_data/chembl_pharmacological_targets.csv','03_tables/V5_calquence_reconciliation.csv','02_audit/stage_status.csv')
if(!all(file.exists(file.path(V5_MASTER_RUN,required))))stop('V5 validation incomplete. Send ',file.path(V5_MASTER_RUN,'OncoFinance_Handoff.zip'),' and stage_status.csv; do not use old outputs.')
master_status <- readr::read_csv(file.path(V5_MASTER_RUN,'02_audit/stage_status.csv'),show_col_types=FALSE)
if(!any(master_status$stage=='V5_validation'&master_status$status=='OK'))stop('V5 validation did not pass. Send ',file.path(V5_MASTER_RUN,'OncoFinance_Handoff.zip'),'; downstream outputs intentionally withheld.')
# Stage tracking: never substitute an older extension if this execution fails.
V5_STAGES <- data.frame(module=character(),state=character(),message=character())
run_extension <- function(n,expr){
  state<-'OK'; msg<-''
  tryCatch(force(expr),error=function(e){state<<-'BLOCKED';msg<<-conditionMessage(e);message(n,': ',msg)})
  V5_STAGES <<- rbind(V5_STAGES,data.frame(module=n,state=state,message=msg));invisible(state)
}
V5_COVID_BEFORE <- list.dirs(file.path(V5_ROOT,'COVID_extension'),recursive=FALSE,full.names=TRUE)
V5_ADV_BEFORE <- list.dirs(file.path(V5_ROOT,'Advanced_extension'),recursive=FALSE,full.names=TRUE)
V5_ROB_BEFORE <- list.dirs(file.path(V5_ROOT,'Robustness_extension'),recursive=FALSE,full.names=TRUE)
cat('\n===== V5 COVID =====\n')
run_extension('COVID',{
# OncoFinance COVID-era extension | standalone, non-destructive | research draft
# Source this file after V4.1. It finds the newest complete input run automatically.
local({
ROOT <- V5_ROOT
INPUT_RUN <- V5_MASTER_RUN # optional exact run folder, otherwise newest complete run
CUTOFF <- as.Date('2026-12-09')
B <- 2000L
set.seed(20261210)
pkgs <- c('readr','dplyr','tidyr','ggplot2','scales','zip')
missing <- pkgs[!vapply(pkgs,requireNamespace,logical(1),quietly=TRUE)]
if(length(missing)) install.packages(missing,repos='https://cloud.r-project.org')
suppressPackageStartupMessages({library(readr);library(dplyr);library(tidyr);library(ggplot2)})
need <- c('01_data/fda_annotated.csv','01_data/economic_panel_D.csv','03_tables/table_annual_part_d.csv','02_audit/config.txt')
if(!nzchar(INPUT_RUN)) {
 dirs <- sort(list.dirs(file.path(ROOT,'runs'),recursive=FALSE,full.names=TRUE),decreasing=TRUE)
 dirs <- dirs[vapply(dirs,function(x) all(file.exists(file.path(x,need))),logical(1))]
 if(!length(dirs)) stop('No complete V4.1 run found. Keep the original runs folder.')
 INPUT_RUN <- dirs[1]
}
stopifnot(all(file.exists(file.path(INPUT_RUN,need))))
# Check fixed cutoff in original config; require explicit update for different releases.
config <- paste(readLines(file.path(INPUT_RUN,'02_audit/config.txt'),warn=FALSE),collapse=' ')
if(!grepl(as.character(as.numeric(CUTOFF)),config,fixed=TRUE)) stop('Original cutoff differs; review CUTOFF before running.')
OUT <- file.path(ROOT,'COVID_extension',paste0(format(Sys.time(),'%Y%m%d_%H%M%S'),'_',Sys.getpid()))
dir.create(file.path(OUT,'tables'),recursive=TRUE,showWarnings=FALSE)
dir.create(file.path(OUT,'figures'),recursive=TRUE,showWarnings=FALSE)
read <- function(x) read_csv(file.path(INPUT_RUN,x),show_col_types=FALSE)
write <- function(x,n) write_csv(x,file.path(OUT,'tables',paste0(n,'.csv')))
a <- read(need[1]); p <- read(need[2]); annual <- read(need[3])
stopifnot(!anyDuplicated(a$indication_id),!anyDuplicated(p[c('product_id','year')]),all(p$spend[!is.na(p$spend)]>=0))
a <- a |> mutate(approval_date=as.Date(approval_date),end_date=as.Date(end_date))
stopifnot(all(a$end_date>=a$approval_date),all(a$end_date<=CUTOFF),all(a$event%in%0:2))
levels_era <- c('Pre','Emergency','Transition','Post-emergency')
era <- function(y) factor(case_when(y<=2019~'Pre',y<=2022~'Emergency',y==2023~'Transition',TRUE~'Post-emergency'),levels=levels_era)
co <- a |> filter(between(approval_year,2017,2024)) |> mutate(era=era(approval_year),marker_detected=!is.na(marker_candidates)&marker_candidates!='')
counts <- co |> group_by(approval_year,era) |> summarise(n=n(),marker_n=sum(marker_detected),marker_share=mean(marker_detected),.groups='drop')
write(counts,'annual_approvals')
# 365/730-day fixed follow-up, restricted to fully observable horizons.
risks <- list(); j <- 0L
for(h in c(365L,730L)) for(e in levels_era) {
 d <- co |> filter(era==e,approval_date+h<=CUTOFF) |> mutate(outcome=if_else(event!=0L&followup_days<=h,as.integer(event),0L))
 if(!nrow(d)) next
 g <- as.matrix(table(d$product_id,factor(d$outcome,levels=0:2)))
 boots <- replicate(B,{v<-colSums(g[sample.int(nrow(g),nrow(g),replace=TRUE),,drop=FALSE]);v/sum(v)})
 for(k in c(1L,2L,0L)) {
  j<-j+1L; v<-sum(d$outcome==k); q<-quantile(boots[k+1L,],c(.025,.975),names=FALSE)
  risks[[j]]<-tibble(era=e,horizon_days=h,n=nrow(d),products=nrow(g),outcome=c('Unresolved','Conversion','Withdrawal')[k+1L],count=v,share=v/nrow(d),lo=q[1],hi=q[2],degenerate_interval=q[1]==q[2])
 }
}
risk<-bind_rows(risks); write(risk,'fixed_horizon_outcomes')
# Exact US emergency-end sensitivity. Cohort limited to 2017–2024 in all analyses.
sens<-co |> mutate(era=case_when(approval_date<as.Date('2020-03-11')~'Pre',approval_date<as.Date('2023-05-12')~'Emergency',TRUE~'Post-emergency'),outcome=if_else(event!=0L&followup_days<=365,as.integer(event),0L)) |> count(era,outcome) |> complete(era,outcome=0:2,fill=list(n=0)) |> group_by(era) |> mutate(share=n/sum(n)) |> ungroup()
write(sens,'exact_date_sensitivity')
# Event calendar versus approval cohort: person-time from all historical records.
rates<-bind_rows(lapply(2017:2024,function(y){lo<-as.Date(paste0(y,'-01-01'));hi<-as.Date(paste0(y+1,'-01-01')); days<-sum(pmax(0,pmin(as.numeric(a$end_date),as.numeric(hi))-pmax(as.numeric(a$approval_date),as.numeric(lo))))
 stopifnot(days>0); tibble(year=y,outcome=c('Conversion','Withdrawal'),events=vapply(1:2,function(k) as.integer(sum(a$event==k&a$end_date>=lo&a$end_date<hi)),integer(1)),indication_years=days/365.25) |> mutate(rate=100*events/indication_years)}))
write(rates,'calendar_event_rates')
# All linked rows versus fixed complete observed panel (missing is not zero).
obs<-p |> filter(!is.na(spend)); ids<-obs |> group_by(product_id) |> summarise(n_year=n_distinct(year),.groups='drop') |> filter(n_year==5L)
stopifnot(setequal(unique(p$year),2020:2024),nrow(ids)>0)
bal<-obs |> semi_join(ids,by='product_id'); bn<-paste('Balanced',nrow(ids))
f<-bind_rows(mutate(obs,panel='All observed'),mutate(bal,panel=bn)) |> group_by(panel,year) |> summarise(n=n(),nominal=sum(spend),real=sum(spend_2024_usd),any_pending_spend=sum(spend[any_pending]),real_any=sum(spend_2024_usd[any_pending]),lower=sum(temporal_lower_usd)/nominal,upper=sum(temporal_upper_usd)/nominal,share=any_pending_spend/nominal,.groups='drop')
write(f,'financial_panels')
periods<-f |> mutate(era=era(year)) |> group_by(panel,era) |> summarise(years=n_distinct(year),nominal_sum=sum(nominal),real_sum=sum(real),any_sum=sum(any_pending_spend),real_any_sum=sum(real_any),.groups='drop') |> mutate(mean_annual_real=real_sum/years,mean_annual_real_any=real_any_sum/years,weighted_nominal_share=any_sum/nominal_sum)
write(periods,'financial_era_comparison')
change<-bal |> select(product_id,fda_brand,year,spend_2024_usd) |> filter(year%in%c(2020,2024)) |> pivot_wider(names_from=year,values_from=spend_2024_usd,names_prefix='y') |> mutate(delta=y2024-y2020) |> arrange(delta)
write(change,'balanced_product_change')
# Figure styling and exports. PDF, 300-dpi PNG, 600-dpi TIFF.
th<-theme_minimal(base_size=12)+theme(panel.grid.minor=element_blank(),plot.title.position='plot',plot.title=element_text(face='bold'),legend.position='bottom',plot.caption=element_text(hjust=0,size=9),axis.title=element_text(face='bold'))
cap<-'Draft | FDA Project Confirm and CMS Part D; provisional cohort and financial links.'
cols<-c(Conversion='#187e75',Withdrawal='#b44559',Unresolved='#cbd4df')
shade<-function(){annotate('rect',xmin=c(2016.5,2019.5,2022.5,2023.5),xmax=c(2019.5,2022.5,2023.5,2024.5),ymin=-Inf,ymax=Inf,fill=c('#34618b','#bd6a2f','#8996a4','#187e75'),alpha=.07)}
fig<-function(g,name,w=9,h=5){for(ext in c('pdf','png','tiff')){path<-file.path(OUT,'figures',paste0(name,'.',ext)); if(ext=='tiff') ggsave(path,g,width=w,height=h,dpi=600,compression='lzw',bg='white') else ggsave(path,g,width=w,height=h,dpi=300,bg='white')}}
fig(ggplot(counts,aes(approval_year))+shade()+geom_col(aes(y=n),fill='#cbd4df',width=.7)+geom_col(aes(y=marker_n),fill='#34618b',width=.7)+geom_text(aes(y=n,label=n),vjust=-.5)+scale_x_continuous(breaks=2017:2024)+expand_limits(y=max(counts$n)+4)+labs(title='F10 | Approval activity across COVID-19 eras',x=NULL,y='Indications',caption=paste(cap,'Dark bars: rule-detected molecular marker; not validated eligibility.'))+th,'F10_approval_activity')
rr<-risk |> filter(horizon_days==730) |> mutate(era=factor(era,levels=rev(levels_era)),outcome=factor(outcome,levels=c('Unresolved','Withdrawal','Conversion')))
fig(ggplot(rr,aes(share,era,fill=outcome))+geom_col(width=.65)+geom_text(aes(label=if_else(share>=.055,paste0(scales::percent(share,accuracy=1),' (',count,')'),'')),position=position_stack(vjust=.5),size=3.1)+scale_fill_manual(values=cols)+scale_x_continuous(labels=scales::label_percent())+labs(title='F11 | Outcomes at the same 730-day horizon',x='Share of eligible indications',y=NULL,fill=NULL,caption=paste(cap,'Only fully observable horizons; descriptive comparison.'))+th,'F11_fixed_horizon')
fig(ggplot(rates,aes(year,rate,colour=outcome))+shade()+geom_line(linewidth=1)+geom_point(size=2.5)+scale_color_manual(values=cols)+scale_x_continuous(breaks=2017:2024)+labs(title='F12 | Regulatory resolution intensity',x=NULL,y='Events per 100 indication-years',colour=NULL,caption=paste(cap,'Risk time from all historical indications.'))+th,'F12_resolution_intensity')
ff<-f |> select(panel,year,real,real_any) |> pivot_longer(c(real,real_any),names_to='metric',values_to='usd') |> mutate(metric=recode(metric,real='Total',real_any='Any pending'))
fig(ggplot(ff,aes(year,usd/1e9,colour=panel,linetype=metric))+shade()+geom_line(linewidth=1)+geom_point()+scale_x_continuous(breaks=2020:2024)+coord_cartesian(xlim=c(2019.5,2024.5))+labs(title='F13 | Real expenditure: dynamic vs balanced panel',x=NULL,y='Billions (2024 USD)',colour=NULL,linetype=NULL,caption=paste(strwrap(paste(cap,'No pre-2020 spending data. Any-pending is product-level annual spending.'),width=100),collapse='\n'))+th,'F13_real_spending')
allf<-f |> filter(panel=='All observed'); coverage<-annual |> transmute(year,coverage=observed_products/eligible_products)
fig(ggplot(f,aes(year,share,colour=panel))+shade()+geom_ribbon(data=allf,aes(x=year,ymin=lower,ymax=upper),inherit.aes=FALSE,fill='#34618b',alpha=.15)+geom_line(linewidth=1)+geom_point()+geom_line(data=coverage,aes(year,coverage),inherit.aes=FALSE,linetype='dotted',colour='#bd6a2f',linewidth=1)+scale_y_continuous(labels=scales::label_percent(),limits=c(0,1))+scale_x_continuous(breaks=2020:2024)+coord_cartesian(xlim=c(2019.5,2024.5))+labs(title='F14 | Spending exposure share and linkage coverage',x=NULL,y='Share',colour=NULL,caption=paste(strwrap(paste(cap,'Orange dotted = linkage coverage; band = timing bounds, not indication spending.'),width=100),collapse='\n'))+th,'F14_exposure_shares')
top<-bind_rows(head(change,5),tail(change,5)) |> distinct(product_id,.keep_all=TRUE)
fig(ggplot(top,aes(delta/1e9,reorder(fda_brand,delta),fill=delta>=0))+geom_col()+geom_vline(xintercept=0,colour='grey45')+scale_fill_manual(values=c('TRUE'='#187e75','FALSE'='#b44559'),guide='none')+labs(title='F15 | Largest spending shifts in the balanced panel',x='2024 minus 2020 (billions, 2024 USD)',y=NULL,caption=paste(cap,'2020 is an emergency-era year, not a pre-COVID baseline.'))+th,'F15_product_spending_changes',9,6)
# Explicit missing pre-era financial baseline. Do not invent or extrapolate.
write(tibble(component=c('Pre-COVID financial baseline','Part B spending','Causal COVID effect','Publication readiness'),status=c('BLOCKED: historical Part D release needed','Not included: HCPCS review pending','Not identified: descriptive study','Not ready: independent validation pending')),'extension_gates')
writeLines(c('Research draft only.',paste('Input run:',INPUT_RUN),paste('Cutoff:',CUTOFF),'Calendar eras: 2017-19; 2020-22; 2023 transition; 2024 post-emergency.','Bootstrap resamples products within eras. Zero-event or degenerate intervals are not proof of zero population risk.','Part D gross spending not net costs, and not indication-specific. No pre-2020 finance in this release.','Historical archive: https://doi.org/10.3886/E227922V1','No original data or scripts modified.'),file.path(OUT,'README.txt'))
writeLines(capture.output(sessionInfo()),file.path(OUT,'sessionInfo.txt'))
files<-list.files(OUT,recursive=TRUE,full.names=TRUE); zip::zipr(file.path(ROOT,'OncoFinance_COVID_Handoff_LATEST.zip'),files,root=OUT,mode='cherry-pick');cat('\nCOVID EXTENSION COMPLETE\n',OUT,'\n',file.path(ROOT,'OncoFinance_COVID_Handoff_LATEST.zip'),'\n')
})


})
cat('\n===== V5 ADVANCED =====\n')
run_extension('Advanced',{
# OncoFinance | Advanced R extension F16-F20 | V1.1 F17 fix | research draft
# Bacem Saada, Ghazoua Ouerghi, Dhekra Ben Amara
# Source once in RStudio. Does not modify prior runs or require Python.
local({
ROOT <- V5_ROOT
INPUT_RUN <- V5_MASTER_RUN # optional: exact original V4.1 run folder
B <- 1000L
set.seed(20261210)
pkgs <- c('readr','dplyr','tidyr','ggplot2','scales','sandwich','zip','writexl')
missing <- pkgs[!vapply(pkgs,requireNamespace,logical(1),quietly=TRUE)]
if(length(missing)) install.packages(missing,repos='https://cloud.r-project.org')
stopifnot(all(vapply(pkgs,requireNamespace,logical(1),quietly=TRUE)))
suppressPackageStartupMessages({library(readr);library(dplyr);library(tidyr);library(ggplot2)})
need <- c('01_data/fda_annotated.csv','01_data/economic_panel_D.csv','01_data/chembl_pharmacological_targets.csv')
if(!nzchar(INPUT_RUN)) {
  dirs <- sort(list.dirs(file.path(ROOT,'runs'),recursive=FALSE,full.names=TRUE),decreasing=TRUE)
  dirs <- dirs[vapply(dirs,function(x) all(file.exists(file.path(x,need))),logical(1))]
  if(!length(dirs)) stop('No original complete V4.1 run found. Keep ROOT/runs intact.')
  INPUT_RUN <- dirs[1]
}
stopifnot(all(file.exists(file.path(INPUT_RUN,need))))
OUT <- file.path(ROOT,'Advanced_extension',paste0(format(Sys.time(),'%Y%m%d_%H%M%S'),'_',Sys.getpid()))
for(d in c('tables','figures','audit','models')) dir.create(file.path(OUT,d),recursive=TRUE,showWarnings=FALSE)
read <- function(n) read_csv(file.path(INPUT_RUN,'01_data',n),show_col_types=FALSE,guess_max=10000)
write <- function(x,n) write_csv(x,file.path(OUT,'tables',paste0(n,'.csv')))
A <- read('fda_annotated.csv'); P <- read('economic_panel_D.csv'); M <- read('chembl_pharmacological_targets.csv')
stopifnot(!anyDuplicated(A$indication_id),!anyDuplicated(P[c('product_id','year')]))
A <- A |> mutate(approval_date=as.Date(approval_date),end_date=as.Date(end_date),marker=as.integer(!is.na(marker_candidates)&nzchar(marker_candidates)))
stopifnot(!anyNA(A[c('approval_date','end_date','event','product_id','followup_days')]),all(A$end_date>=A$approval_date),all(A$event %in% 0:2),all(A$followup_days==as.numeric(A$end_date-A$approval_date)))
obs <- P |> filter(!is.na(spend),year %in% 2020:2024)
stopifnot(nrow(obs)>0,all(is.finite(obs$spend)),all(obs$spend>=0),!anyNA(obs$any_pending),all(obs$any_pending %in% c(TRUE,FALSE)),setequal(obs$year,2020:2024))
E <- c('Pre','Emergency','Transition','Post-emergency'); EC <- setNames(c('#345D89','#BC713B','#8995A4','#137F78'),E)
NAVY <- '#23364B'; TEAL <- '#137F78'; RED <- '#AD4058'; GREY <- '#697A8D'
era <- function(y) factor(ifelse(y<=2019,E[1],ifelse(y<=2022,E[2],ifelse(y==2023,E[3],E[4]))),levels=E)
cap <- function(x) paste(strwrap(x,width=105),collapse='\n')
TH <- theme_minimal(base_size=11)+theme(plot.title=element_text(face='bold',colour=NAVY,size=15),plot.subtitle=element_text(colour=GREY),plot.caption=element_text(hjust=0,colour=GREY,size=8),panel.grid.minor=element_blank(),panel.grid.major.x=element_blank(),legend.position='bottom',plot.margin=margin(12,18,12,12),strip.text=element_text(face='bold'))
fig <- function(g,n,w=10,h=6) {
  for(ext in c('pdf','png','tiff')) {
    f <- file.path(OUT,'figures',paste0(n,'.',ext))
    if(ext=='pdf') ggsave(f,g,width=w,height=h,device='pdf',bg='white',limitsize=FALSE)
    if(ext=='png') ggsave(f,g,width=w,height=h,dpi=300,bg='white',limitsize=FALSE)
    if(ext=='tiff') ggsave(f,g,width=w,height=h,dpi=600,compression='lzw',bg='white',limitsize=FALSE)
  }
}
status <- tibble(stage=character(),state=character(),message=character())
step <- function(n,fn) {
  cat('\n---',n,'---\n'); msg <- ''; state <- 'OK'
  value <- tryCatch(fn(),error=function(e){msg <<- conditionMessage(e);state <<- 'BLOCKED';message(msg);NULL})
  status <<- bind_rows(status,tibble(stage=n,state=state,message=msg));value
}
# Shared candidate ChEMBL targets: do not confuse with indication biomarkers.
links <- M |> filter(mapping=='exact_preferred_name',!is.na(target_id),nzchar(target_id),!is.na(target_name),nzchar(target_name)) |> distinct(product_id,target_id,.keep_all=TRUE) |> select(product_id,target_id,target_name)
labels <- links |> group_by(target_id) |> summarise(target_name=first(target_name),.groups='drop')
links <- links |> select(-target_name) |> left_join(labels,by='target_id')
ids <- obs |> count(product_id,name='n_year') |> filter(n_year==5L) |> pull(product_id)
bal <- obs |> filter(product_id %in% ids)
stopifnot(length(ids)>0,nrow(bal)==5*length(ids))
write(tibble(products=length(ids),observations=nrow(bal),total_observed_products=n_distinct(obs$product_id)),'balanced_panel_audit')
# F16: a bipartite network, with separate product and target nodes.
step('F16 molecular network',function(){
  top <- obs |> filter(year==2024) |> arrange(desc(spend),product_id) |> slice_head(n=12) |> select(product_id,fda_brand,spend,any_pending)
  net <- top |> left_join(links,by='product_id') |> mutate(target_id=coalesce(target_id,'Unmapped'),target_name=coalesce(target_name,'Unmapped / no target'))
  write(net,'F16_network_edges')
  yp <- top |> mutate(yp=seq(1,0,length.out=n()),status=ifelse(any_pending,'Any pending indication','No pending indication'),lab=sprintf('%s   $%.2fB',fda_brand,spend/1e9))
  yt <- net |> group_by(target_id,target_name) |> summarise(n=n_distinct(product_id),.groups='drop') |> arrange(desc(n),target_id) |> mutate(yt=seq(1,0,length.out=n()),lab=vapply(target_name,function(s)paste(strwrap(s,width=35),collapse='\n'),character(1)))
  ed <- net |> left_join(yp |> select(product_id,yp,status),by='product_id') |> left_join(yt |> select(target_id,yt),by='target_id')
  g <- ggplot()+geom_curve(data=ed,aes(x=0,y=yp,xend=1,yend=yt,colour=status),curvature=.12,alpha=.28,linewidth=.65)+geom_point(data=yp,aes(0,yp,size=spend,colour=status))+geom_point(data=yt,aes(1,yt),colour=GREY,size=2.5)+geom_text(data=yp,aes(-.035,yp,label=lab),hjust=1,size=3.2)+geom_text(data=yt,aes(1.035,yt,label=lab),hjust=0,size=2.8)+annotate('text',x=0,y=1.085,label='Products / gross spending',fontface='bold',colour=NAVY,size=3.6)+annotate('text',x=1,y=1.085,label='ChEMBL candidate targets',fontface='bold',colour=NAVY,size=3.6)+scale_colour_manual(values=c('Any pending indication'=RED,'No pending indication'=TEAL))+scale_size_continuous(range=c(3,9),guide='none')+coord_cartesian(xlim=c(-.76,1.9),ylim=c(-.07,1.13),clip='off')+labs(title='F16 | Molecular pharmacology of highest-spending products',subtitle='12 highest-spending provisionally linked Medicare Part D products, 2024',colour=NULL,caption=cap('Exact-name candidate pharmacological targets; not validated biomarkers. Spending is shown once per product and is not allocated by the edges.'))+TH+theme(axis.text=element_blank(),axis.title=element_blank(),panel.grid=element_blank())
  fig(g,'F16_molecular_network',12,max(8,nrow(yt)*.38));TRUE
})
# F17: nonparametric Aalen-Johansen with competing events and product-cluster bootstrap.
aj <- function(t,ev,grid) {
  stopifnot(length(t)>0,length(t)==length(ev));o<-order(t);t<-t[o];ev<-ev[o]
  u<-sort(unique(t));risk<-length(t)-findInterval(u-1e-8,t)
  d1<-tabulate(match(t[ev==1],u),nbins=length(u));d2<-tabulate(match(t[ev==2],u),nbins=length(u))
  s<-cumprod(1-(d1+d2)/risk);prior<-c(1,head(s,-1L));i<-findInterval(grid,u)+1L
  cbind(c(0,cumsum(prior*d1/risk))[i],c(0,cumsum(prior*d2/risk))[i])
}
stopifnot(isTRUE(all.equal(unname(aj(c(1,1,2),c(1,2,0),c(0,1,2))),matrix(c(0,1/3,1/3,0,1/3,1/3),ncol=2))))
# Regression test: matrix columns must survive tibble sequential evaluation.
local({
  mm <- matrix(c(.1,.2,.3,.4),nrow=2L)
  lower_vec <- mm[,1L]; upper_vec <- mm[,2L]
  degenerate_vec <- abs(lower_vec-upper_vec)<1e-12
  tt <- tibble(lo=lower_vec,hi=upper_vec,degenerate=degenerate_vec)
  stopifnot(nrow(tt)==2L,all(!tt$degenerate),all(tt$lo<=tt$hi))
  # All-censored and tied competing-event cases.
  stopifnot(all(aj(c(1,2),c(0,0),c(0,1,2))==0))
  zz <- aj(c(1,2,3),c(1,2,0),c(0,1,2,3))
  stopifnot(isTRUE(all.equal(zz[4,],c(1/3,1/3))))
})
step('F17 competing risks',function(){
  co <- A |> filter(approval_year %in% 2017:2024) |> mutate(era=era(approval_year))
  grid <- sort(unique(c(seq(0,730,7),365,730,co$followup_days[co$followup_days<=730])))
  curves <- list(); risks <- list()
  for(e in E){
    d<-co |> filter(era==e);stopifnot(nrow(d)>0);groups<-split(seq_len(nrow(d)),d$product_id);ng<-length(groups)
    est<-aj(d$followup_days,d$event,grid);bs<-array(NA_real_,dim=c(length(grid),2L,B))
    for(b in seq_len(B)){ix<-unlist(groups[sample.int(ng,ng,replace=TRUE)],use.names=FALSE);bs[,,b]<-aj(d$followup_days[ix],d$event[ix],grid)}
    # Quantiles are matrices. Compute vectors BEFORE tibble(), which masks names.
    lower_mat <- matrix(apply(bs,c(1L,2L),stats::quantile,probs=.025,names=FALSE),nrow=length(grid),ncol=2L)
    upper_mat <- matrix(apply(bs,c(1L,2L),stats::quantile,probs=.975,names=FALSE),nrow=length(grid),ncol=2L)
    stopifnot(identical(dim(est),dim(lower_mat)),identical(dim(est),dim(upper_mat)),
              all(is.finite(bs)),all(lower_mat<=upper_mat),all(est>=-1e-10),all(rowSums(est)<=1+1e-10),
              all(apply(est,2L,function(z)all(diff(z)>=-1e-10))))
    for(k in seq_len(2L)) {
      est_vec <- as.numeric(est[,k]); lower_vec <- as.numeric(lower_mat[,k]); upper_vec <- as.numeric(upper_mat[,k])
      degenerate_vec <- abs(lower_vec-upper_vec)<1e-12
      stopifnot(length(lower_vec)==length(grid),length(upper_vec)==length(grid))
      curves[[length(curves)+1L]] <- tibble(era=e,day=grid,outcome=c('Conversion','Withdrawal')[k],
        estimate=est_vec,lo=lower_vec,hi=upper_vec,degenerate=degenerate_vec)
    }
    risks[[e]]<-tibble(era=e,day=c(0,365,730),at_risk=vapply(c(0,365,730),function(g)sum(d$followup_days>=g),integer(1)),n=nrow(d),products=ng)
  }
  cv<-bind_rows(curves) |> mutate(era=factor(era,levels=E));rr<-bind_rows(risks);write(cv,'F17_cumulative_incidence');write(rr,'F17_risk_sets')
  write(cv |> filter(day %in% c(0,365,730)) |> left_join(rr,by=c('era','day')),'F17_landmark_estimates')
  # Expand step bounds into horizontal segments for the uncertainty ribbon.
  rb<-cv |> group_by(era,outcome) |> arrange(day,.by_group=TRUE) |> mutate(next_day=lead(day)) |> ungroup()
  rr_lab<-rr |> group_by(era) |> summarise(lab=paste0('At risk (0 / 365 / 730 d): ',paste(at_risk,collapse=' / ')),.groups='drop') |> mutate(era=factor(era,levels=E))
  ymax<-max(.4,cv$hi)*1.15
  g<-ggplot(cv,aes(day,estimate,colour=outcome))+geom_rect(data=filter(rb,!is.na(next_day)),aes(xmin=day,xmax=next_day,ymin=lo,ymax=hi,fill=outcome),inherit.aes=FALSE,alpha=.13)+geom_step(linewidth=1)+geom_text(data=rr_lab,aes(x=8,y=ymax*.98,label=lab),inherit.aes=FALSE,hjust=0,vjust=1,size=3,colour=GREY)+facet_wrap(~era,ncol=2)+scale_colour_manual(values=c(Conversion=TEAL,Withdrawal=RED))+scale_fill_manual(values=c(Conversion=TEAL,Withdrawal=RED),guide='none')+scale_x_continuous(breaks=c(0,365,730))+scale_y_continuous(labels=scales::label_percent(),limits=c(0,ymax))+labs(title='F17 | Competing regulatory outcomes across approval cohorts',x='Days since accelerated approval',y='Cumulative incidence',colour=NULL,caption=cap(paste(B,'product-cluster bootstrap replicates per era. Zero-event intervals may be degenerate; not evidence of zero risk. Exploratory, not causal.')))+TH
  fig(g,'F17_covid_competing_risks',11,8);TRUE
})
# F18: exact symmetric accounting identity, nominal pooled baseline.
step('F18 expenditure decomposition',function(){
  base<-bal |> filter(year<=2022) |> group_by(product_id) |> summarise(S0=sum(spend),X0=sum(spend*any_pending),.groups='drop')
  end<-bal |> filter(year==2024) |> transmute(product_id,S1=spend,P1=as.numeric(any_pending),fda_brand)
  q<-inner_join(base,end,by='product_id');stopifnot(nrow(q)==length(ids),all(q$S0>0),sum(q$S1)>0)
  q<-q |> mutate(P0=X0/S0,w0=S0/sum(S0),w1=S1/sum(S1),weight_effect=(w1-w0)*(P0+P1)/2,status_effect=(P1-P0)*(w0+w1)/2)
  s0<-sum(q$w0*q$P0);s1<-sum(q$w1*q$P1);we<-sum(q$weight_effect);se<-sum(q$status_effect);res<-s1-s0-we-se
  stopifnot(abs(res)<1e-10)
  write(q,'F18_product_decomposition');write(tibble(n=nrow(q),baseline_share=s0,post_share=s1,weight_effect=we,status_effect=se,total_change=s1-s0,residual=res),'F18_decomposition_summary')
  w<-tibble(i=1:4,v=c(s0,we,se,s1),start=c(0,s0,s0+we,0),type=c('Endpoint','Weights','Status','Endpoint')) |> mutate(low=pmin(start,start+v),high=pmax(start,start+v),lab=ifelse(i %in% c(1,4),sprintf('%.2f%%',100*v),sprintf('%+.2f pp',100*v)))
  g<-ggplot(w)+geom_rect(aes(xmin=i-.32,xmax=i+.32,ymin=low,ymax=high,fill=type))+geom_segment(data=tibble(i=1:3,y=c(s0,s0+we,s1)),aes(x=i+.32,xend=i+1-.32,y=y,yend=y),linetype=2,colour=GREY)+geom_text(aes(i,high+.025,label=lab),fontface='bold',colour=NAVY,size=4.2)+scale_fill_manual(values=c(Endpoint=NAVY,Weights='#BC713B',Status=TEAL),guide='none')+scale_x_continuous(breaks=1:4,labels=c('2020–22\npooled','Spending-weight\ncomponent','Pending-status\ncomponent','2024'))+scale_y_continuous(labels=scales::label_percent(),expand=expansion(mult=c(.03,.13)))+labs(title='F18 | Decomposing the change in regulatory exposure',subtitle=paste(length(ids),'continuously observed products'),x=NULL,y='Share of gross spending',caption=cap('Exact symmetric accounting identity; status component includes all changes in any-pending status, not just conversions. No causal attribution.'))+TH
  fig(g,'F18_exposure_decomposition',10,6);TRUE
})
# F19: fractional scenario allocation and concentration (HHI 0–10,000).
step('F19 molecular concentration',function(){
  x<-obs |> left_join(links |> select(product_id,target_id),by='product_id',relationship='many-to-many') |> mutate(target_id=coalesce(target_id,'Unmapped')) |> group_by(product_id,year) |> mutate(n_targets=n(),allocated=spend/n_targets) |> ungroup()
  chk<-inner_join(x |> group_by(year) |> summarise(allocated=sum(allocated),.groups='drop'),obs |> group_by(year) |> summarise(observed=sum(spend),.groups='drop'),by='year');stopifnot(all(abs(chk$allocated-chk$observed)<.01))
  target<-x |> group_by(year,target_id) |> summarise(allocated=sum(allocated),.groups='drop') |> group_by(year) |> mutate(share=allocated/sum(allocated)) |> ungroup() |> left_join(labels,by='target_id') |> mutate(target_name=coalesce(target_name,'Unmapped'))
  write(target,'F19_fractional_target_spend');write(chk,'F19_conservation_check')
  rows<-list()
  for(label in c('All linked','Balanced')) for(y in 2020:2024){
    g<-if(label=='Balanced')filter(bal,year==y) else filter(obs,year==y)
    t<-x |> filter(year==y,product_id %in% g$product_id) |> group_by(target_id) |> summarise(v=sum(allocated),.groups='drop')
    sh<-t$v/sum(t$v);known<-t$v[t$target_id!='Unmapped'];k<-if(sum(known)>0)known/sum(known) else NA_real_;w<-g$spend/sum(g$spend)
    rows[[length(rows)+1L]]<-tibble(panel=label,year=y,n=nrow(g),product_hhi=sum(w^2),target_hhi_all=sum(sh^2),target_hhi_mapped=sum(k^2),mapped_share=1-sum(sh[t$target_id=='Unmapped']))
  }
  h<-bind_rows(rows);write(h,'F19_concentration')
  hm<-h |> select(panel,year,product_hhi,target_hhi_mapped) |> pivot_longer(ends_with('hhi')|ends_with('mapped'),names_to='metric',values_to='hhi') |> mutate(metric=recode(metric,product_hhi='Product HHI',target_hhi_mapped='Mapped-target HHI'),value=hhi*10000)
  g<-ggplot(hm,aes(year,value,colour=panel,linetype=metric))+geom_line(linewidth=1)+geom_point(size=2.5)+scale_colour_manual(values=c('All linked'='#345D89',Balanced=TEAL))+scale_x_continuous(breaks=2020:2024)+labs(title='F19 | Spending concentration and molecular mapping',subtitle='Product concentration versus fractional candidate-target concentration',x=NULL,y='HHI (0–10,000)',colour=NULL,linetype=NULL,caption=cap('Equal target allocation is a sensitivity scenario, not observed target-level spending. Mapped-target HHI excludes unmapped products; see mapping coverage in supplementary table.'))+TH
  # Separate coverage panel for a usable figure without an optional layout package.
  hm2<-bind_rows(hm |> transmute(panel,year,metric,value,facet='A | HHI (0–10,000)'),h |> transmute(panel,year,metric='Mapped spending',value=mapped_share*100,facet='B | Candidate target coverage (%)'))
  g<-ggplot(hm2,aes(year,value,colour=panel,linetype=metric))+geom_line(linewidth=1)+geom_point(size=2.5)+facet_wrap(~facet,scales='free_y',nrow=1)+scale_colour_manual(values=c('All linked'='#345D89',Balanced=TEAL))+scale_x_continuous(breaks=2020:2024)+labs(title='F19 | Spending concentration and molecular mapping coverage',x=NULL,y=NULL,colour=NULL,linetype=NULL,caption=cap('Equal allocation across candidate targets is a scenario, not measured target spending. Mapped-target HHI excludes unmapped spending; mapping is applied retrospectively.'))+TH
  fig(g,'F19_molecular_concentration',12,6);TRUE
})
# F20: calendar-time rates with split follow-up and product-cluster robust Poisson models.
step('F20 adjusted calendar comparisons',function(){
  rows<-list();lo_limit<-as.Date('2017-01-01');hi_limit<-as.Date('2025-01-01');years<-as.Date(paste0(2018:2024,'-01-01'))
  for(i in seq_len(nrow(A))){
    r<-A[i,];lo<-max(r$approval_date,lo_limit);hi<-min(r$end_date,hi_limit)
    if(hi<=lo)next
    ages<-r$approval_date+c(365,1095);breaks<-sort(unique(c(lo,hi,years[years>lo&years<hi],ages[ages>lo&ages<hi])))
    for(j in seq_len(length(breaks)-1L)){
      l<-breaks[j];h<-breaks[j+1L];age<-as.numeric(l-r$approval_date);ev<-h==r$end_date && h<hi_limit
      rows[[length(rows)+1L]]<-tibble(product_id=r$product_id,indication_id=r$indication_id,era=as.character(era(as.integer(format(l,'%Y')))),age_band=if(age<365)'0–1 y' else if(age<1095)'1–3 y' else '3+ y',marker=r$marker,days=as.numeric(h-l),conversion=as.integer(ev&&r$event==1),withdrawal=as.integer(ev&&r$event==2))
    }
  }
  r<-bind_rows(rows) |> mutate(era=factor(era,levels=E),age_band=factor(age_band,levels=c('0–1 y','1–3 y','3+ y')))
  stopifnot(nrow(r)>0,all(r$days>0),!anyNA(r),all((r |> group_by(indication_id) |> summarise(events=sum(conversion+withdrawal),.groups='drop'))$events<=1))
  # Boundary events are flagged; intervals use the preceding risk segment convention.
  boundary<-A |> filter(event!=0,end_date>=lo_limit,end_date<hi_limit,format(end_date,'%m-%d')=='01-01'|end_date==approval_date+365|end_date==approval_date+1095)
  write(boundary |> select(indication_id,product_id,approval_date,end_date,event),'F20_boundary_event_audit')
  write(r,'F20_split_person_time');write(r |> group_by(era) |> summarise(days=sum(days),conversion=sum(conversion),withdrawal=sum(withdrawal),products=n_distinct(product_id),.groups='drop'),'F20_model_event_counts')
  forms<-list('Unadjusted'=conversion~era,'Age-adjusted'=conversion~era+age_band,'Age + marker adjusted'=conversion~era+age_band+marker)
  results<-list();diagnostics<-list()
  for(n in names(forms)){
    fit<-glm(forms[[n]],data=r,family=poisson(),offset=log(days/365.25))
    if(!fit$converged||any(!is.finite(coef(fit))))stop('Nonconvergent or rank-deficient model: ',n)
    V<-sandwich::vcovCL(fit,cluster=r$product_id,type='HC0',cadjust=TRUE)
    # Match statsmodels cluster finite-sample correction for reproduction.
    V<-V*(nrow(r)-1)/(nrow(r)-length(coef(fit)))
    se<-sqrt(diag(V));stopifnot(all(is.finite(se)),all(se>0));b<-coef(fit)
    results[[n]]<-tibble(model=n,term=names(b),irr=exp(b),lo=exp(b-qnorm(.975)*se),hi=exp(b+qnorm(.975)*se),p=2*pnorm(-abs(b/se)),events=sum(r$conversion),products=n_distinct(r$product_id),n_parameters=length(b)) |> filter(term!='(Intercept)')
    diagnostics[[n]]<-tibble(model=n,converged=fit$converged,events=sum(r$conversion),parameters=length(b),events_per_parameter=sum(r$conversion)/length(b),pearson_dispersion=sum(residuals(fit,type='pearson')^2)/df.residual(fit))
    saveRDS(list(fit=fit,robust_vcov=V),file.path(OUT,'models',paste0(gsub('[^A-Za-z0-9]+','_',n),'.rds')))
  }
  res<-bind_rows(results);write(res,'F20_exploratory_conversion_models');write(bind_rows(diagnostics),'F20_model_diagnostics')
  d<-res |> filter(startsWith(term,'era')) |> mutate(era=factor(sub('^era','',term),levels=rev(E[-1])),model=factor(model,levels=names(forms)))
  pd<-position_dodge(width=.55)
  g<-ggplot(d,aes(irr,era,colour=model))+geom_vline(xintercept=1,linetype=2,colour=GREY)+geom_errorbar(aes(xmin=lo,xmax=hi),orientation='y',width=.15,position=pd)+geom_point(position=pd,size=3)+scale_x_log10(breaks=c(.125,.25,.5,1,2,4,8))+scale_colour_manual(values=c('Unadjusted'='#345D89','Age-adjusted'=TEAL,'Age + marker adjusted'='#BC713B'))+labs(title='F20 | Exploratory adjusted calendar-period comparisons',subtitle='Reference: 2017–2019; calendar risk sets, not approval cohorts',x='Conversion incidence rate ratio (95% cluster-robust CI)',y=NULL,colour=NULL,caption=cap('Poisson models with indication-years offset and product-cluster robust uncertainty. Marker annotation is provisional. Withdrawal model omitted due to zero pre-era events. Exploratory, not causal.'))+TH
  fig(g,'F20_adjusted_conversion',10,6);TRUE
})
# Historical data source identified, but not silently substituted or extrapolated.
write(tibble(component=c('Pre-2020 spending','Part B financial linkage','Molecular target review','Causal inference','Publication readiness'),status=c('BLOCKED: historical CMS releases not acquired/harmonized','Pending independent HCPCS linkage review','Provisional ChEMBL exact-name mechanism matches','Not established','Not ready')),'advanced_gates')
write_csv(status,file.path(OUT,'audit','stage_status.csv'))
expected<-c('F16_molecular_network','F17_covid_competing_risks','F18_exposure_decomposition','F19_molecular_concentration','F20_adjusted_conversion')
inv<-expand.grid(figure=expected,format=c('pdf','png','tiff'),stringsAsFactors=FALSE) |> as_tibble() |> mutate(path=file.path('figures',paste0(figure,'.',format)),exists=file.exists(file.path(OUT,path)),bytes=file.info(file.path(OUT,path))$size)
write_csv(inv,file.path(OUT,'audit','figure_inventory.csv'))
write_csv(tibble(input=need,md5=unname(tools::md5sum(file.path(INPUT_RUN,need)))),file.path(OUT,'audit','input_manifest.csv'))
writeLines(c('OncoFinance advanced research extension; NOT SUBMISSION READY.',paste('Input:',INPUT_RUN),paste('Bootstrap replicates:',B),'All expenditure is observed linked Medicare Part D gross spending, not indication-specific or net cost.','2017–2019 pre; 2020–2022 emergency; 2023 transition; 2024 post-emergency.','Historical finance archive: https://doi.org/10.3886/E227922V1','No pre-2020 expenditure or Part B analysis produced. No causal COVID claims.','F20 boundary event audit documents assignment to the preceding risk interval.','See stage_status and figure_inventory; any blocked outputs must not be treated as results.'),file.path(OUT,'README.txt'))
writeLines(capture.output(sessionInfo()),file.path(OUT,'audit','sessionInfo.txt'))
tryCatch({pp<-list.files(file.path(OUT,'tables'),pattern='\\.csv$',full.names=TRUE);nn<-make.unique(substr(tools::file_path_sans_ext(basename(pp)),1,25));writexl::write_xlsx(setNames(lapply(pp,function(f)read_csv(f,show_col_types=FALSE)),nn),file.path(OUT,'Advanced_Tables.xlsx'))},error=function(e)writeLines(conditionMessage(e),file.path(OUT,'audit','excel_error.txt')))
files <- list.files(OUT,recursive=TRUE,full.names=FALSE)
archive <- file.path(ROOT,'OncoFinance_Advanced_Handoff_LATEST.zip'); tmp <- tempfile('advanced_',tmpdir=ROOT,fileext='.zip')
oldwd <- getwd(); setwd(OUT)
tryCatch(zip::zipr(tmp,files,root='.',mode='mirror',include_directories=FALSE),finally=setwd(oldwd))
stopifnot(file.exists(tmp),file.info(tmp)$size>0)
zip_names <- utils::unzip(tmp,list=TRUE)$Name
stopifnot(setequal(zip_names,files))
stopifnot(file.copy(tmp,archive,overwrite=TRUE));unlink(tmp)
cat('\nADVANCED EXTENSION FINISHED\n',OUT,'\n',archive,'\n');print(status,n=Inf);cat('Figure files:',sum(inv$exists),'/',nrow(inv),'\n');if(any(status$state!='OK'))warning('One or more analyses blocked; send handoff ZIP for audit.')
})


})
# Match exact V5 hashes and require every advanced stage OK; no fallback to earlier V4.
advdirs<-sort(setdiff(list.dirs(file.path(V5_ROOT,'Advanced_extension'),recursive=FALSE,full.names=TRUE),V5_ADV_BEFORE),decreasing=TRUE)
need_adv<-c('01_data/fda_annotated.csv','01_data/economic_panel_D.csv','01_data/chembl_pharmacological_targets.csv')
current_hash<-unname(tools::md5sum(file.path(V5_MASTER_RUN,need_adv)))
valid_adv<-function(d){
 f<-file.path(d,'audit/input_manifest.csv');s<-file.path(d,'audit/stage_status.csv')
 if(!file.exists(f)||!file.exists(s))return(FALSE)
 m<-readr::read_csv(f,show_col_types=FALSE);a<-readr::read_csv(s,show_col_types=FALSE)
 identical(m$md5[match(need_adv,m$input)],current_hash)&&nrow(a)==5L&&all(a$state=='OK')
}
advdirs<-advdirs[vapply(advdirs,valid_adv,logical(1))]
V5_ADV_RUN<-if(length(advdirs))advdirs[1]else ''
cat('\n===== V5 ROBUSTNESS =====\n')
if(nzchar(V5_ADV_RUN)&&tail(V5_STAGES$state,1)=='OK')run_extension('Robustness',{
# ============================================================================
# ONCOFINANCE | Robustness and publication figures F21-F28 | v1.0
# Proposed team: Bacem Saada / Ghazoua Ouerghi / Dhekra Ben Amara
# RStudio: source this file once. No Python. Previous results are read-only.
# ============================================================================
local({
ROOT <- V5_ROOT
INPUT_RUN <- V5_MASTER_RUN # optionally pin the exact original V4.1 folder
ADVANCED_RUN <- V5_ADV_RUN # optionally pin the exact advanced folder
HISTORICAL_FILE <- '' # optional DYT2021 ZIP or CSV; otherwise search Historical_inputs
B <- 2000L
SEED <- 20261210L
set.seed(SEED)
if(getRversion() < '4.1.0') stop('R >= 4.1 is required.')
options(timeout=300, repos=c(CRAN='https://cloud.r-project.org'))
PKG <- c('readr','dplyr','tidyr','ggplot2','scales','zip','writexl','digest','patchwork')
missing <- PKG[!vapply(PKG,requireNamespace,logical(1),quietly=TRUE)]
if(length(missing)) install.packages(missing,dependencies=NA)
stopifnot(all(vapply(PKG,requireNamespace,logical(1),quietly=TRUE)))
suppressPackageStartupMessages({library(readr);library(dplyr);library(tidyr);library(ggplot2);library(patchwork)})
need <- c('01_data/fda_annotated.csv','01_data/economic_panel_D.csv','01_data/chembl_pharmacological_targets.csv')
find_run <- function(folder,files){
  p <- sort(list.dirs(folder,recursive=FALSE,full.names=TRUE),decreasing=TRUE)
  p[vapply(p,function(x)all(file.exists(file.path(x,files))),logical(1))]
}
adv_need <- c('audit/input_manifest.csv','audit/stage_status.csv','tables/F18_product_decomposition.csv','tables/F18_decomposition_summary.csv','tables/F20_exploratory_conversion_models.csv','tables/F17_landmark_estimates.csv')
if(!nzchar(ADVANCED_RUN)){
  cand <- find_run(file.path(ROOT,'Advanced_extension'),adv_need)
  if(!length(cand)) stop('No complete advanced run found.')
  ADVANCED_RUN <- cand[1]
}
adv_status <- read_csv(file.path(ADVANCED_RUN,'audit/stage_status.csv'),show_col_types=FALSE)
stopifnot(nrow(adv_status)==5L,all(adv_status$state=='OK'))
manifest <- read_csv(file.path(ADVANCED_RUN,'audit/input_manifest.csv'),show_col_types=FALSE)
stopifnot(all(need %in% manifest$input),!anyDuplicated(manifest$input))
expected_hash <- manifest$md5[match(need,manifest$input)]
match_hash <- function(p) all(file.exists(file.path(p,need))) && identical(unname(tools::md5sum(file.path(p,need))),expected_hash)
if(!nzchar(INPUT_RUN)){
  cand <- find_run(file.path(ROOT,'runs'),need)
  cand <- cand[vapply(cand,match_hash,logical(1))]
  if(!length(cand)) stop('No original run matches advanced input hashes. Do not mix snapshots.')
  INPUT_RUN <- cand[1]
}
stopifnot(match_hash(INPUT_RUN))
OUT <- file.path(ROOT,'Robustness_extension',paste0(format(Sys.time(),'%Y%m%d_%H%M%S'),'_',Sys.getpid()))
for(d in c('tables','figures','audit','models')) dir.create(file.path(OUT,d),recursive=TRUE,showWarnings=FALSE)
HIST_DIR <- file.path(V5_PROJECT,'Historical_inputs');dir.create(HIST_DIR,recursive=TRUE,showWarnings=FALSE)
read <- function(n) read_csv(file.path(INPUT_RUN,n),show_col_types=FALSE,guess_max=10000)
read_adv <- function(n) read_csv(file.path(ADVANCED_RUN,'tables',n),show_col_types=FALSE,guess_max=10000)
write <- function(x,n,folder='tables') {stopifnot(is.data.frame(x));write_csv(x,file.path(OUT,folder,paste0(n,'.csv')));invisible(x)}
A <- read(need[1]);P <- read(need[2]);M <- read(need[3])
A <- A |> mutate(approval_date=as.Date(approval_date),end_date=as.Date(end_date),resolution_date=as.Date(resolution_date))
stopifnot(!anyDuplicated(A$indication_id),!anyDuplicated(P[c('product_id','year')]),!anyNA(A[c('approval_date','end_date','event','product_id')]),all(A$event %in% 0:2),all(A$end_date>=A$approval_date))
obs <- P |> filter(year %in% 2020:2024,!is.na(spend))
stopifnot(nrow(obs)>0,all(is.finite(obs$spend)),all(obs$spend>=0),!anyNA(obs[c('any_pending','year_end_pending','all_year_pending','pending_fraction','spend_2024_usd')]),all(obs$pending_fraction>=0&obs$pending_fraction<=1),setequal(obs$year,2020:2024))
ids <- obs |> count(product_id) |> filter(n==5L) |> pull(product_id)
bal <- obs |> filter(product_id %in% ids)
stopifnot(length(ids)>1,nrow(bal)==length(ids)*5)
NAVY <- '#23364B'; BLUE <- '#345D89'; TEAL <- '#137F78'; RED <- '#AD4058'; ORANGE <- '#BC713B'; GREY <- '#697A8D'; LIGHT <- '#E1E8EF'
cap <- function(s) paste(strwrap(s,width=105),collapse='\n')
TH <- theme_minimal(base_size=11)+theme(plot.title=element_text(face='bold',colour=NAVY,size=15),plot.subtitle=element_text(colour=GREY,size=10),plot.caption=element_text(hjust=0,colour=GREY,size=8),panel.grid.minor=element_blank(),panel.grid.major.x=element_blank(),legend.position='bottom',plot.margin=margin(12,18,12,12),strip.text=element_text(face='bold'),axis.title=element_text(colour=NAVY))
fig <- function(g,n,w=10,h=6){
  for(ext in c('pdf','png','tiff')){
    f<-file.path(OUT,'figures',paste0(n,'.',ext))
    if(ext=='pdf') ggsave(f,g,width=w,height=h,device='pdf',bg='white',limitsize=FALSE)
    if(ext=='png') ggsave(f,g,width=w,height=h,dpi=300,bg='white',limitsize=FALSE)
    if(ext=='tiff') ggsave(f,g,width=w,height=h,dpi=600,compression='lzw',bg='white',limitsize=FALSE)
  }
}
status <- tibble(stage=character(),state=character(),message=character())
step <- function(n,fn){
  cat('\n--- ',n,' ---\n',sep=''); state <- 'OK';msg <- ''
  ans <- tryCatch(fn(),error=function(e){state <<- 'BLOCKED';msg <<- conditionMessage(e);message(msg);NULL})
  status <<- bind_rows(status,tibble(stage=n,state=state,message=msg));write(status,'stage_status','audit');ans
}
ratio <- function(x,y) if(length(y)!=1L || !is.finite(y) || y<=0) NA_real_ else x/y
# Exact spending-weighted exposure. 2020-22 pooled, 2024 comparison. No zero imputation.
compare <- function(d,metric='any_pending',money='spend',baseline=2020:2022,post=2024){
  a <- d[d$year %in% baseline,,drop=FALSE];b <- d[d$year %in% post,,drop=FALSE]
  a <- a[is.finite(a[[money]])&!is.na(a[[metric]]),,drop=FALSE];b <- b[is.finite(b[[money]])&!is.na(b[[metric]]),,drop=FALSE]
  x <- ratio(sum(a[[money]]*as.numeric(a[[metric]])),sum(a[[money]]));y <- ratio(sum(b[[money]]*as.numeric(b[[metric]])),sum(b[[money]]))
  tibble(n_baseline=n_distinct(a$product_id),n_post=n_distinct(b$product_id),baseline_share=x,post_share=y,change_pp=100*(y-x),baseline_spend=sum(a[[money]]),post_spend=sum(b[[money]]))
}
decompose <- function(d,metric='any_pending',money='spend'){
  a <- d |> filter(year %in% 2020:2022) |> group_by(product_id) |> summarise(S0=sum(.data[[money]]),X0=sum(.data[[money]]*as.numeric(.data[[metric]])),.groups='drop')
  b <- d |> filter(year==2024) |> transmute(product_id,fda_brand,S1=.data[[money]],P1=as.numeric(.data[[metric]]))
  q <- inner_join(a,b,by='product_id');stopifnot(nrow(q)>0,all(q$S0>0),sum(q$S1)>0,!anyDuplicated(q$product_id))
  q <- q |> mutate(P0=X0/S0,w0=S0/sum(S0),w1=S1/sum(S1),weight_effect=(w1-w0)*(P0+P1)/2,status_effect=(P1-P0)*(w0+w1)/2,net_effect=weight_effect+status_effect)
  s0<-sum(q$w0*q$P0);s1<-sum(q$w1*q$P1);we<-sum(q$weight_effect);se<-sum(q$status_effect)
  stopifnot(abs(s1-s0-we-se)<1e-10,abs(sum(q$net_effect)-(s1-s0))<1e-10)
  list(products=q,summary=tibble(n=nrow(q),baseline_share=s0,post_share=s1,weight_effect=we,status_effect=se,total_change=s1-s0,residual=s1-s0-we-se))
}
# Tiny accounting test, plus exact reproduction of previous F18 before new results.
stopifnot(abs(compare(tibble(product_id=c('a','b','a','b'),year=c(2020,2020,2024,2024),spend=c(50,50,80,20),any_pending=c(TRUE,FALSE,FALSE,TRUE)))$change_pp+30)<1e-9)
base <- decompose(bal);old <- read_adv('F18_decomposition_summary.csv')
checkcols <- c('baseline_share','post_share','weight_effect','status_effect','total_change')
stopifnot(nrow(old)==1L,all(abs(unlist(base$summary[checkcols])-unlist(old[checkcols]))<1e-9))
write(base$summary,'baseline_replication','audit')
write(tibble(input=need,md5=unname(tools::md5sum(file.path(INPUT_RUN,need)))),'input_manifest','audit')
write(tibble(file=adv_need,md5=unname(tools::md5sum(file.path(ADVANCED_RUN,adv_need)))),'advanced_manifest','audit')
# 21. Influence: fully renormalize denominator after each exclusion.
G21 <- step('F21 leave-one-product-out',function(){
  full <- compare(bal);q <- base$products
  loo <- bind_rows(lapply(ids,function(id){
    x<-bal |> filter(product_id!=id);d<-decompose(x)$summary
    bind_cols(tibble(excluded_id=id,excluded_brand=q$fda_brand[match(id,q$product_id)]),compare(x),d |> select(weight_effect,status_effect,residual))
  })) |> mutate(influence_pp=change_pp-full$change_pp,reversal=sign(change_pp)!=sign(full$change_pp)) |> arrange(desc(abs(influence_pp)))
  stopifnot(nrow(loo)==length(ids),all(abs(loo$residual)<1e-10),!anyNA(loo$change_pp))
  write(loo,'F21_all_leave_one_out');write(tibble(full_change_pp=full$change_pp,min_change_pp=min(loo$change_pp),max_change_pp=max(loo$change_pp),sign_reversals=sum(loo$reversal),n=length(ids)),'F21_influence_summary')
  # Display all products across two panels, sorted by influence; label strongest.
  show <- loo |> mutate(rank=row_number(),panel=ifelse(rank<=ceiling(n()/2),'A | More influential','B | Remaining products'),brand=factor(excluded_brand,levels=rev(excluded_brand)))
  g<-ggplot(show,aes(change_pp,brand,colour=reversal))+geom_vline(xintercept=0,colour=GREY)+geom_vline(xintercept=full$change_pp,linetype=2,colour=BLUE)+geom_segment(aes(x=full$change_pp,xend=change_pp,yend=brand),colour=LIGHT,linewidth=.8)+geom_point(size=2.8)+facet_wrap(~panel,scales='free_y',ncol=2)+scale_colour_manual(values=c('TRUE'=RED,'FALSE'=TEAL),labels=c('FALSE'='Same direction','TRUE'='Direction reversal'))+labs(title='F21 | Sensitivity to excluding individual oncology products',subtitle=sprintf('Full balanced-panel change: %+.2f percentage points',full$change_pp),x='2024 minus 2020–22 pooled exposure (pp)',y=NULL,colour=NULL,caption=cap('The spending denominator is recalculated for each exclusion. Dashed line: full panel. Influence is an accounting sensitivity, not an outlier-removal recommendation.'))+TH
  fig(g,'F21_leave_one_out',13,8.8);g
})
# 22. Contributions and concentration: signed components and absolute-contribution Pareto.
G22 <- step('F22 contribution and Pareto',function(){
  q <- base$products |> mutate(abs_status=abs(status_effect)) |> arrange(desc(abs_status),product_id)
  q <- q |> mutate(cum_abs_status=if(sum(abs_status)>0)cumsum(abs_status)/sum(abs_status) else rep(NA_real_,n()),rank=row_number(),net_status_fraction=if(abs(sum(status_effect))>1e-12) status_effect/sum(status_effect) else rep(NA_real_,n()))
  write(q,'F22_product_contributions')
  top <- q |> slice_head(n=12) |> select(product_id,fda_brand,weight_effect,status_effect,net_effect) |> mutate(fda_brand=factor(fda_brand,levels=rev(fda_brand)))
  d<-top |> pivot_longer(c(weight_effect,status_effect),names_to='component',values_to='effect') |> mutate(component=recode(component,weight_effect='Spending weights',status_effect='Pending status'))
  g1<-ggplot(d,aes(100*effect,fda_brand,fill=component))+geom_vline(xintercept=0,colour=GREY)+geom_col(position='dodge',width=.72)+geom_point(data=top,aes(100*net_effect,fda_brand),inherit.aes=FALSE,shape=21,fill='white',colour=NAVY,size=2.5)+scale_fill_manual(values=c('Spending weights'=ORANGE,'Pending status'=TEAL))+labs(title='A | Signed contributions',subtitle='12 largest absolute pending-status contributions',x='Contribution (percentage points)',y=NULL,fill=NULL)+TH
  g2<-ggplot(q,aes(rank,cum_abs_status))+geom_hline(yintercept=.8,linetype=2,colour=GREY)+geom_step(colour=BLUE,linewidth=1.1)+geom_point(data=q |> filter(rank<=5),colour=RED,size=2.4)+scale_y_continuous(labels=scales::label_percent(),limits=c(0,1.03))+labs(title='B | Concentration of absolute contributions',subtitle='All balanced-panel products',x='Products ranked by absolute status contribution',y='Cumulative absolute contribution')+TH
  g<-(g1|g2)+plot_annotation(title='F22 | Which products account for the change?',caption=cap('Open circles show net contribution. Pareto denominator sums absolute pending-status contributions; signed fractions can exceed 100% and are separately exported.'))
  fig(g,'F22_contribution_pareto',14,7);g
})
# 23. Fractional candidate-target allocation. Unmapped is explicit. No target-specific costs implied.
G23 <- step('F23 target status spending heatmap',function(){
  lk<-M |> filter(mapping=='exact_preferred_name',!is.na(target_id),nzchar(target_id),!is.na(target_name),nzchar(target_name)) |> distinct(product_id,target_id,.keep_all=TRUE) |> select(product_id,target_id,target_name)
  label<-lk |> group_by(target_id) |> summarise(target_name=first(target_name),.groups='drop')
  x<-obs |> left_join(lk |> select(product_id,target_id),by='product_id',relationship='many-to-many') |> mutate(target_id=coalesce(target_id,'Unmapped')) |> group_by(product_id,year) |> mutate(allocated=spend/n()) |> ungroup() |> mutate(state=ifelse(any_pending,'Any pending','None pending'))
  ck<-x |> group_by(year) |> summarise(allocated=sum(allocated),.groups='drop') |> inner_join(obs |> group_by(year) |> summarise(total=sum(spend),.groups='drop'),by='year')
  stopifnot(all(abs(ck$allocated-ck$total)<.01));write(ck,'F23_conservation','audit')
  t<-x |> group_by(target_id,year,state) |> summarise(allocated=sum(allocated),products=n_distinct(product_id),.groups='drop') |> left_join(label,by='target_id') |> mutate(target_name=coalesce(target_name,'Unmapped'))
  write(t,'F23_target_state_year')
  top<-t |> filter(year==2024) |> group_by(target_id,target_name) |> summarise(v=sum(allocated),.groups='drop') |> arrange(desc(v)) |> slice_head(n=12)
  keep<-unique(c(top$target_id,'Unmapped'))
  tt<-t |> filter(target_id %in% keep) |> select(target_id,year,state,allocated) |> complete(target_id=keep,year=2020:2024,state=c('Any pending','None pending'),fill=list(allocated=0)) |> left_join(label,by='target_id') |> mutate(target_name=coalesce(target_name,'Unmapped'),target_label=paste0(vapply(target_name,function(s)paste(strwrap(s,36),collapse='\n'),character(1)),' [',target_id,']'),lab=ifelse(allocated>=1e6,sprintf('%.0f',allocated/1e6),ifelse(allocated==0,'–','<1')))
  lev<-tt |> group_by(target_label) |> summarise(v=sum(allocated[year==2024]),.groups='drop') |> arrange(v) |> pull(target_label)
  tt$target_label<-factor(tt$target_label,levels=lev)
  g<-ggplot(tt,aes(factor(year),target_label,fill=allocated/1e6))+geom_tile(colour='white',linewidth=.5)+geom_text(aes(label=lab,colour=allocated>max(allocated)*.4),size=3)+facet_wrap(~state,ncol=2)+scale_fill_gradient(low='#EDF4F5',high='#137F78',trans='sqrt',labels=scales::label_number())+scale_colour_manual(values=c('TRUE'='white','FALSE'=NAVY),guide='none')+labs(title='F23 | Candidate molecular targets and regulatory expenditure exposure',subtitle='Fractional allocation scenario; top targets by 2024 allocated spending',x=NULL,y=NULL,fill='Gross USD M',caption=cap('Equal allocation across mapped targets is illustrative and conserves linked spending. Dashes mean no observed allocation in this dataset, not proof of no spending. ChEMBL candidates are retrospective, not validated biomarkers.'))+TH
  fig(g,'F23_target_status_heatmap',14,9);g
})
# 24. Indication-level timelines. Full dates, no duplicated drug-level spending amounts.
G24 <- step('F24 regulatory timelines',function(){
  top<-obs |> filter(year==2024) |> arrange(desc(spend),product_id) |> slice_head(n=10) |> select(product_id,fda_brand,spend)
  t<-A |> filter(product_id %in% top$product_id,approval_date<=as.Date('2024-12-31')) |> inner_join(top,by='product_id') |> arrange(desc(spend),approval_date,indication_id) |> group_by(product_id) |> mutate(ind_no=row_number()) |> ungroup() |> mutate(outcome=factor(c('Ongoing','Converted','Withdrawn')[event+1L],levels=c('Converted','Withdrawn','Ongoing')),row_label=paste0(fda_brand,' · ',ind_no),row_label=factor(row_label,levels=rev(unique(row_label))))
  stopifnot(nrow(t)>0,!anyDuplicated(t$indication_id));write(t |> select(product_id,fda_brand,ind_no,indication_id,indication,approval_date,end_date,event,outcome),'F24_indication_key')
  write(top,'F24_product_spending_once')
  g<-ggplot(t,aes(y=row_label,colour=outcome))+annotate('rect',xmin=as.Date('2020-01-01'),xmax=as.Date('2023-01-01'),ymin=-Inf,ymax=Inf,fill=ORANGE,alpha=.08)+geom_segment(aes(x=approval_date,xend=end_date,yend=row_label),linewidth=.85)+geom_point(aes(x=approval_date),shape=1,size=2)+geom_point(aes(x=end_date,shape=outcome),size=2.6)+scale_colour_manual(values=c(Converted=TEAL,Withdrawn=RED,Ongoing=GREY))+scale_shape_manual(values=c(Converted=16,Withdrawn=4,Ongoing=1))+scale_x_date(date_breaks='2 years',date_labels='%Y')+labs(title='F24 | Regulatory histories of high-expenditure products',subtitle='Ten highest observed 2024 Part D products; each row is an indication',x=NULL,y=NULL,colour=NULL,shape=NULL,caption=cap('Shading: calendar emergency-era definition 2020–22. Open starting point: accelerated approval; end marker: resolution or administrative censoring. See indication key and product-level spending table.'))+TH
  fig(g,'F24_regulatory_timeline',13,max(7,min(22,nrow(t)*.22+3)));g
})
# 25. Robustness specifications: no hidden model selection; same comparator where possible.
G25 <- step('F25 robustness scenarios',function(){
  q<-base$products
  top_ids<-q |> arrange(desc(abs(status_effect))) |> pull(product_id)
  big_ids<-q |> arrange(desc(S1)) |> pull(product_id)
  scenario<-function(label,d,metric='any_pending',money='spend',baseline=2020:2022,post=2024){bind_cols(tibble(scenario=label,metric=metric,money=money,baseline=paste(baseline,collapse=','),post=paste(post,collapse=',')),compare(d,metric,money,baseline,post))}
  s<-bind_rows(scenario('Balanced | primary',bal),scenario('All observed | composition varies',obs),scenario('Balanced | real 2024 USD',bal,money='spend_2024_usd'),scenario('Balanced | year-end pending',bal,'year_end_pending'),scenario('Balanced | all-year pending',bal,'all_year_pending'),scenario('Balanced | uniform timing scenario',bal,'pending_fraction'),scenario('Balanced | 2020 vs 2024',bal,baseline=2020),scenario('Balanced | 2022 vs 2024',bal,baseline=2022),scenario('Balanced | 2020–22 vs 2023',bal,post=2023),scenario('Exclude largest status contributor',bal |> filter(!product_id %in% head(top_ids,1))),scenario('Exclude 3 largest status contributors',bal |> filter(!product_id %in% head(top_ids,3))),scenario('Exclude top 3 by 2024 spending',bal |> filter(!product_id %in% head(big_ids,3))),scenario('Exclude Calquence',bal |> filter(product_id!='calquence')),scenario('Exclude Imbruvica and Calquence',bal |> filter(!product_id %in% c('imbruvica','calquence'))),scenario('Reviewed links only | coverage dependent',obs |> filter(all_links_reviewed %in% TRUE)))
  # Product-cluster resampling of the primary balanced panel. Descriptive stability, not population inference.
  v<-vapply(seq_len(B),function(i){ii<-sample.int(nrow(q),nrow(q),replace=TRUE);z<-q[ii,,drop=FALSE];100*(sum(z$S1*z$P1)/sum(z$S1)-sum(z$S0*z$P0)/sum(z$S0))},numeric(1))
  stopifnot(all(is.finite(v)));ci<-unname(quantile(v,c(.025,.975)));write(tibble(replicate=seq_len(B),change_pp=v),'F25_cluster_bootstrap')
  write(tibble(replicates=B,point=100*base$summary$total_change,lo=ci[1],hi=ci[2],positive_fraction=mean(v>0)),'F25_bootstrap_summary')
  write(s,'F25_scenario_results')
  d<-s |> filter(is.finite(change_pp)) |> mutate(scenario=factor(scenario,levels=rev(scenario)),direction=ifelse(change_pp<0,'Decrease','Increase / unchanged'))
  g1<-ggplot(d,aes(change_pp,scenario,colour=direction))+geom_vline(xintercept=0,colour=GREY)+geom_vline(xintercept=100*base$summary$total_change,linetype=2,colour=BLUE)+geom_segment(aes(x=0,xend=change_pp,yend=scenario),linewidth=.8)+geom_point(size=3)+scale_colour_manual(values=c(Decrease=TEAL,'Increase / unchanged'=RED))+labs(title='A | Alternative specifications',x='Change (percentage points)',y=NULL,colour=NULL)+TH
  g2<-ggplot(tibble(v=v),aes(v))+geom_histogram(bins=35,fill=BLUE,colour='white')+geom_vline(xintercept=0,colour=RED)+geom_vline(xintercept=ci,colour=GREY,linetype=2)+geom_vline(xintercept=100*base$summary$total_change,colour=TEAL,linewidth=1)+labs(title='B | Product-cluster resampling',subtitle=sprintf('%s draws; percentile range [%.1f, %.1f] pp',B,ci[1],ci[2]),x='Change (percentage points)',y='Replicates')+TH
  g<-(g1|g2)+plot_layout(widths=c(1.45,1))+plot_annotation(title='F25 | Robustness of the financial exposure result',caption=cap('Different timing estimands are not interchangeable. Exclusion specifications are sensitivity analyses, not reasons to remove data. Resampling describes dependence on cohort composition. No causal COVID inference. Missing reviewed-only results remain NA.'))
  fig(g,'F25_robustness_scenarios',15,8);g
})
# 26. Historical source integration. The archive may require browser acceptance of terms.
# Download DYT2021 (contains 2017-21) from https://doi.org/10.3886/E227922V1
# and place the original ZIP/CSV in ROOT/Historical_inputs. Never extrapolate pre-COVID spending.
key <- function(x){x<-tolower(trimws(as.character(x)));x<-gsub('[®™*]','',x);trimws(gsub('[^a-z0-9]+',' ',x))}
num <- function(x){x<-trimws(as.character(x));x[x %in% c('','NA','N/A','NULL','*','-','--','Suppressed','suppressed')]<-NA_character_;suppressWarnings(as.numeric(gsub('[,$]','',x)))}
read_cms <- function(f){
  x<-read_csv(f,show_col_types=FALSE,col_types=cols(.default=col_character()),name_repair='minimal')
  names(x)<-tolower(gsub('[^a-zA-Z0-9]+','_',names(x)));stopifnot(!anyDuplicated(names(x)));x
}
aggregate_rows <- function(x){
  stopifnot(all(c('brnd_name','gnrc_name','mftr_name') %in% names(x)))
  x<-x |> filter(key(mftr_name)=='overall') |> mutate(brand_key=key(brnd_name),generic_key=key(gnrc_name))
  stopifnot(nrow(x)>500)
  f<-duplicated(x[c('brand_key','generic_key')])|duplicated(x[c('brand_key','generic_key')],fromLast=TRUE)|!complete.cases(x[c('brand_key','generic_key')])|x$brand_key==''|x$generic_key==''
  f[is.na(f)]<-TRUE
  list(keep=x[!f,,drop=FALSE],quarantine=x[f,,drop=FALSE],all=x)
}
# Formulation audit on the pinned raw 2024 release, including unlinked candidates.
FORM <- step('Formulation audit | Calquence and Imbruvica',function(){
  sm<-read('02_audit/source_manifest.csv');r<-sm |> filter(file=='CMS_PartD_2024.csv') |> slice_head(n=1)
  f<-file.path(ROOT,'00_raw','CMS_PartD_2024.csv');stopifnot(nrow(r)==1L,file.exists(f),identical(digest::digest(file=f,algo='sha256'),r$sha256[[1]]))
  x<-aggregate_rows(read_cms(f))$all
  d<-x |> filter(grepl('acalabrutinib|ibrutinib',generic_key)|grepl('calquence|imbruvica',brand_key)) |> select(brnd_name,gnrc_name,brand_key,generic_key,starts_with('tot_spndng_'))
  stopifnot(nrow(d)>0);write(d,'formulation_raw_overall_rows')
  dd<-d |> pivot_longer(starts_with('tot_spndng_'),names_to='year_raw',values_to='amount_raw') |> mutate(year=as.integer(sub('tot_spndng_','',year_raw)),spend=num(amount_raw)) |> filter(year %in% 2020:2024)
  write(dd,'formulation_candidate_years');write(read('02_audit/link_decisions_D.csv') |> filter(product_id %in% c('calquence','imbruvica')),'formulation_current_link_decisions')
  g<-ggplot(dd |> filter(!is.na(spend)),aes(year,spend/1e6,colour=interaction(brnd_name,gnrc_name,sep=' / '),group=interaction(brnd_name,gnrc_name)))+geom_line(linewidth=.85)+geom_point()+facet_wrap(~ifelse(grepl('acalabrutinib',generic_key)|grepl('calquence',brand_key),'Calquence / acalabrutinib','Imbruvica / ibrutinib'),scales='free_y')+scale_x_continuous(breaks=2020:2024)+labs(title='Audit | Formulation-specific CMS source rows',subtitle='Separate published Overall rows; not summed or automatically linked',x=NULL,y='Gross spending (USD millions)',colour='CMS formulation',caption=cap('Candidate rows may represent distinct formulations, generic products or other presentations. Verify identity and overlap before changing any financial linkage.'))+TH
  fig(g,'S01_formulation_audit',12,6);TRUE
})
# A half-open regulatory interval [approval, resolution), consistent with master V4.1.
union_days <- function(start,end,lo,hi){
  s<-pmax(as.numeric(start),as.numeric(lo));e<-pmin(as.numeric(end),as.numeric(hi));ok<-is.finite(s)&is.finite(e)&e>s;s<-s[ok];e<-e[ok]
  if(!length(s))return(0);o<-order(s,e);s<-s[o];e<-e[o];left<-s[1];right<-e[1];v<-0
  if(length(s)>1L) for(j in 2:length(s)){if(s[j]<=right){right<-max(right,e[j])}else{v<-v+right-left;left<-s[j];right<-e[j]}}
  v+right-left
}
stopifnot(union_days(as.Date(c('2019-01-01','2019-01-03')),as.Date(c('2019-01-05','2019-01-06')),as.Date('2019-01-01'),as.Date('2020-01-01'))==5)
HIST <- step('F26 historical Part D',function(){
  archive_url<-'https://doi.org/10.3886/E227922V1'
  write(tibble(source=archive_url,requested='Medicare Part D Spending by Drug DYT2021.zip',folder=HIST_DIR,requirement='One archived CSV with 2017-2021 total spending columns and Overall rows; browser terms may apply.'),'historical_source_request','audit')
  f<-HISTORICAL_FILE
  if(!nzchar(f)){
    candidates<-list.files(HIST_DIR,pattern='\\.(zip|csv)$',full.names=TRUE,ignore.case=TRUE)
    if(length(candidates)!=1L)stop('F26 needs exactly one historical DYT2021 ZIP/CSV in Historical_inputs (or set HISTORICAL_FILE). See README.')
    f<-candidates[1]
  }
  stopifnot(file.exists(f));original<-f
  if(grepl('\\.zip$',f,ignore.case=TRUE)){
    content<-utils::unzip(f,list=TRUE);csv<-content$Name[grepl('\\.csv$',content$Name,ignore.case=TRUE)&!grepl('(^/|^[A-Za-z]:|(^|/)\\.\\.(/|$))',content$Name)]
    if(length(csv)!=1L)stop('Archive has zero/multiple CSV files. Extract and select the drug spending BGM CSV explicitly.')
    tmp<-tempfile('cms_history_');dir.create(tmp);on.exit(unlink(tmp,recursive=TRUE),add=TRUE);utils::unzip(f,files=csv,exdir=tmp);f<-file.path(tmp,csv)
  }
  raw<-read_cms(f);yrs<-2017:2021;stopifnot(all(paste0('tot_spndng_',yrs)%in%names(raw)))
  ag<-aggregate_rows(raw);write(ag$quarantine,'historical_quarantined_rows','audit')
  write(tibble(file=basename(original),sha256=digest::digest(file=original,algo='sha256'),csv_sha256=digest::digest(file=f,algo='sha256'),source=archive_url,overall_rows=nrow(ag$all),retained_rows=nrow(ag$keep)),'historical_manifest','audit')
  # Exact product/ingredient names only. No generic-only or formulation aggregation.
  fd<-A |> filter(approval_year<=2024,!is.na(ingredient_key),nzchar(ingredient_key)) |> distinct(product_id,ingredient_key,brand) |> rename(brand_key=product_id,generic_key=ingredient_key)
  cand<-ag$keep |> inner_join(fd,by=c('brand_key','generic_key'))
  write(cand |> select(brnd_name,gnrc_name,brand,brand_key,generic_key,all_of(paste0('tot_spndng_',yrs))),'historical_exact_candidates')
  # Exclude products affected by any duplicate-key quarantine; flag for later review.
  bad<-ag$quarantine |> inner_join(fd,by=c('brand_key','generic_key')) |> pull(brand_key)
  cand<-cand |> filter(!brand_key %in% bad) |> group_by(brand_key) |> filter(n()==1L) |> ungroup()
  stopifnot(nrow(cand)>0,!anyDuplicated(cand$brand_key))
  long<-cand |> select(brand_key,brand,all_of(paste0('tot_spndng_',yrs))) |> pivot_longer(starts_with('tot_spndng_'),names_to='year_raw',values_to='spend_raw') |> transmute(product_id=brand_key,fda_brand=brand,year=as.integer(sub('tot_spndng_','',year_raw)),spend=num(spend_raw))
  stopifnot(all(is.na(long$spend)|is.finite(long$spend)&long$spend>=0))
  # Overlap audit: compare identical product-years with current release, never silently overwrite.
  overlap<-long |> filter(year %in% 2020:2021,!is.na(spend)) |> inner_join(obs |> select(product_id,year,current_spend=spend),by=c('product_id','year')) |> mutate(difference=spend-current_spend,relative_difference=ifelse(current_spend>0,difference/current_spend,NA_real_),within_1pct=abs(difference)<=pmax(.01,.01*abs(current_spend)))
  write(overlap,'historical_overlap_audit')
  # Require an overlapping observation for each retained product, and no >1% discrepancy.
  stable<-overlap |> group_by(product_id) |> summarise(n_overlap=n(),all_close=all(within_1pct),.groups='drop') |> filter(n_overlap==2L,all_close) |> pull(product_id)
  if(!length(stable))stop('No product passes strict two-year overlap reconciliation. Inspect historical_overlap_audit.')
  # The comparison is restricted to overlap-reconciled products: selection limitations remain.
  hist<-long |> filter(year<=2019,product_id %in% stable,!is.na(spend))
  rr<-lapply(seq_len(nrow(hist)),function(i){
    r<-hist[i,];a<-A |> filter(product_id==r$product_id);lo<-as.Date(paste0(r$year,'-01-01'));hi<-as.Date(paste0(r$year+1,'-01-01'));a<-a |> filter(approval_date<hi)
    if(!nrow(a))return(NULL)
    ends<-a$end_date;ends[a$event==0]<-ends[a$event==0]+1
    tibble(product_id=r$product_id,fda_brand=r$fda_brand,year=r$year,spend=r$spend,pending_days=union_days(a$approval_date,ends,lo,hi),any_pending=union_days(a$approval_date,ends,lo,hi)>0)
  })
  h<-bind_rows(rr);stopifnot(nrow(h)>0,setequal(h$year,2017:2019));write(h,'historical_reconciled_panel')
  # Nominal USD only, so no unverified historical CPI is inserted. Share comparisons unaffected by within-year CPI.
  all8<-bind_rows(h |> select(product_id,fda_brand,year,spend,any_pending),obs |> filter(product_id %in% stable) |> select(product_id,fda_brand,year,spend,any_pending))
  ids8<-all8 |> count(product_id) |> filter(n==8L) |> pull(product_id)
  write(all8,'F26_historical_combined_panel')
  summarise_year<-function(d,lab){d |> group_by(year) |> summarise(n=n_distinct(product_id),gross=sum(spend),pending=sum(spend*any_pending),share=ifelse(gross>0,pending/gross,NA_real_),.groups='drop') |> mutate(panel=lab)}
  yy<-bind_rows(summarise_year(all8,'Overlap-reconciled observed'),summarise_year(all8 |> filter(product_id %in% ids8),'Eight-year balanced'))
  write(yy,'F26_historical_annual')
  g<-ggplot(yy,aes(year,share,colour=panel))+annotate('rect',xmin=2019.5,xmax=2022.5,ymin=-Inf,ymax=Inf,fill=ORANGE,alpha=.08)+geom_line(linewidth=1)+geom_point(size=2.6)+scale_y_continuous(labels=scales::label_percent(),limits=c(0,1))+scale_x_continuous(breaks=2017:2024)+labs(title='F26 | Pre-, during- and post-emergency spending exposure',subtitle='Provisional historical exact-name links; 2020–21 overlap reconciliation required',x=NULL,y='Share of observed gross spending',colour=NULL,caption=cap('Restricted to products with reconciled spending in both overlapping years (within 1%). This selected cohort is not all oncology drugs. No causal effect; historical link decisions still require review. Nominal annual shares; no historical expenditure imputation.'))+TH
  fig(g,'F26_historical_comparison',11,6);TRUE
})
# 27. Part B vs D: strictly gated. Do not turn candidate HCPCS mappings into spending.
PARTB <- step('F27 reviewed Part B comparison',function(){
  bdec<-read('02_audit/link_decisions_B.csv');write(bdec,'part_B_candidate_review_audit')
  # Enrich review candidates with cached published HCPCS-year amounts (NOT attributed product spending).
  if(file.exists(file.path(INPUT_RUN,'01_data/cms_B_long.csv'))){
    rawb<-read('01_data/cms_B_long.csv')
    stopifnot(!anyDuplicated(rawb[c('cms_row','year')]))
    evidence<-bdec |> select(cms_row,billing_code,product_id,fda_brand,cms_brand,cms_generic,rule,reviewed,accept) |> inner_join(rawb |> select(cms_row,year,candidate_gross_spend=spend),by='cms_row',relationship='many-to-many')
    write(evidence,'part_B_HCPCS_candidate_amounts_NOT_ATTRIBUTED')
  }
  write(tibble(candidates=nrow(bdec),reviewed=sum(bdec$reviewed %in% TRUE),accepted=sum(bdec$accept %in% TRUE)),'part_B_review_counts','audit')
  # A later master run can be used only if core FDA/Part D/ChEMBL inputs are byte-identical.
  dirs<-find_run(file.path(ROOT,'runs'),c(need,'01_data/economic_panel_B.csv','02_audit/link_decisions_B.csv'))
  dirs<-dirs[vapply(dirs,match_hash,logical(1))]
  if(!length(dirs))stop('No reviewed Part B economic panel matching this snapshot. Review HCPCS candidates and rerun master first.')
  d<-dirs[1];br<-read_csv(file.path(d,'02_audit/link_decisions_B.csv'),show_col_types=FALSE);bp<-read_csv(file.path(d,'01_data/economic_panel_B.csv'),show_col_types=FALSE)
  stopifnot(nrow(br)>0,all(br$reviewed %in% TRUE),any(br$accept %in% TRUE),all(br$reviewed[br$accept %in% TRUE] %in% TRUE),!anyDuplicated(br$billing_code[br$accept %in% TRUE]),!anyDuplicated(bp[c('product_id','year')]))
  bobs<-bp |> filter(!is.na(spend),all_links_reviewed %in% TRUE,year %in% 2020:2024);stopifnot(nrow(bobs)>0,all(is.finite(bobs$spend)),all(bobs$spend>=0),!anyNA(bobs$any_pending))
  # Do not sum Part B + D. Separate denominators and coverage. Compare only matched observed panels.
  annual<-function(z,p){z |> group_by(year) |> summarise(products=n_distinct(product_id),gross=sum(spend),exposed=sum(spend*any_pending),share=ifelse(gross>0,exposed/gross,NA_real_),.groups='drop') |> mutate(part=p)}
  yy<-bind_rows(annual(obs,'Part D (provisional)'),annual(bobs,'Part B (reviewed)'));write(yy,'F27_separate_payer_panels')
  g1<-ggplot(yy,aes(year,gross/1e9,colour=part))+geom_line(linewidth=1)+geom_point(size=2.5)+scale_x_continuous(breaks=2020:2024)+labs(title='A | Observed gross spending',x=NULL,y='USD billions',colour=NULL)+TH
  g2<-ggplot(yy,aes(year,share,colour=part))+geom_line(linewidth=1)+geom_point(size=2.5)+scale_x_continuous(breaks=2020:2024)+scale_y_continuous(labels=scales::label_percent(),limits=c(0,1))+labs(title='B | Pending-product share',x=NULL,y='Share of observed spending',colour=NULL)+TH
  g<-(g1|g2)+plot_annotation(title='F27 | Separate Medicare program comparisons',caption=cap('Part B uses reviewed HCPCS links; Part D remains provisional. Programs have different populations, payment definitions and coverage. No combined total or indication-specific cost.'))
  fig(g,'F27_part_B_D_comparison',12,6);TRUE
})
# 28. Main-text candidate: four complementary panels, no conditional F26/F27 placeholders.
G28 <- step('F28 integrated publication summary',function(){
  d<-read_csv(file.path(OUT,'tables/F21_all_leave_one_out.csv'),show_col_types=FALSE)
  q<-base$products |> arrange(desc(abs(status_effect)))
  rates<-read_adv('F20_exploratory_conversion_models.csv')
  # Use the actual adjusted model's emergency term; no synthetic estimates.
  ir<-rates |> filter(startsWith(term,'era')) |> mutate(model=factor(model,levels=unique(model)),term=sub('^era','',term))
  ir<-ir |> filter(tolower(term)=='emergency')
  stopifnot(nrow(ir)>0,all(is.finite(ir$irr)),all(ir$lo>0),all(ir$hi>=ir$lo))
  y<-bal |> group_by(year) |> summarise(gross=sum(spend),exposed=sum(spend*any_pending),share=exposed/gross,.groups='drop')
  write(y,'F28_balanced_annual');write(ir,'F28_emergency_model')
  a<-ggplot(y,aes(year,share))+annotate('rect',xmin=2019.5,xmax=2022.5,ymin=-Inf,ymax=Inf,fill=ORANGE,alpha=.08)+geom_line(colour=BLUE,linewidth=1.1)+geom_point(colour=BLUE,size=2.8)+geom_text(aes(label=sprintf('%.1f%%',share*100)),vjust=-1,size=3.2)+scale_y_continuous(labels=scales::label_percent(),limits=c(0,1))+scale_x_continuous(breaks=2020:2024)+labs(title='A | Pending-product spending share',subtitle=paste(length(ids),'continuously observed products'),x=NULL,y='Share of gross spending')+TH
  top<-q |> slice_head(n=6) |> mutate(fda_brand=factor(fda_brand,levels=rev(fda_brand)))
  b<-ggplot(top,aes(100*status_effect,fda_brand,fill=status_effect<0))+geom_vline(xintercept=0,colour=GREY)+geom_col(width=.65)+scale_fill_manual(values=c('TRUE'=TEAL,'FALSE'=ORANGE),guide='none')+labs(title='B | Largest pending-status contributions',x='Percentage points',y=NULL)+TH
  dd<-d |> slice_max(abs(influence_pp),n=6,with_ties=FALSE) |> mutate(excluded_brand=factor(excluded_brand,levels=rev(excluded_brand)))
  p_c<-ggplot(dd,aes(change_pp,excluded_brand,colour=reversal))+geom_vline(xintercept=0,colour=GREY)+geom_vline(xintercept=100*base$summary$total_change,linetype=2,colour=BLUE)+geom_point(size=3)+scale_colour_manual(values=c('TRUE'=RED,'FALSE'=TEAL),guide='none')+labs(title='C | Leave-one-product-out sensitivity',subtitle='Dashed: full-panel result',x='Change (percentage points)',y=NULL)+TH
  e<-ggplot(ir,aes(irr,model))+geom_vline(xintercept=1,linetype=2,colour=GREY)+geom_errorbar(aes(xmin=lo,xmax=hi),orientation='y',width=.14,colour=BLUE)+geom_point(colour=TEAL,size=3)+scale_x_log10()+labs(title='D | Calendar-period conversion rates',subtitle='Emergency vs pre-era; 95% cluster-robust CI',x='Incidence rate ratio',y=NULL)+TH
  g<-(a|b)/(p_c|e)+plot_annotation(title='F28 | Oncology regulatory uncertainty and concentrated financial exposure',subtitle='US Medicare Part D and FDA accelerated approvals | exploratory evidence',caption=cap('Panels A–C use observed linked gross expenditure, not indication-level or net spending. Panel D is observational and does not establish a causal COVID effect. Provisional linkage and molecular review remain outstanding.'))
  fig(g,'F28_integrated_summary',14,10);TRUE
})
# 29. Audit and export. Conditional blocks remain visible, no fabricated placeholders.
expected <- c('F21_leave_one_out','F22_contribution_pareto','F23_target_status_heatmap','F24_regulatory_timeline','F25_robustness_scenarios','F26_historical_comparison','F27_part_B_D_comparison','F28_integrated_summary')
inv <- expand.grid(figure=expected,format=c('pdf','png','tiff'),stringsAsFactors=FALSE) |> as_tibble() |> mutate(path=file.path('figures',paste0(figure,'.',format)),exists=file.exists(file.path(OUT,path)),bytes=file.info(file.path(OUT,path))$size,conditional=grepl('^F2[67]',figure))
write(inv,'figure_inventory','audit')
write(status,'stage_status','audit')
write(tibble(gate=c('Historical source and overlap reconciliation','Part B independent linkage review','All original Part D linkage decisions reviewed','All original biomarkers reviewed','Causal COVID attribution','Publication readiness'),passed=c(!is.null(HIST),!is.null(PARTB),all(read('02_audit/link_decisions_D.csv')$reviewed %in% TRUE),all(A$marker_reviewed %in% TRUE),FALSE,FALSE),detail=c('Historical exact matches still provisional','No unreviewed HCPCS spending used','External author review needed','External annotation review needed','Not identified','Always false; independent scientific validation required')),'research_gates','audit')
writeLines(c('OncoFinance Robustness Extension v1.0 — NOT SUBMISSION READY',paste('Original:',INPUT_RUN),paste('Advanced:',ADVANCED_RUN),paste('Bootstrap draws:',B),paste('Seed:',SEED),'F21–25 and F28 use only the existing local datasets; no re-download needed.','F26: conditional on historical DYT2021 ZIP/CSV. Get it at https://doi.org/10.3886/E227922V1 ; place one original ZIP/CSV in Historical_inputs.','F26 requires two overlapping years to reconcile within 1%; restricted and provisional exact-name cohort.','F27: conditional on an independently reviewed Part B panel. No candidate-only financial attribution.','S01: formulation-level audit, requires original raw CMS Part D cache matching source hash. Never auto-sum candidate rows.','All spending is observed linked gross expenditure, not indication-level spending or net payer cost.','No causal COVID claims. 2023 is transition. 2024 is one post-emergency calendar year.','Inspect audit/stage_status.csv and figure_inventory.csv. A BLOCKED stage is not a completed result.','All current analyses are exploratory, particularly post-hoc influence scenarios.'),file.path(OUT,'README.txt'))
writeLines(capture.output(sessionInfo()),file.path(OUT,'audit','sessionInfo.txt'))
tryCatch({pp<-list.files(file.path(OUT,'tables'),pattern='\\.csv$',full.names=TRUE);nn<-make.unique(substr(tools::file_path_sans_ext(basename(pp)),1,25));writexl::write_xlsx(setNames(lapply(pp,function(f)read_csv(f,show_col_types=FALSE)),nn),file.path(OUT,'Robustness_Tables.xlsx'))},error=function(e)writeLines(conditionMessage(e),file.path(OUT,'audit','excel_error.txt')))
files<-list.files(OUT,recursive=TRUE,full.names=FALSE)
archive<-file.path(ROOT,'OncoFinance_Robustness_Handoff_LATEST.zip');tmp<-tempfile('robustness_',tmpdir=ROOT,fileext='.zip');oldwd<-getwd();setwd(OUT)
tryCatch(zip::zipr(tmp,files,root='.',mode='mirror',include_directories=FALSE),finally=setwd(oldwd))
stopifnot(file.exists(tmp),file.info(tmp)$size>0,setequal(utils::unzip(tmp,list=TRUE)$Name,files))
stopifnot(file.copy(tmp,archive,overwrite=TRUE));unlink(tmp)
cat('\nROBUSTNESS EXTENSION FINISHED\n',OUT,'\n',archive,'\n',sep='');print(status,n=Inf);cat('Core figure files:',sum(inv$exists&!inv$conditional),'/',sum(!inv$conditional),'\nConditional figure files:',sum(inv$exists&inv$conditional),'/',sum(inv$conditional),'\n')
if(any(status$state!='OK'))warning('One or more stages blocked. Send handoff ZIP for audit. F26/F27 may be intentionally gated.')
})


}) else V5_STAGES<-rbind(V5_STAGES,data.frame(module='Robustness',state='BLOCKED',message='No complete advanced run matching V5 input hashes'))
# Check exact stage audit for each extension that actually ran.
new_dir <- function(folder,old){p<-sort(setdiff(list.dirs(file.path(V5_ROOT,folder),recursive=FALSE,full.names=TRUE),old),decreasing=TRUE);if(length(p)==1L)p else ''}
V5_COVID_RUN<-new_dir('COVID_extension',V5_COVID_BEFORE)
V5_ROB_RUN<-new_dir('Robustness_extension',V5_ROB_BEFORE)
V5_ADV_ACTUAL<-new_dir('Advanced_extension',V5_ADV_BEFORE)
check_internal <- function(module,folder,core_only=FALSE){
 i<-match(module,V5_STAGES$module);if(is.na(i)||V5_STAGES$state[i]!='OK')return(invisible(NULL))
 if(!nzchar(folder)){V5_STAGES$state[i]<<-'BLOCKED';V5_STAGES$message[i]<<-'No unique current run directory';return(invisible(NULL))}
 f<-file.path(folder,'audit/stage_status.csv')
 if(file.exists(f)){
   x<-readr::read_csv(f,show_col_types=FALSE)
   bad<-x$state!='OK';conditional<-grepl('^F2[67] ',x$stage)
   if(any(bad & !conditional)){V5_STAGES$state[i]<<-'PARTIAL';V5_STAGES$message[i]<<-paste(x$stage[bad],collapse='; ')}
   else if(any(bad)){V5_STAGES$state[i]<<-'OK_CONDITIONAL_BLOCKS';V5_STAGES$message[i]<<-paste(x$stage[bad],collapse='; ')}
 }
 invisible(NULL)
}
check_internal('Advanced',V5_ADV_ACTUAL)
check_internal('Robustness',V5_ROB_RUN)
# Compact combined handoff: current master + current extensions, with source paths and inventory.
# Keep all individual archives and original project untouched.
package_dir<-file.path(V5_ROOT,'handoffs',paste0(format(Sys.time(),'%Y%m%d_%H%M%S'),'_',Sys.getpid()))
dir.create(package_dir,recursive=TRUE,showWarnings=FALSE)
readr::write_csv(V5_STAGES,file.path(package_dir,'V5_module_execution.csv'))
writeLines(c('V5 exploratory validation only. Not submission ready.',paste('Master run:',V5_MASTER_RUN),paste('Prior run:',V5_OLD_RUN),paste('Advanced run:',V5_ADV_RUN),'Inspect nested ZIP audit/stage_status.csv, review candidates, and formulation conservation.','Historical and Part B remain conditional. No signatures were generated automatically.','CMS methodology: https://data.cms.gov/resources/medicare-part-d-spending-by-drug-methodology','RxNorm exact name/ingredient API: https://lhncbc.nlm.nih.gov/RxNav/APIs/api-RxNorm.findRxcuiByString.html','Historical archive: https://doi.org/10.3886/E227922V1','FDA Project Confirm dates are the primary endpoint definition. Federal Register legal withdrawal date is tested separately.'),file.path(package_dir,'READ_FIRST.txt'))
masterzip<-file.path(V5_MASTER_RUN,'OncoFinance_Handoff.zip')
if(file.exists(masterzip))stopifnot(file.copy(masterzip,file.path(package_dir,'01_V5_Master.zip')))
for(i in seq_len(nrow(V5_STAGES))){
 n<-V5_STAGES$module[i];f<-file.path(V5_ROOT,paste0('OncoFinance_',n,'_Handoff_LATEST.zip'))
 # Add-on success can contain intentional internal blocks. Preserve those logs.
 if(V5_STAGES$state[i]%in%c('OK','OK_CONDITIONAL_BLOCKS','PARTIAL')&&file.exists(f))stopifnot(file.copy(f,file.path(package_dir,paste0(sprintf('%02d',i+1L),'_V5_',n,'.zip'))))
}
# Archive exact prior/new comparison tables in the outer package for convenience.
ff<-list.files(file.path(V5_MASTER_RUN,'03_tables'),pattern='^V5_',full.names=TRUE)
if(length(ff))stopifnot(all(file.copy(ff,package_dir)))
files<-list.files(package_dir,recursive=TRUE,full.names=FALSE)
archive<-file.path(V5_PROJECT,'OncoFinance_V5_Handoff_LATEST.zip');tmp<-tempfile('v5_',tmpdir=V5_ROOT,fileext='.zip')
oldwd<-getwd();setwd(package_dir);tryCatch(zip::zipr(tmp,files,root='.',mode='mirror',include_directories=FALSE),finally=setwd(oldwd))
stopifnot(file.exists(tmp),setequal(utils::unzip(tmp,list=TRUE)$Name,files),file.copy(tmp,archive,overwrite=TRUE));unlink(tmp)
cat('\nV5 VALIDATION PIPELINE FINISHED\n',archive,'\n');print(V5_STAGES,row.names=FALSE)
cat('Read the internal stage inventories; conditional figures and unresolved review are not completed evidence.\n')
}) # V5 orchestration
