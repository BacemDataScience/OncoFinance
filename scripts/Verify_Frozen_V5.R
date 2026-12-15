# Verify core original V5 results without downloading or changing source data.
local({
read <- function(p) read.csv(p,stringsAsFactors=FALSE,check.names=FALSE,na.strings=c('','NA'))
p <- read('data/master/economic_panel_D.csv')
f_all <- read('data/master/fda_cohort.csv')
f <- f_all[as.Date(f_all$approval_date)<=as.Date('2024-12-31'),,drop=FALSE]
a <- read('tables/master/table_annual_part_d.csv')
d <- read('tables/advanced/F18_decomposition_summary.csv')
stopifnot(!anyDuplicated(p[c('product_id','year')]),all(p$year%in%2020:2024),all(p$spend[!is.na(p$spend)]>=0))
obs<-p[!is.na(p$spend),];stopifnot(!anyNA(obs$any_pending))
near<-function(x,y,tol=1e-8) isTRUE(all.equal(as.numeric(x),as.numeric(y),tolerance=tol,check.attributes=FALSE))
annual <- do.call(rbind,lapply(2020:2024,function(y){z<-obs[obs$year==y,];data.frame(year=y,n=nrow(z),gross=sum(z$spend),flagged=sum(z$spend*z$any_pending))}))
a<-a[match(annual$year,a$year),]
stopifnot(near(annual$n,a$observed_products),near(annual$gross,a$observed_cohort_spend),near(annual$flagged,a$any_pending_product_spend))
ids<-names(which(table(obs$product_id)==5L));stopifnot(length(ids)==59L,nrow(f)==205L,length(unique(f$product_id))==129L)
# Symmetric weighted-rate decomposition (Kitagawa identity).
calc <- function(ids) {
  z<-obs[obs$product_id%in%ids,];b<-z[z$year%in%2020:2022,];e<-z[z$year==2024,]
  s0<-vapply(ids,function(i)sum(b$spend[b$product_id==i]),numeric(1));s1<-vapply(ids,function(i)sum(e$spend[e$product_id==i]),numeric(1))
  x0<-vapply(ids,function(i){j<-b$product_id==i;sum(b$spend[j]*b$any_pending[j])},numeric(1));x1<-vapply(ids,function(i){j<-e$product_id==i;sum(e$spend[j]*e$any_pending[j])},numeric(1))
  stopifnot(all(s0>0),all(s1>0));p0<-x0/s0;p1<-x1/s1;w0<-s0/sum(s0);w1<-s1/sum(s1)
  q0<-sum(w0*p0);q1<-sum(w1*p1);we<-sum((w1-w0)*(p0+p1)/2);se<-sum((p1-p0)*(w0+w1)/2)
  stopifnot(abs(q1-q0-we-se)<1e-10)
  c(baseline_share=q0,post_share=q1,weight_effect=we,status_effect=se,total_change=q1-q0)
}
r<-calc(ids);stopifnot(near(r,unlist(d[names(r)])))
loo<-calc(setdiff(ids,'imbruvica'));stopifnot(loo['total_change']>0,r['total_change']<0)
lo<-read('tables/robustness/F21_all_leave_one_out.csv')
stopifnot(sum(lo$excluded_brand=='Imbruvica')==1L,near(100*loo['total_change'],lo$change_pp[lo$excluded_brand=='Imbruvica']))
# Preserve exact output in a dedicated audit file, no changes to original tables.
result<-data.frame(metric=c('cohort_indications','cohort_products','observed_nominal_total','balanced_n',names(r),'excluding_imbruvica_change'),value=c(nrow(f),length(unique(f$product_id)),sum(annual$gross),length(ids),unname(r),unname(loo['total_change'])))
if (!file.exists('audit/offline_core_verification.csv')) write.csv(result,'audit/offline_core_verification.csv',row.names=FALSE) else { saved<-read('audit/offline_core_verification.csv');stopifnot(identical(saved$metric,result$metric),near(saved$value,result$value)) }
print(result,row.names=FALSE);cat('Frozen core V5 results verified.\n')
})
