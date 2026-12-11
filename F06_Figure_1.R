#!/usr/bin/env Rscript
# Use a private results directory or the reviewed aggregate display file.
study <- "F06"
a <- commandArgs(trailingOnly=TRUE)
if(length(a)!=2L) stop("Supply the results directory or aggregate CSV, then a new figure directory.")
dest <- a[2]
if(file.exists(dest) || !dir.create(dest,recursive=TRUE,mode="0700")) stop("Choose a new directory")
src <- function(file) read.csv(file,colClasses="character",check.names=FALSE,na.strings=NULL)
if(dir.exists(a[1])){
  loadcsv <- function(f) src(file.path(a[1],paste0(f,".csv")))
  s <- loadcsv("survey_estimates")
  # Freeze output schema so a row change cannot silently move an estimate.
  stopifnot(identical(s$measure,c("Primary: cost-related nonconsultation among ill members","Cost among leading-condition nonconsulters","No consultation among ill members","Cost-related nonconsultation, urban","Cost-related nonconsultation, rural","Urban minus rural cost barrier","Cost without co-reported minor illness","Cost-item availability among nonconsulters, response mode 1","Cost-item availability among nonconsulters, response mode 2","Among routed nonconsulters with a valid item: s3q9a__1 Why did [NAME] not consult regarding [ILLNESS]?:NO NEED, MINOR ILLNESS OR INJURY","Among routed nonconsulters with a valid item: s3q9a__2 Why did [NAME] not consult regarding [ILLNESS]?:TOO FAR","Among routed nonconsulters with a valid item: s3q9a__3 Why did [NAME] not consult regarding [ILLNESS]?:TOO EXPENSIVE/LACK OF MONEY","Among routed nonconsulters with a valid item: s3q9a__4 Why did [NAME] not consult regarding [ILLNESS]?:POOR QUALITY OF CARE","Among routed nonconsulters with a valid item: s3q9a__5 Why did [NAME] not consult regarding [ILLNESS]?:NO MEDICAL PERSONNEL AVAILABLE","Among routed nonconsulters with a valid item: s3q9a__6 Why did [NAME] not consult regarding [ILLNESS]?:TURNED AWAY, FACILITY WAS FULL","Among routed nonconsulters with a valid item: s3q9a__7 Why did [NAME] not consult regarding [ILLNESS]?:TURNED AWAY, FACILITY WAS CLOSED","Among routed nonconsulters with a valid item: s3q9a__8 Why did [NAME] not consult regarding [ILLNESS]?:HOSPITAL NOT HAVING SUPPLIES","Among routed nonconsulters with a valid item: s3q9a__9 Why did [NAME] not consult regarding [ILLNESS]?:LACK OF TRANSPORTATION","Among routed nonconsulters with a valid item: s3q9a__10 Why did [NAME] not consult regarding [ILLNESS]?:UNABLE DUE TO NATURAL DISASTER","Among routed nonconsulters with a valid item: s3q9a__11 Why did [NAME] not consult regarding [ILLNESS]?:SAFETY CONCERNS","Among routed nonconsulters with a valid item: s3q9a__96 Why did [NAME] not consult regarding [ILLNESS]?:OTHER (SPECIFY)")))
  i <- seq_len(nrow(s))
  d <- data.frame(study=study,key=i,s[,c("measure","n","PSUs","unit","estimate","lower95","upper95","status")])
  d[d$status=="empty domain",c("n","PSUs")] <- ""
} else d <- src(a[1])
d$key <- as.integer(d$key)
stopifnot(identical(d$key,seq_len(nrow(d))))
stopifnot(all(d$study==study),!anyDuplicated(d$key))
# Refuse legacy outputs where missing residence was silently treated as an empty domain.
n <- as.integer(d$n[match(c(1,4,5,6),d$key)])
if (anyNA(n) || any(n<=0) || n[2]+n[3]!=n[1] || n[4]!=n[1])
  stop("Residence groups do not reconcile. Regenerate results using the corrected F06 analysis.")
write.csv(d,file.path(dest,paste0(study,"_Aggregate.csv")),row.names=FALSE,na="")
ink <- "#132F42"; teal <- "#006D70"; pale <- "#D7E2E6"; warm <- "#A9471F"
pdf(file.path(dest,paste0(study,"_Figure_1.pdf")),width=7.1,height=5.85,pointsize=11,useDingbats=FALSE)
par(family="Helvetica",fg=ink,col.axis=ink,col.lab=ink,xaxs="i",yaxs="i",las=1)
s <- d[match(c(10,12,21,11,16,14,18,20,13),d$key),]
v <- as.numeric(s$estimate); l <- as.numeric(s$lower95); h <- as.numeric(s$upper95)
stopifnot(all(is.finite(c(v,l,h))),all(l<=v & v<=h))
labels <- c("No need or minor illness","Cost or lack of money","Other reason","Too far","Facility closed","No medical personnel","No transport","Safety concerns","Poor quality")
y <- rev(seq_along(v))
ticks <- pretty(c(0,h),n=5); end <- max(ticks)
par(mar=c(3.2,0.2,0.3,0.3))
plot.new();plot.window(xlim=c(-.69*end,1.43*end),ylim=c(.4,max(y)+.7))
abline(v=ticks,col=pale)
segments(0,y,end,y,col="#EFF3F5")
segments(l,y,h,y,col=teal,lwd=2)
segments(l,y-.09,l,y+.09,col=teal);segments(h,y-.09,h,y+.09,col=teal)
points(v,y,pch=21,bg=ink,col="white",cex=1.45)
text(-.68*end,y,labels,adj=0,cex=.91,col=ink)
text(1.40*end,y,sprintf("%.2f",v),adj=1,font=2,col=ink)
axis(1,at=ticks,tck=-.015,col=pale,cex.axis=.9)
mtext("Weighted share of valid responses for each reason (%)",side=1,line=2.15,cex=.92,col=ink)
invisible(dev.off())
