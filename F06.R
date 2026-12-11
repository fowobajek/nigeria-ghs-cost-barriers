#!/usr/bin/env Rscript
# Nigeria GHS-Panel Wave 5 | F06 | Standalone SAP implementation | v0.4 | 2026-12-11
study <- "F06"
# Public copy omits the private audit targets in record() calls.
# Run from any directory. Each script includes all of its own derivation and validation code.
args <- commandArgs(trailingOnly = TRUE)
test <- identical(args, "--self-test")
if (!test && (length(args) < 3 || args[1] != "--run" || length(args) > 4)) {
  cat("Usage: Rscript study.R --self-test\n",
      "       Rscript study.R --run RELEASE_DIRECTORY NEW_OUTPUT_DIRECTORY [OPTIONAL_STUDY_INPUT]\n")
  quit(status = if (length(args) && !identical(args, "--help")) 2 else 0)
}
if (!requireNamespace("haven", quietly = TRUE)) stop("Install the haven package.")
stopifnot(length(args) != 4 || study %in% c("F07","F15"))
frame <- NULL
psus <- NULL
design_df <- NA_integer_
read_log <- list()
checks <- list()
linkage <- list()
estimates <- list()
record <- function(label, actual, expected = NA_real_) {
  checks[[length(checks)+1L]] <<- data.frame(check=label, observed=actual, audited=expected)
  if (!test && is.finite(expected) && actual != expected)
    stop(sprintf("%s: observed %s, expected %s for v03. Reconcile release or derivation.", label, actual, expected))
}
read_module <- function(name) {
  path <- file.path(input, paste0(name, ".sav"))
  if (!file.exists(path)) stop("Missing input: ", path)
  read_log[[name]] <<- data.frame(file=basename(path), md5=unname(tools::md5sum(path)))
  as.data.frame(haven::read_sav(path, user_na=FALSE))
}
save_table <- function(x, name) write.csv(x, file.path(stage, paste0(name,".csv")), row.names=FALSE, na="")
keys <- function(x, cols) {
  stopifnot(all(cols %in% names(x)), !anyNA(x[cols]))
  do.call(paste, c(unname(as.list(x[cols])), sep="/"))
}
join <- function(x, y, cols, add, label) {
  stopifnot(all(add %in% names(y)), !any(add %in% names(x)))
  left <- keys(x,cols); right <- keys(y,cols)
  if (anyDuplicated(right)) stop(label, ": duplicated source key")
  i <- match(left,right)
  linkage[[length(linkage)+1L]] <<- data.frame(join=label, rows=nrow(x), matched=sum(!is.na(i)), unmatched=sum(is.na(i)))
  for (v in add) x[[v]] <- y[[v]][i]
  x
}
person_key <- c("hhid","indiv")
roster <- function(visit) {
  x <- read_module(paste0("sect1_",visit,"w5"))
  stopifnot(!anyDuplicated(keys(x,person_key)))
  x[x$NEWMEMBER %in% 1 | (x$NEWMEMBER %in% 0 & x$s1q4 %in% 1),,drop=FALSE]
}
binary <- function(x) ifelse(x %in% 1,1,ifelse(x %in% 2,0,NA_real_))
nonneg <- function(x) is.finite(x) & x >= 0
init_frame <- function() {
  cv <- read_module("secta_plantingw5")
  stopifnot(!anyDuplicated(keys(cv,"hhid")))
  if (!"sector" %in% names(cv)) stop("Missing planting cover sector")
  dictionary <- attr(cv$sector, "labels")
  if (!all(c("1. URBAN","2. RURAL") %in% names(dictionary)) ||
      !all(dictionary[c("1. URBAN","2. RURAL")] == 1:2)) stop("Unexpected cover sector dictionary")
  f <- cv[is.finite(cv$wt_cross_wave5) & cv$wt_cross_wave5>0,,drop=FALSE]
  f$ps <- keys(f,c("strata","cluster"))
  psus <<- unique(f[c("ps","strata")])
  counts <- table(psus$strata)
  stopifnot(all(counts >= 2))
  design_df <<- nrow(psus) - length(counts)
  record("Positive-weight households",nrow(f))
  record("Original planting PSUs",nrow(psus))
  record("Full-design degrees of freedom",design_df)
  frame <<- f
}
design_fields <- function(x) {
  i <- match(x$hhid,frame$hhid)
  x$w <- frame$wt_cross_wave5[i]
  x$ps <- frame$ps[i]
  # Authoritative household residence, matched by hhid, never by row position.
  x$sector <- as.numeric(frame$sector[i])
  if (any(is.finite(x$w) & !x$sector %in% 1:2)) stop("Missing or invalid cover sector in design")
  x
}

# First-stage Taylor linearisation of weighted domain means. Every original PSU
# receives an influence total, including zero for absent/out-of-domain records.
# Adding influence vectors before computing variance retains paired covariance.
ratio <- function(d, value, domain=TRUE) {
  ok <- rep_len(domain,nrow(d)) %in% TRUE & is.finite(value) & is.finite(d$w)
  stopifnot(length(value)==nrow(d))
  x <- as.numeric(value[ok]); w <- d$w[ok]; p <- d$ps[ok]
  u <- rep(0,nrow(psus)); m <- NA_real_
  if (length(w)) {
    m <- weighted.mean(x,w)
    a <- rowsum(w*(x-m)/sum(w),p,reorder=FALSE)
    u[match(rownames(a),psus$ps)] <- a[,1]
  }
  list(m=m,u=u,rows=which(ok), ps=unique(p), event=unique(p[x!=0]), other=unique(p[x==0]),
       cases=sum(x!=0),hh=unique(d$hhid[ok]))
}
linear_se <- function(u) {
  by_stratum <- split(u, psus$strata)
  sqrt(sum(vapply(by_stratum,function(v) length(v)*var(v),numeric(1))))
}
# For quantitative means, strictly positive observations in two distinct
# PSUs support reporting. A zero observation is not required for amounts.
mean_supported <- function(r) length(r$event)>=2
report <- function(label,r,unit="mean",multiplier=1,ref=NULL,binary_terms=FALSE,flow=FALSE) {
  m <- r$m; u <- r$u
  binary <- unit=="percent" || binary_terms
  supported <- function(z) mean_supported(z) && (!binary || length(z$other)>=2)
  suppressed <- !supported(r)
  boundary_flow <- flow && length(r$rows)>0 && r$m %in% c(0,1)
  if(boundary_flow) suppressed <- FALSE
  allrows <- r$rows; allps <- r$ps; allhh <- r$hh
  if (!is.null(ref)) {
    m <- m-ref$m; u <- u-ref$u
    suppressed <- suppressed || !supported(ref)
    allrows <- union(allrows,ref$rows); allps <- union(allps,ref$ps); allhh <- union(allhh,ref$hh)
  }
  se <- linear_se(u)
  crit <- qt(.975,design_df)
  ci <- c(NA_real_,NA_real_)
  if (is.finite(m) && !suppressed && length(allps)>=2) {
    if (unit=="percent") {
      if (m>0 && m<1) ci <- plogis(qlogis(m)+c(-1,1)*crit*se/(m*(1-m)))
    } else ci <- m+c(-1,1)*crit*se
  }
  estimates[[length(estimates)+1L]] <<- data.frame(measure=label,unit=unit,n=length(allrows),
    households=length(allhh),PSUs=length(allps),nonzero_n=r$cases,nonzero_PSUs=length(r$event),
    zero_PSUs=length(r$other),reference_n=if(is.null(ref)) NA_integer_ else length(ref$rows),
    reference_nonzero_PSUs=if(is.null(ref)) NA_integer_ else length(ref$event),
    reference_zero_PSUs=if(is.null(ref)) NA_integer_ else length(ref$other),
    estimate=if(suppressed) NA_real_ else m*multiplier,lower95=ci[1]*multiplier,upper95=ci[2]*multiplier,
    status=if (!is.finite(m)) "empty domain" else if(suppressed) "sparse; internal counts only" else if(boundary_flow) "observed coverage boundary; interval unavailable" else if(anyNA(ci)) "precision unavailable" else "estimated")
  invisible(r)
}
average <- function(label,d,x,domain=TRUE) report(label,ratio(d,x,domain))
prop <- function(label,d,x,domain=TRUE) report(label,ratio(d,x,domain),"percent",100)
same <- function(a,b) stopifnot(isTRUE(all.equal(as.numeric(a),as.numeric(b),tolerance=1e-9)))
# Optional synthetic cross-check of variance against a separately implemented
# stratified svymean, including PSUs with zero domain contribution.
check_engine <- function() {
  if (!requireNamespace("survey",quietly=TRUE)) stop("Self-test requires the survey package.")
  g <- design_fields(frame); g$v <- seq_len(nrow(g)) %% 5; g$in_domain <- seq_len(nrow(g)) %% 4 != 0 & g$ps != psus$ps[1]
  z <- ratio(g,g$v,g$in_domain)
  des <- survey::svydesign(~cluster,strata=~strata,weights=~w,nest=TRUE,data=g)
  independent <- survey::svymean(~v,subset(des,in_domain))
  same(z$m,coef(independent)); same(linear_se(z$u),survey::SE(independent))
  g$den1 <- as.integer(g$in_domain); g$den2 <- as.integer(g$sector==1)
  g$num1 <- g$v*g$den1; g$num2 <- g$v*g$den2
  gdes <- survey::svydesign(~cluster,strata=~strata,weights=~w,nest=TRUE,data=g)
  totals <- survey::svytotal(~num1+den1+num2+den2,gdes)
  ref <- survey::svycontrast(totals,quote(num1/den1-num2/den2))
  z2 <- ratio(g,g$v,g$den2==1)
  same(z$m-z2$m,coef(ref)); same(linear_se(z$u-z2$u),survey::SE(ref))
  # Exercise the actual reporter, then discard fixture-only report rows.
  prior <- estimates
  on.exit(estimates <<- prior,add=TRUE)
  h <- g[!duplicated(g$ps),]
  amount <- as.numeric(seq_len(nrow(h))==1L)*5
  limited <- average("test sparse amount",h,amount)
  last <- function() tail(estimates,1)[[1]]
  stopifnot(is.na(last()$estimate),is.na(last()$lower95),last()$nonzero_PSUs==1)
  ample <- average("test positive-only amount",h,seq_len(nrow(h)))
  stopifnot(is.finite(last()$estimate),is.finite(last()$upper95),last()$zero_PSUs==0)
  report("test reference arm",ample,ref=limited)
  stopifnot(is.na(last()$estimate))
  prop("test substantive proportion",h,rep(TRUE,nrow(h)))
  stopifnot(is.na(last()$estimate))
  report("test perfect coverage",ratio(h,rep(TRUE,nrow(h))),"percent",100,flow=TRUE)
  stopifnot(last()$estimate==100,is.na(last()$upper95))
  report("test zero coverage",ratio(h,rep(FALSE,nrow(h))),"percent",100,flow=TRUE)
  stopifnot(last()$estimate==0,is.na(last()$lower95))

}

# Row identifiers are confined to this owner-only subdirectory. Ordinary
# output tables contain aggregate counts.
restricted_rows <- function(data, excluded, reason, name) {
  stopifnot(length(excluded)==nrow(data),!anyNA(excluded),length(reason)==nrow(data))
  id <- intersect(c("hhid","indiv"),names(data))
  rows <- data[excluded,id,drop=FALSE]
  rows$reason <- as.character(reason[excluded])
  rows$positive_design_weight <- is.finite(data$w[excluded])
  stopifnot(!anyDuplicated(keys(rows,id)),all(!is.na(rows$reason) & nzchar(rows$reason)))
  folder <- file.path(stage,"restricted")
  if (!dir.exists(folder) && !dir.create(folder,mode="0700")) stop("Cannot create restricted audit directory")
  target <- file.path(folder,paste0(name,".csv"))
  write.csv(rows,target,row.names=FALSE)
  if (.Platform$OS.type=="unix" && !Sys.chmod(target,"0600")) stop("Cannot protect exclusion log")
  if(test) {
    saved <- read.csv(target,stringsAsFactors=FALSE)
    stopifnot(nrow(saved)==sum(excluded),identical(as.character(saved$reason),rows$reason),
              identical(names(saved),c(id,"reason","positive_design_weight")))
  }
}
illness_reason <- function(linked,classified,q5_no,reason,downstream) {
  why <- rep("unresolved illness screen",length(linked))
  why[q5_no & downstream] <- "Q5 no with downstream illness or provider"
  why[q5_no & reason] <- "Q5 no with illness or injury consultation reason"
  why[!linked] <- "no linked health interview"
  why[classified] <- NA_character_
  why
}
get_health <- function() {
  r <- roster("planting")
  h <- read_module("sect3_plantingw5"); h$linked_health <- TRUE
  if (!"sector" %in% names(h)) stop("Missing independent sector check in health file")
  h$health_sector <- as.numeric(h$sector)
  vars <- grep("^s3q",names(h),value=TRUE)
  a <- design_fields(join(r,h,person_key,c(vars,"linked_health","health_sector"),"current roster to planting health"))
  valid <- is.finite(a$w)
  disagree <- valid & (is.na(a$health_sector) | a$sector != a$health_sector)
  record("Missing or discordant health sector in design",sum(disagree))
  if (any(disagree)) stop("Sector does not agree across cover and health modules")
  linkage[[length(linkage)+1L]] <<- data.frame(join="current roster to positive-weight planting cover by hhid",
    rows=nrow(a),matched=sum(valid),unmatched=sum(!valid))
  if(test) stopifnot(!"sector" %in% names(r), all(a$sector==1+a$hhid%%2))
  reasons <- as.matrix(a[paste0("s3q4_",1:3)])
  reason <- a$s3q3 %in% 1 & rowSums(reasons==1 | reasons==2,na.rm=TRUE)>0
  conflict <- a$s3q5 %in% 2 & (reason | !is.na(a$s3q6_1) | !is.na(a$s3q9_1))
  a$ill <- !conflict & (reason | a$s3q5 %in% 1)
  a$classified <- !conflict & (a$ill | a$s3q5 %in% 2)
  a$illness_exclusion <- illness_reason(a$linked_health %in% TRUE,a$classified,
    a$s3q5 %in% 2,reason,!is.na(a$s3q6_1) | !is.na(a$s3q9_1))
  restricted_rows(a,!a$classified,a$illness_exclusion,"illness_exclusions")
  if(test) {
    probe <- illness_reason(c(TRUE,TRUE,FALSE,TRUE,TRUE),c(FALSE,FALSE,FALSE,FALSE,TRUE),
      c(TRUE,TRUE,FALSE,FALSE,FALSE),c(TRUE,FALSE,FALSE,FALSE,FALSE),c(TRUE,TRUE,FALSE,FALSE,FALSE))
    stopifnot(identical(probe,c("Q5 no with illness or injury consultation reason",
      "Q5 no with downstream illness or provider","no linked health interview","unresolved illness screen",NA_character_)))
  }
  codes <- attr(h$s3q9_1,"labels")
  if (!all(c(1,3,8,11) %in% codes)) stop("Unexpected provider dictionary")
  a$provider <- a$s3q9_1 %in% setdiff(codes,1)
  a$nobody <- a$s3q9_1 %in% 1 & is.na(a$s3q9_2)
  a$B <- ifelse(a$provider,1,ifelse(a$nobody,0,NA_real_))
  a$cost <- ifelse(a$provider,0,ifelse(a$nobody,binary(a$s3q9a__3),NA_real_))
  record("Roster in design",sum(is.finite(a$w)))
  record("Unresolved Q5 or downstream conflict",sum(!a$classified & is.finite(a$w)))
  record("Ill members in design",sum(a$ill & is.finite(a$w)))
  record("Q5 skipped after consultation for illness",sum(reason & is.na(a$s3q5)))
  record("Q5 no with illness reason",sum(a$s3q5 %in% 2 & reason))
  record("Q5 no with downstream illness/provider but no illness reason",sum(conflict & !reason))
  record("Unlinked current members",sum(!(a$linked_health %in% TRUE)))
  record("Conflicting provider positions",sum(a$s3q9_1 %in% 1 & !is.na(a$s3q9_2)))
  a
}

analyse <- function() {
  d <- get_health()
  domain <- d$ill & is.finite(d$cost); no <- domain & d$nobody
  why <- ifelse(d$nobody,"missing or invalid cost response","unresolved provider response")
  why[!d$ill & d$classified] <- "classified without illness or injury"
  why[!d$classified] <- d$illness_exclusion[!d$classified]
  why[domain & !is.finite(d$w)] <- "outside positive-weight design"
  restricted_rows(d,!(domain & is.finite(d$w)),why,"primary_exclusions")
  record("Nonconsulters in design",sum(no & is.finite(d$w)))
  main <- prop("Primary: cost-related nonconsultation among ill members",d,d$cost,domain)
  cond <- prop("Cost among leading-condition nonconsulters",d,d$cost,no)
  share <- prop("No consultation among ill members",d,d$nobody,domain)
  same(main$m,share$m*cond$m); stopifnot(identical(main$rows[d$cost[main$rows]==1],cond$rows[d$cost[cond$rows]==1]))
  if(test) stopifnot(d$cost[4]==0,d$cost[16]==1,d$cost[17]==0,is.na(d$cost[14]))
  record("Design-supported cost reports",main$cases)
  record("Original PSUs with a cost report",length(main$event))
  urban <- prop("Cost-related nonconsultation, urban",d,d$cost,domain & d$sector %in% 1)
  rural <- prop("Cost-related nonconsultation, rural",d,d$cost,domain & d$sector %in% 2)
  report("Urban minus rural cost barrier",urban,"percentage points",100,rural,TRUE)
  if (!length(urban$rows) || !length(rural$rows) || length(intersect(urban$rows,rural$rows)) ||
      !setequal(c(urban$rows,rural$rows),main$rows) || urban$cases+rural$cases!=main$cases)
    stop("Residence groups do not partition the primary sample and events")
  record("Primary members with linked urban or rural sector",length(urban$rows)+length(rural$rows))
  record("Primary events with linked urban or rural sector",urban$cases+rural$cases)
  if (test) {
    z <- tail(estimates,3)
    stopifnot(all(vapply(z,function(v) v$status=="estimated",logical(1))),
              all(d$hhid[urban$rows]%%2==0),all(d$hhid[rural$rows]%%2==1))
    same(z[[3]]$estimate,z[[1]]$estimate-z[[2]]$estimate)
    same(z[[3]]$lower95,100*(urban$m-rural$m-qt(.975,design_df)*linear_se(urban$u-rural$u)))
  }
  minor <- binary(d$s3q9a__1)
  adjusted <- ifelse(d$cost==0,0,ifelse(is.finite(minor),1-minor,NA))
  if (any(domain & !is.finite(adjusted))) stop("Minor-illness response unresolved on sensitivity denominator")
  prop("Cost without co-reported minor illness",d,adjusted,domain)
  for (s in 1:2) {
    coverage <- ratio(d,is.finite(binary(d$s3q9a__3)),d$ill & d$nobody & d$s3q1 %in% s)
    report(paste("Cost-item availability among nonconsulters, response mode",s),coverage,"percent",100,flow=TRUE)
  }
  for (v in grep("^s3q9a__",names(d),value=TRUE)) {
    reason <- prop(paste("Among routed nonconsulters with a valid item:",v,attr(d[[v]],"label")),
      d,binary(d[[v]]),d$ill & d$nobody)
    if(test && v=="s3q9a__2") {
      edge <- which(d$ill & d$nobody & is.na(d$cost) & d[[v]] %in% 1 & is.finite(d$w))
      stopifnot(length(edge)>0,all(edge %in% reason$rows),!any(edge %in% cond$rows))
    }
  }
  flow <- c(sum(is.finite(d$w)),sum(d$ill & is.finite(d$w)),length(main$rows),
    sum(d$ill & d$nobody & is.finite(d$w)),length(cond$rows),cond$cases)
  labels <- c("Current roster","Ill members","Ill, cost resolved","Routed nonconsulters",
    "Nonconsulters, cost resolved","Cost cited")
  save_table(data.frame(stage=labels,n=flow),"cohort_flow")
  pdf(file.path(stage,"cohort_flow.pdf"),width=9,height=4)
  par(mar=c(4,12,2,2))
  barplot(rev(flow),names.arg=rev(labels),horiz=TRUE,las=1,col="#187782",
    xlab="Design-supported people (unweighted)",main="Cost-item eligibility and response")
  dev.off()
}

# Standalone fictional fixture. Source records are written to R's temporary
# directory as SPSS files, so self-test exercises the actual reader and joins.
make_fixture <- function() {
  cv <- data.frame(hhid=1:48,cluster=rep(1:8,each=6),strata=rep(1:2,each=24),
    wt_cross_wave5=1+((1:48)%%3)/4,sector=1+(1:48)%%2,interview_result=1,zone=rep(1:2,each=24))
  save_sav <- function(name,x) haven::write_sav(x,file.path(input,paste0(name,".sav")))
  cv$sector <- haven::labelled(cv$sector,c("1. URBAN"=1,"2. RURAL"=2))
  save_sav("secta_plantingw5",cv[rev(seq_len(nrow(cv))),])
  p <- cv[rep(1:48,each=3),c("hhid","zone")]
  p$indiv <- rep(1:3,48); p$NEWMEMBER <- as.numeric(p$indiv==3); p$s1q4 <- ifelse(p$NEWMEMBER==0,1,NA_real_)
  p$s1q2 <- 1+(p$hhid+p$indiv)%%2; p$s1q6 <- c(34,66,15)[p$indiv]
  p$s1q6[p$hhid==1 & p$indiv==1] <- 14

  save_sav("sect1_plantingw5",p)
  h <- p[person_key]; id <- seq_len(nrow(h)); kind <- h$hhid %% 6
  # Houses in group 0 have no spending route. Group 1 mixes a zero-cost
  # provider with a nonconsulter; group 2 has multiple positive outlays.
  provider <- kind %in% c(2,3,4) | (kind==1 & h$indiv!=1)
  ill <- !(kind==5 & h$indiv!=1)
  nobody <- ill & !provider
  h$s3q1 <- 1+id%%2; h$s3q3 <- ifelse(provider | id%%4==0,1,2)
  h$s3q4_1 <- ifelse(h$s3q3==1,ifelse(provider & id%%2==0,1,4),NA_real_)
  h$s3q4_2 <- h$s3q4_3 <- NA_real_
  h$s3q5 <- ifelse(h$s3q4_1 %in% 1,NA_real_,ifelse(ill,1,2))
  h$s3q6_1 <- ifelse(ill,2,NA_real_)
  pc <- ifelse(provider,ifelse(id%%3==0,11,3),ifelse(nobody,1,NA_real_))
  h$s3q9_1 <- haven::labelled(pc,c(nobody=1,doctor=3,pharmacist=8,chemist=11))
  h$s3q9_2 <- NA_real_; h$s3q10 <- haven::labelled(ifelse(provider,ifelse(id%%2==0,9,1),NA_real_),c(home=9,hospital=1))
  h$s3q7 <- ifelse(ill,1+id%%2,NA_real_); h$s3q8 <- ifelse(h$s3q7==1,id%%25,NA_real_)
  h$s3q18 <- ifelse(id%%13==0,1,2); h$s3q19 <- ifelse(h$s3q18==1,3,NA_real_)
  for(j in 1:11) h[[paste0("s3q9a__",j)]] <- ifelse(nobody,ifelse((id+j)%%3==0,1,2),NA_real_)
  h$s3q9a__3 <- ifelse(nobody,ifelse(h$indiv==1,1,2),NA_real_)
  h$s3q12 <- ifelse(provider,ifelse(kind==1,0,20),NA_real_)
  h$s3q13 <- ifelse(provider & h$s3q10 %in% 1,5,NA_real_)
  h$s3q16 <- ifelse(provider,ifelse(kind==1,2,1),NA_real_)
  h$s3q17 <- ifelse(h$s3q16 %in% 1,10,NA_real_); h$s3q17a <- h$s3q17
  h$s3q20 <- ifelse(h$s3q18==1,50,NA_real_)
  h$s3q5[1] <- 2  # contradiction with downstream illness/provider
  edge <- tail(which(nobody),1)
  h$s3q9a__3[edge] <- NA_real_
  h$s3q9a__2[edge] <- 1
  h$sector <- cv$sector[match(h$hhid,cv$hhid)]
  save_sav("sect3_plantingw5",h[rev(seq_len(nrow(h))),])
}

run <- function() {
  if(test) {
    input <<- tempfile(paste0(study,"_fictional_")); dir.create(input)
    on.exit(unlink(input,recursive=TRUE),add=TRUE)
    make_fixture()
    destination <- file.path(input,"synthetic_results")
  } else {
    input <<- normalizePath(args[2],mustWork=TRUE)
    if(!dir.exists(input)) stop("Expected a release directory")
    destination <- path.expand(args[3])
  }
  if(file.exists(destination)) stop("Output already exists. Supply a new directory.")
  parent <- dirname(destination)
  if(!dir.exists(parent) && !dir.create(parent,recursive=TRUE)) stop("Cannot create output parent")
  stage <<- tempfile(paste0(".",study,"_"),tmpdir=parent)
  if(!dir.create(stage,mode="0700")) stop("Cannot create staging directory")
  on.exit(if(dir.exists(stage)) unlink(stage,recursive=TRUE),add=TRUE)
  diagnose <- function(e) {
    if (!test) {
      folder <- paste0(destination,"_diagnostics")
      if (file.exists(folder)) folder <- tempfile(paste0(basename(folder),"_"),tmpdir=parent)
      if (dir.create(folder,mode="0700")) {
        message("Failure diagnostics: ",folder)
        if(length(checks)) write.csv(do.call(rbind,checks),file.path(folder,"checks.csv"),row.names=FALSE)
        private <- file.path(stage,"restricted")
        if(dir.exists(private) && !file.rename(private,file.path(folder,"restricted")))
          warning("Could not retain restricted exclusions in failure diagnostics")
        writeLines(conditionMessage(e),file.path(folder,"failure.txt"))
      }
    }
    stop(conditionMessage(e),call.=FALSE)
  }
  tryCatch({
  init_frame()
  if(test && study!="F42") check_engine()
  analyse()
  },error=diagnose)
  save_table(do.call(rbind,checks),"denominator_checks")
  save_table(do.call(rbind,linkage),"linkage")
  save_table(do.call(rbind,read_log),"input_manifest")
  # Freeze a per-study snapshot of the investigator-maintained history.
  history_path <- Sys.getenv("GHS_STUDY_HISTORY_CSV")
  history <- data.frame(study=study,date_utc="2026-12-11",event="protocol amendment",
    inspection_stage="before primary analysis",detail="Pre-analysis reporting and audit revision",
    basis="Final pre-analysis check",stringsAsFactors=FALSE)
  if (nzchar(history_path)) {
    ledger <- read.csv(history_path,colClasses="character",na.strings=character())
    stopifnot(all(names(history) %in% names(ledger)))
    history <- ledger[ledger$study %in% c(study,"ALL"),names(history),drop=FALSE]
    if(!nrow(history)) stop("Study history contains no entries for ",study)
  }
  if (!any(history$study=="F06" & history$event=="deviation" &
           grepl("F06 v0.4",history$detail,fixed=TRUE))) {
    history <- rbind(history,data.frame(study="F06",date_utc="2026-12-11",event="deviation",
      inspection_stage="after initial results and before corrected comparison",
      detail="F06 v0.4 restores sector from the planting cover by hhid after omission in v0.3.",
      basis="Prespecified urban minus rural contrast. Primary definition unchanged."))
  }
  save_table(history,"study_history")
  save_table(history[history$event=="deviation",,drop=FALSE],"deviation_log")
  if(length(estimates)) save_table(do.call(rbind,estimates),"survey_estimates")
  writeLines(c(paste("Study",study,"implementation v0.4, SAP v0.3"),"Nigeria GHS-Panel Wave 5 v03",
    paste("Execution time (UTC)",format(Sys.time(),tz="UTC",usetz=TRUE)),
    paste("Synthetic fixture",test),paste("haven",packageVersion("haven")),
    "Restricted exclusion logs contain roster keys. Keep them within controlled storage. Review aggregate cells and related margins before release.",
    capture.output(sessionInfo())),file.path(stage,"run_record.txt"))
  if(file.exists(destination) || !file.rename(stage,destination)) stop("Could not commit completed outputs")
  message(if(test) paste(study,"synthetic end-to-end checks passed") else paste("Completed",study,"in",destination))
}
run()
