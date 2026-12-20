data_dir <- Sys.getenv("CFPS_DATA_DIR", "data")
out_dir <- Sys.getenv("CFPS_OUT_DIR", "results")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
read_vars <- function(filename, columns) {
  raw <- haven::read_dta(file.path(data_dir, filename), col_select = tidyselect::all_of(columns))
  as.data.frame(lapply(raw, function(x) {
    x <- as.numeric(x)
    x[x %in% c(-10,-9,-8,-2,-1)] <- NA_real_
    x
  }))
}
items <- paste0("qm", c(202:207,211,212), "_b_2")
p20 <- read_vars("cfps2020person_202306.dta",
  c("pid","fid20","age","gender","urban20","school","qp701n","cesd8",items))
p22 <- read_vars("cfps2022person_202410.dta", c("pid","fid20","school","qp701n"))
family20 <- read_vars("cfps2020famconf_202306.dta",
  c("pid","fid20","pid_a_f","pid_a_m","tb4_a20_f","tb4_a20_m"))
econ <- read_vars("cfps2020famecon_202306.dta",c("fid20","fincome1_per"))
p18 <- read_vars("cfps2018person_202012.dta",c("pid","qp701","school"))
stopifnot(!anyDuplicated(p20$pid), !anyDuplicated(p22$pid), !anyDuplicated(p18$pid),
          !anyDuplicated(family20[c("pid","fid20")]), !anyDuplicated(econ$fid20))
weekly <- function(x) ifelse(x %in% 1:8, as.numeric(x %in% 3:7), NA_real_)
child <- subset(p20, age %in% 10:17 & qp701n %in% 1:8)
stopifnot(nrow(child)==2624)
child <- merge(child,family20,by=c("pid","fid20"),all.x=TRUE)
follow <- match(child$pid,p22$pid)
stopifnot(all(is.na(follow) | child$fid20==p22$fid20[follow]))
money <- econ$fincome1_per[match(child$fid20,econ$fid20)]
cutoffs <- quantile(money,c(.01,.99),na.rm=TRUE)
support <- rowMeans(child[items], na.rm=TRUE)
support[rowSums(!is.na(child[items])) < 7] <- NA_real_
sample20 <- with(child,data.frame(
  pid,fid20,pid_a_f,pid_a_m,age,gender,urban20,cesd8,support,
  college=as.numeric(tb4_a20_f>=5 | tb4_a20_m>=5),
  income=asinh(pmax(cutoffs[1],pmin(cutoffs[2],money))/10000),
  wording=interaction(school==1,p22$school[follow]==1),
  father=weekly(p20$qp701n[match(pid_a_f,p20$pid)]),
  mother=weekly(p20$qp701n[match(pid_a_m,p20$pid)]),
  baseline=weekly(qp701n), freq=factor(qp701n), outcome=weekly(p22$qp701n[follow])))
d <- sample20[complete.cases(sample20),]
stopifnot(nrow(d)==1186, length(unique(d$fid20))==966,
          all(as.vector(table(d$baseline,d$outcome))==c(198,152,331,505)))
for (v in c("age","cesd8","income","support")) {
  ref <- d[[v]][d$baseline==1]
  d[[v]] <- (d[[v]]-mean(ref))/sd(ref)
}
prior <- function(ids) {
  x <- p18$qp701[match(ids,p18$pid)]
  ifelse(x %in% 0:50, as.numeric(x>0), NA_real_)
}
d$prior <- prior(d$pid)
d$pe18 <- as.numeric(p18$school[match(d$pid,p18$pid)]==1)
d$fp <- prior(d$pid_a_f)
d$mp <- prior(d$pid_a_m)
child_history <- subset(d,!is.na(prior)&!is.na(pe18))
trio <- d[complete.cases(d),]
stopifnot(nrow(child_history)==754,nrow(trio)==656)

basic <- c("age","gender","urban20","wording")
full <- c(basic,"income","college","support","cesd8")
specs <- list(M1=list(d,"baseline"), M2=list(d,c("baseline",basic)),
              M3=list(d,c("baseline",full)), M4=list(d,c("freq",full)),
              M4a=list(child_history,c("freq",full)),
              M5a=list(child_history,c("freq",full,"prior","pe18")),
              M4b=list(trio,c("freq",full)),
              M5b=list(trio,c("freq",full,"prior","pe18","fp","mp")))
parents <- c("father","mother")
with_products <- function(x) {
  x$fb <- x$father*x$baseline
  x$mb <- x$mother*x$baseline
  x
}
analyse <- function(id) {
  x <- with_products(specs[[id]][[1]])
  form <- reformulate(c(parents,"fb","mb",specs[[id]][[2]]),"outcome")
  rr <- glm(form, data=x, family=poisson(),na.action=na.fail)
  logit <- glm(form,data=x,family=binomial(),na.action=na.fail)
  stopifnot(rr$converged,logit$converged,!anyNA(coef(rr)),!anyNA(coef(logit)))
  covar <- function(fit) sandwich::vcovCL(fit, cluster=x$fid20,type="HC1")
  vr <- covar(rr)
  vl <- covar(logit)
  # 每个基线组内独立标准化，另一方父母与所有协变量保持各自实际分布。
  predict_group <- function(parent,level,status) {
    z <- x[x$baseline==status,]
    z[[parent]] <- level
    z <- with_products(z)
    X <- model.matrix(delete.response(terms(logit)),z,contrasts.arg=logit$contrasts)
    stopifnot(identical(colnames(X),names(coef(logit))))
    p <- plogis(drop(X %*% coef(logit)))
    c(mean(p),colMeans(X*as.numeric(p*(1-p))))
  }
  unit <- function(name) as.numeric(names(coef(rr))==name)
  summary_row <- function(scale,label,who,group,value,n) {
    relative <- scale=="RR"
    if(relative) {
      est <- sum(value*coef(rr))
      se <- sqrt(drop(value %*% vr %*% value))
      interval <- exp(est+c(0,-1,1)*qnorm(.975)*se)
    } else {
      est <- value[1]
      grad <- value[-1]
      se <- sqrt(drop(grad %*% vl %*% grad))
      interval <- 100*(est+c(0,-1,1)*qnorm(.975)*se)
    }
    data.frame(model=id,N=n,families=length(unique(x$fid20)),scale,label,who,group,
               estimate=interval[1],lower=interval[2],upper=interval[3],
               p=if(label=="probability") NA_real_ else 2*pnorm(-abs(est/se)))
  }
  rows <- list()
  diffs <- list()
  for(parent in parents){
    product <- if(parent=="father") "fb" else "mb"
    rd <- list()
    for(s in 0:1) {
      group <- if(s==0) "low" else "weekly"
      n <- sum(x$baseline==s)
      a <- predict_group(parent,1,s)
      b <- predict_group(parent,0,s)
      rd[[s+1]] <- a-b
      rows <- c(rows,list(
        summary_row("RR","within",parent,group,unit(parent)+s*unit(product),n),
        summary_row("percent","probability",paste0(parent,"_0"),group,b,n),
        summary_row("percent","probability",paste0(parent,"_1"),group,a,n),
        summary_row("pp","within",parent,group,a-b,n)))
    }
    diffs[[parent]] <- rd[[2]]-rd[[1]]
    rows <- c(rows,list(
      summary_row("RR","interaction",parent,"weekly/low",unit(product),nrow(x)),
      summary_row("pp","interaction",parent,"weekly-low",diffs[[parent]],nrow(x))))
  }
  rows <- c(rows,list(
    summary_row("RR","interaction","father/mother","weekly/low",unit("fb")-unit("mb"),nrow(x)),
    summary_row("pp","interaction","father-mother","weekly-low",diffs$father-diffs$mother,nrow(x))))
  result <- do.call(rbind,rows)
  for (s in 0:1) {
    group_name <- if(s==0) "low" else "weekly"
    result$families[result$group==group_name] <- length(unique(x$fid20[x$baseline==s]))
  }
  result$holm6 <- NA_real_
  idx <- result$label=="interaction"
  result$holm6[idx] <- p.adjust(result$p[idx],"holm")
  result
}
results <- do.call(rbind,lapply(names(specs),analyse))
stopifnot(nrow(results)==176,all(is.finite(results$estimate)),
  abs(subset(results,model=="M3"&label=="interaction"&who=="father"&scale=="RR")$p-.04411194)<1e-6)
write.csv(results,file.path(out_dir,"CFPS_stage2.csv"),row.names=FALSE,na="")

stopifnot(abs(subset(results, model=="M4"&label=="interaction"&who=="father"&scale=="RR")$p-.0310273)<1e-6)
for(id in names(specs)){
  r <- subset(results, model==id)
  for(metric in c("RR","pp")){
    within_group <- subset(r, scale==metric & label=="within")$estimate
    interactions <- subset(r, scale==metric & label=="interaction")$estimate
    contrast <- if(metric=="RR") function(a,b) a/b else function(a,b) a-b
    f <- contrast(within_group[2],within_group[1])
    m <- contrast(within_group[4],within_group[3])
    stopifnot(max(abs(interactions-c(f,m,contrast(f,m))))<1e-8)
  }
}
