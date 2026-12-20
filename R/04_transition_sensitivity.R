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
  c("pid","fid20","age","gender","urban20","school","qp701n","cesd8","psu","subpopulation",items))
p22 <- read_vars("cfps2022person_202410.dta", c("pid","fid20","school","qp701n","rswt_natpn1022n"))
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
parents <- c("father","mother")
with_products <- function(x) {
  x$fb <- x$father*x$baseline
  x$mb <- x$mother*x$baseline
  x
}
options(survey.lonely.psu="adjust", survey.adjust.domain.lonely=TRUE)
sample20$pe20 <- as.numeric(child$school==1)
sample20$selected <- as.numeric(sample20$pid %in% d$pid)
sample20$older <- as.numeric(sample20$age>=14)
sample20$wording <- sample20$outcome <- NULL
risk <- sample20[complete.cases(sample20),]
stopifnot(sum(risk$selected)==nrow(d))
candidate_vars <- c("age","older","gender","urban20","freq","pe20","income","college","support","cesd8")
early <- sample20[complete.cases(sample20[candidate_vars]),]
weight_fit <- function(pool,vars,label) {
  fit <- glm(reformulate(vars,"selected"),data=pool,family=binomial(),na.action=na.fail)
  stopifnot(fit$converged,all(fitted(fit)>0 & fitted(fit)<1),!anyNA(coef(fit)))
  index <- match(d$pid,pool$pid)
  raw <- mean(pool$selected)/fitted(fit)[index]
  stopifnot(all(is.finite(raw)))
  limits <- quantile(raw,c(.01,.99))
  w <- pmax(limits[1],pmin(limits[2],raw))
  mat <- model.matrix(fit)[,-1,drop=FALSE]
  balance <- function(weights) {
    target <- colMeans(mat)
    current <- drop(crossprod(weights,mat[index,]))/sum(weights)
    sd0 <- apply(mat,2,sd)
    max(abs(current-target)/sd0,na.rm=TRUE)
  }
  diag <- data.frame(label,target=nrow(pool),selected=nrow(d),min=min(w),max=max(w),
                     ESS=sum(w)^2/sum(w^2),max_before=balance(rep(1,nrow(d))),
                     max_after=balance(w))
  list(trim=w,raw=raw,diag=diag)
}
late <- weight_fit(risk,c("age","older","gender","urban20","freq","pe20","income",
                          "college","support","cesd8","father","mother"),"late")
broad <- weight_fit(early,candidate_vars,"broad")
diagnostics <- rbind(late$diag,broad$diag)
d$weight <- 1
pe20 <- sample20$pe20[match(d$pid,sample20$pid)]
pe22 <- as.numeric(p22$school[match(d$pid,p22$pid)]==1)
stopifnot(!anyNA(pe20),!anyNA(pe22))
frame <- p20[c("pid","psu","subpopulation")]
frame$panel <- p22$rswt_natpn1022n[match(frame$pid,p22$pid)]
frame <- frame[complete.cases(frame)&frame$panel>0,]
frame$selected <- frame$pid %in% d$pid
frame <- cbind(frame,with_products(d)[match(frame$pid,d$pid),setdiff(names(with_products(d)),"pid")])
frame$weight <- frame$panel
design <- survey::svydesign(ids=~psu,strata=~subpopulation,weights=~panel,nest=TRUE,data=frame)
domain <- subset(design,selected)
panel_data <- domain$variables
panel_data$selected <- NULL
stopifnot(setequal(panel_data$pid,intersect(d$pid,frame$pid)))
specs <- list(M4=d,late=transform(d,weight=late$trim),late_raw=transform(d,weight=late$raw),
              broad=transform(d,weight=broad$trim),matched=transform(panel_data,weight=1),
              survey=panel_data,same=d[pe20==pe22,],neither=d[pe20==0 & pe22==0,],
              omitPE=d)
analyse <- function(id) {
  x <- droplevels(with_products(specs[[id]]))
  controls <- c("freq",full)
  if(id=="omitPE" || nlevels(x$wording)==1) controls <- setdiff(controls,"wording")
  form <- reformulate(c(parents,"fb","mb",controls),"outcome")
  df <- Inf
  if(id=="survey") {
    rr <- survey::svyglm(form,design=domain,family=quasipoisson("log"))
    logit <- survey::svyglm(form,design=domain,family=quasibinomial())
    df <- rr$df.residual
    stopifnot(df==logit$df.residual, df>0)
    covar <- vcov
  } else {
    rr <- glm(form,data=x,weights=weight,family=quasipoisson("log"),na.action=na.fail)
    logit <- glm(form,data=x,weights=weight,family=quasibinomial(),na.action=na.fail)
    covar <- function(fit) sandwich::vcovCL(fit,cluster=x$fid20,type="HC1")
  }
  stopifnot(rr$converged,logit$converged,!anyNA(coef(rr)),!anyNA(coef(logit)))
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
    w <- z$weight/sum(z$weight)
    c(sum(w*p),colSums(X*as.numeric(w*p*(1-p))))
  }
  unit <- function(name) as.numeric(names(coef(rr))==name)
  summary_row <- function(scale,label,who,group,value,n) {
    relative <- scale=="RR"
    if(relative) {
      est <- sum(value*coef(rr))
      se <- sqrt(drop(value %*% vr %*% value))
      interval <- exp(est+c(0,-1,1)*qt(.975,df)*se)
    } else {
      est <- value[1]
      grad <- value[-1]
      se <- sqrt(drop(grad %*% vl %*% grad))
      interval <- 100*(est+c(0,-1,1)*qt(.975,df)*se)
    }
    data.frame(model=id,N=n,families=length(unique(x$fid20)),scale,label,who,group,
               estimate=interval[1],lower=interval[2],upper=interval[3],
               p=if(label=="probability") NA_real_ else 2*pt(-abs(est/se),df))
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
stopifnot(abs(subset(results,model=="M4"&label=="interaction"&who=="father"&scale=="RR")$p-.0310273)<1e-6)
dose <- function(pid){
  f <- p20$qp701n[match(pid,p20$pid)]
  ifelse(f==8,0,ifelse(f<3,1,ifelse(f==3,2,3)))
}
groups <- list(dose=transform(d,Fcat=dose(pid_a_f),Mcat=dose(pid_a_m)),
               history=transform(subset(d,!is.na(fp)&!is.na(mp)),
                                 Fcat=2*fp+father,Mcat=2*mp+mother))
stopifnot(nrow(groups$history)==947)
category_model <- function(kind,s){
  x <- droplevels(subset(groups[[kind]],baseline==s))
  form <- reformulate(c("Fcat","Mcat","freq",full),"outcome")
  fit_model <- function(z) {
    fit <- glm(form,data=z,family=poisson(),na.action=na.fail)
    stopifnot(fit$converged,!anyNA(coef(fit)))
    list(b=coef(fit),v=sandwich::vcovCL(fit,cluster=z$fid20,type="HC1"))
  }
  if(kind=="dose") trend <- fit_model(x)
  x$Fcat <- factor(x$Fcat,levels=0:3)
  x$Mcat <- factor(x$Mcat,levels=0:3)
  model <- fit_model(x)
  rows <- lapply(c("Fcat","Mcat"),function(parent) {
    keys <- paste0(parent,1:3)
    b <- model$b[keys]
    V <- model$v[keys,keys]
    joint <- pchisq(drop(crossprod(b,solve(V,b))),3,lower.tail=FALSE)
    trend_p <- if(kind=="dose") 2*pnorm(-abs(trend$b[parent])/sqrt(trend$v[parent,parent])) else NA_real_
    se <- sqrt(diag(V))
    n <- table(x[[parent]])
    events <- table(x[[parent]][x$outcome==1])
    data.frame(kind,baseline=s,parent,category=0:3,n=as.integer(n),events=as.integer(events),
               RR=c(1,exp(b)),lower=c(NA,exp(b-1.96*se)),upper=c(NA,exp(b+1.96*se)),
               p=c(NA,2*pnorm(-abs(b/se))),joint,trend_p=unname(trend_p))
  })
  do.call(rbind,rows)
}
cats <- do.call(rbind,lapply(names(groups),function(k)rbind(category_model(k,0),category_model(k,1))))
cats$holm_joint <- rep(p.adjust(cats$joint[cats$category==0],"holm"),each=4)
cats$holm_trend <- NA_real_
cats$holm_trend[cats$kind=="dose"] <- rep(p.adjust(cats$trend_p[cats$category==0 & cats$kind=="dose"],"holm"),each=4)
write.csv(cats,file.path(out_dir,"CFPS_groups.csv"),row.names=FALSE,na="")
write.csv(results,file.path(out_dir,"CFPS_sensitivity.csv"),row.names=FALSE,na="")
write.csv(diagnostics,file.path(out_dir,"CFPS_weights.csv"),row.names=FALSE)
