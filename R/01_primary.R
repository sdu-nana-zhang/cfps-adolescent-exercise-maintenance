options(stringsAsFactors = FALSE,
  scipen = 999,
  survey.lonely.psu = "adjust",
  survey.adjust.domain.lonely = TRUE)
ANALYSIS_NAME <- "CFPS_parental_participation_final_analysis"
FILES0 <- c(person20="cfps2020person_202306.dta",
  famconf20="cfps2020famconf_202306.dta",
  famecon20="cfps2020famecon_202306.dta",
  person22="cfps2022person_202410.dta")
DATA_DIR <- Sys.getenv("CFPS_DATA_DIR", "data")
OUT_DIR <- Sys.getenv("CFPS_OUT_DIR", "results")
FILES <- setNames(file.path(DATA_DIR, FILES0), names(FILES0))
if (any(!file.exists(FILES))) stop("缺少数据文件：\n", paste(FILES[!file.exists(FILES)], collapse="\n"))
dir.create(OUT_DIR, recursive=TRUE, showWarnings=FALSE)
pkgs <- c("haven","dplyr","readr","tibble","sandwich","survey")
miss_pkg <- pkgs[!vapply(pkgs, requireNamespace, logical(1), quietly=TRUE)]
if (length(miss_pkg)) stop("请先安装：install.packages(c(", paste(sprintf('"%s"', miss_pkg), collapse=","), "))")
suppressPackageStartupMessages({library(haven)
library(dplyr)
library(readr)
library(tibble)
library(sandwich)
library(survey)})
MISS <- c(-10,-9,-8,-2,-1)
SUPPORT <- c("qm202_b_2","qm203_b_2","qm204_b_2","qm205_b_2","qm206_b_2","qm207_b_2","qm211_b_2","qm212_b_2")
VERIFY_SAMPLE <- TRUE
read_sel <- function(path, vars) {
  nms <- names(haven::read_dta(path, n_max=0))
  z <- setdiff(vars, nms)
  if (length(z)) stop(basename(path), " 缺少变量：", paste(z, collapse=", "))
  as.data.frame(haven::read_dta(path, col_select=dplyr::all_of(vars)))
}
clean <- function(x, ids=character()) {
  for (v in names(x)) {
    x[[v]] <- as.numeric(haven::zap_labels(x[[v]]))
    if (!v %in% ids) x[[v]][x[[v]] %in% MISS] <- NA_real_
  }
  x
}
weekly <- function(x) ifelse(x %in% 3:7,1,ifelse(x %in% c(1,2,8),0,NA_real_))
high <- function(x) ifelse(x %in% 4:7,1,ifelse(x %in% c(1,2,3,8),0,NA_real_))
high30 <- function(f,
  m) ifelse(f %in% 4:7 & !is.na(m) & m>=30,
  1,
  ifelse(f %in% c(1,2,3,8) | (f %in% 4:7 & !is.na(m) & m<30),0,NA_real_))
rank_freq <- function(x) dplyr::case_when(x==8~0,
  x==1~1,
  x==2~2,
  x==3~3,
  x==4~4,
  x==5~5,
  x==6~6,
  x==7~7,
  TRUE~NA_real_)
lab_freq <- function(x) dplyr::case_when(x==8~"从不参加",
  x==1~"平均每月不足1次",
  x==2~"平均每月1次以上但每周不足1次",
  x==3~"每周1-2次",
  x==4~"每周3-4次",
  x==5~"每周5次及以上",
  x==6~"每天1次",
  x==7~"每天2次及以上",
  TRUE~NA_character_)
wording <- function(x) ifelse(is.na(x),NA_real_,as.numeric(x==1))
freq_weekly_factor <- function(x) factor(x,
  levels=3:7,
  labels=c("每周1-2次","每周3-4次","每周5次及以上","每天1次","每天2次及以上"))
health_factor <- function(x) factor(x, levels=1:5, labels=c("非常健康","很健康","比较健康","一般","不健康"))
employ_factor <- function(x) factor(x, levels=c(1,0,3), labels=c("有工作","失业","退出劳动力市场"))
pval <- function(x) ifelse(is.na(x),"",ifelse(x<.001,"<0.001",sprintf("%.3f",x)))
ci <- function(e,l,u) sprintf("%.3f (%.3f-%.3f)",e,l,u)
zref <- function(x,r) (x-mean(r,na.rm=TRUE))/sd(r,na.rm=TRUE)
wcsv <- function(x,n) readr::write_excel_csv(x,file.path(OUT_DIR,paste0(n,".csv")),na="")
p20 <- read_sel(FILES["person20"],
  c("pid",
    "fid20",
    "age",
    "gender",
    "urban20",
    "qc1",
    "school",
    "qp701n",
    "qp702n",
    "qp201",
    "employ",
    "cesd8",
    "psu",
    "subpopulation",
    "rswtps_natcs20n",
    SUPPORT)) |>
  clean(c("pid","fid20"))
p22 <- read_sel(FILES["person22"],
  c("pid","fid20","fid22","qc1","school","qp701n","qp702n","rswt_natpn1022n")) |>
  clean(c("pid","fid20","fid22"))
fam <- read_sel(FILES["famconf20"],
  c("pid","fid20","pid_a_f","pid_a_m","tb4_a20_f","tb4_a20_m","tb6_a20_f","tb6_a20_m")) |>
  clean(c("pid","fid20","pid_a_f","pid_a_m"))
econ <- read_sel(FILES["famecon20"], c("fid20","fincome1_per")) |>
  clean("fid20")
if (anyDuplicated(p20$pid)|anyDuplicated(p22$pid)|anyDuplicated(fam[c("pid",
  "fid20")])|anyDuplicated(econ$fid20)) stop("连接键存在重复")
sm <- as.matrix(p20[SUPPORT])
p20$support_n <- rowSums(!is.na(sm))
p20$support_mean <- ifelse(p20$support_n>=7,rowMeans(sm,na.rm=TRUE),NA_real_)
p20$support_mean8 <- ifelse(p20$support_n==8,rowMeans(sm,na.rm=TRUE),NA_real_)
child20 <- p20 |>
  filter(age>=10,age<=17,!is.na(weekly(qp701n))) |>
  transmute(pid,
    fid20,
    age20=age,
    male=as.numeric(gender==1),
    urban=urban20,
    school20=school,
    wording20=wording(school),
    freq20=qp701n,
    minutes20=qp702n,
    freq20_rank=rank_freq(qp701n),
    freq20_label=lab_freq(qp701n),
    freq20_factor=freq_weekly_factor(qp701n),
    y20_weekly=weekly(qp701n),
    y20_high=high(qp701n),
    y20_high30=high30(qp701n,qp702n),
    child_health20=health_factor(qp201),
    cesd8_20=cesd8,
    psu,
    subpopulation,
    rswtps_natcs20n,
    support_n,
    support_mean,
    support_mean8)
child22 <- p22 |>
  transmute(pid,
    fid20,
    fid22,
    school22=school,
    wording22=wording(school),
    freq22=qp701n,
    minutes22=qp702n,
    freq22_rank=rank_freq(qp701n),
    freq22_label=lab_freq(qp701n),
    y22_weekly=weekly(qp701n),
    y22_high=high(qp701n),
    y22_high30=high30(qp701n,qp702n),
    rswt_natpn1022n)
parent20 <- p20 |>
  transmute(parent_pid=pid,
    p_weekly20=weekly(qp701n),
    p_high20=high(qp701n),
    p_high30_20=high30(qp701n,qp702n),
    p_age20=age,
    p_health20=health_factor(qp201),
    p_employ20=employ_factor(employ))
parent22 <- p22 |>
  transmute(parent_pid=pid,p_weekly22=weekly(qp701n),p_high22=high(qp701n),p_high30_22=high30(qp701n,qp702n))
parents <- full_join(parent20,parent22,by="parent_pid")
father <- parents |>
  rename(pid_a_f=parent_pid,
    father_weekly20=p_weekly20,
    father_high20=p_high20,
    father_high30_20=p_high30_20,
    father_age20=p_age20,
    father_health20=p_health20,
    father_employ20=p_employ20,
    father_weekly22=p_weekly22,
    father_high22=p_high22,
    father_high30_22=p_high30_22)
mother <- parents |>
  rename(pid_a_m=parent_pid,
    mother_weekly20=p_weekly20,
    mother_high20=p_high20,
    mother_high30_20=p_high30_20,
    mother_age20=p_age20,
    mother_health20=p_health20,
    mother_employ20=p_employ20,
    mother_weekly22=p_weekly22,
    mother_high22=p_high22,
    mother_high30_22=p_high30_22)
dat <- child20 |>
  left_join(child22,by=c("pid","fid20")) |>
  left_join(fam,by=c("pid","fid20")) |>
  left_join(econ,by="fid20") |>
  left_join(father,by="pid_a_f") |>
  left_join(mother,by="pid_a_m")
qinc <- quantile(dat$fincome1_per,c(.01,.99),na.rm=TRUE)
dat <- dat |>
  mutate(
  income=asinh(pmin(pmax(fincome1_per,qinc[1]),qinc[2])/10000),
  parent_college=case_when(tb4_a20_f>=5|tb4_a20_m>=5~1,!is.na(tb4_a20_f)&!is.na(tb4_a20_m)&tb4_a20_f<5&tb4_a20_m<5~0,TRUE~NA_real_),
  keep_weekly=ifelse(y20_weekly==1 & !is.na(y22_weekly),y22_weekly,NA_real_),
  keep_high=ifelse(y20_high==1 & !is.na(y22_high),y22_high,NA_real_),
  keep_high30=ifelse(y20_high30==1 & !is.na(y22_high30),y22_high30,NA_real_),
  no_decline=ifelse(y20_weekly==1 & !is.na(freq20_rank)&!is.na(freq22_rank),as.numeric(freq22_rank>=freq20_rank),NA_real_),
  father_cont=ifelse(!is.na(father_weekly20)&!is.na(father_weekly22),as.numeric(father_weekly20==1&father_weekly22==1),NA_real_),
  mother_cont=ifelse(!is.na(mother_weekly20)&!is.na(mother_weekly22),as.numeric(mother_weekly20==1&mother_weekly22==1),NA_real_),
  wording_same=ifelse(!is.na(wording20)&!is.na(wording22),as.numeric(wording20==wording22),NA_real_),
  both_no_pe=ifelse(!is.na(wording20)&!is.na(wording22),as.numeric(wording20==0&wording22==0),NA_real_),
  wording_pattern = factor(
    ifelse(
      is.na(wording20) | is.na(wording22),
      NA_character_,
      paste0(wording20, wording22)
    ),
    levels = c("00", "01", "10", "11"),
    labels = c(
      "两轮均未明确提示体育课",
      "仅2022年提示体育课",
      "仅2020年提示体育课",
      "两轮均提示体育课"
    )
  ),
  father_home=ifelse(is.na(tb6_a20_f),NA_real_,as.numeric(tb6_a20_f==1)),
    mother_home=ifelse(is.na(tb6_a20_m),NA_real_,as.numeric(tb6_a20_m==1)),
  both_parents_home=ifelse(is.na(father_home)|is.na(mother_home),NA_real_,as.numeric(father_home==1&mother_home==1)),
  age14_17=as.numeric(age20>=14),
  freq_change = case_when(
    y20_weekly != 1 |
      is.na(freq20_rank) |
      is.na(freq22_rank) ~ NA_character_,
    freq22_rank > freq20_rank ~ "提高",
    freq22_rank == freq20_rank ~ "不变",
    freq22_rank < freq20_rank &
      y22_weekly == 1 ~ "下降但仍每周至少1次",
    freq22_rank < freq20_rank &
      y22_weekly == 0 ~ "降至不足每周1次"
  ),
  parent_pattern=case_when(father_weekly20==0&mother_weekly20==0~"双亲均低参与",
    father_weekly20==1&mother_weekly20==0~"仅父亲每周参与",
    father_weekly20==0&mother_weekly20==1~"仅母亲每周参与",
    father_weekly20==1&mother_weekly20==1~"双亲均每周参与",
    TRUE~NA_character_)
)
BASE_REQ <- c("age20","male","urban","wording20","income","parent_college","cesd8_20","freq20_factor")
FULL_REQ <- c(BASE_REQ,"support_mean","wording22")
candidate <- dat |>
  filter(y20_weekly==1,!is.na(keep_weekly),!is.na(father_weekly20),!is.na(mother_weekly20))
n662 <- candidate |>
  filter(complete.cases(across(all_of(BASE_REQ))))
main0 <- candidate |>
  filter(complete.cases(across(all_of(FULL_REQ))))
main80 <- candidate |>
  filter(complete.cases(across(all_of(BASE_REQ))),!is.na(wording22),!is.na(support_mean8))
cont0 <- dat |>
  filter(y20_weekly==1,
    !is.na(keep_weekly),
    !is.na(father_cont),
    !is.na(mother_cont),
    complete.cases(across(all_of(FULL_REQ))))
REF <- main0
scale_ref <- function(d) d |>
  mutate(age_z=zref(age20,REF$age20),
    income_z=zref(income,REF$income),
    support_z=zref(support_mean,REF$support_mean),
    cesd_z=zref(cesd8_20,REF$cesd8_20),
    father_age_z=zref(father_age20,REF$father_age20),
    mother_age_z=zref(mother_age20,REF$mother_age20))
main <- scale_ref(main0)
main8 <- scale_ref(main80)
cont <- scale_ref(cont0)
dats <- scale_ref(dat)
EXT_VARS <- c("child_health20",
  "father_age_z",
  "mother_age_z",
  "father_health20",
  "mother_health20",
  "father_employ20",
  "mother_employ20")
ext <- main |>
  filter(complete.cases(across(all_of(EXT_VARS)))) |>
  droplevels()
transition <- dats |>
  filter(!is.na(y20_weekly),
    !is.na(y22_weekly),
    !is.na(father_weekly20),
    !is.na(mother_weekly20),
    complete.cases(across(all_of(c("age_z","male","urban","wording_pattern","income_z","parent_college","support_z","cesd_z"))))) |>
  mutate(father_y20=father_weekly20*y20_weekly,mother_y20=mother_weekly20*y20_weekly)
if (VERIFY_SAMPLE) {
  chk <- c(nrow(n662),
    nrow(main),
    n_distinct(main$fid20),
    sum(main$keep_weekly),
    nrow(main8),
    nrow(cont),
    n_distinct(cont$fid20))
  if (!identical(as.integer(chk),c(662L,657L,583L,505L,656L,560L,497L))) warning("样本核验值与原稿不一致：",
    paste(chk,collapse=","))
}
fit_cl <- function(d,y,x,type=c("logit","poisson"),weight=NULL,cluster="fid20") {
  type <- match.arg(type)
  need <- unique(c(y,x,weight,cluster))
  d <- droplevels(d[complete.cases(d[,need,drop=FALSE]),,drop=FALSE])
  x <- x[vapply(x,function(v) length(unique(d[[v]]))>1,logical(1))]
  w <- if (is.null(weight)) rep(1,nrow(d)) else d[[weight]]/mean(d[[weight]])
  f <- suppressWarnings(glm(reformulate(x,y),
    data=d,
    family=if(type=="logit") binomial("logit") else poisson("log"),
    weights=w,
    x=TRUE,
    model=TRUE))
  V <- sandwich::vcovCL(f,cluster=d[[cluster]],type="HC1")
  list(fit=f,V=V,data=d,n=nrow(d),clusters=n_distinct(d[[cluster]]),cluster=cluster,type=type,df=Inf)
}
lin <- function(o, L) {
  b <- coef(o$fit)
  keep <- !is.na(b)
  b <- b[keep]
  V <- o$V[keep, keep, drop = FALSE]
  if (!all(names(L) %in% names(b))) {
    stop("模型中缺少系数：", paste(setdiff(names(L), names(b)), collapse = ","))
  }
  z <- setNames(rep(0, length(b)), names(b))
  z[names(L)] <- L
  e <- sum(z * b)
  s <- sqrt(drop(t(z) %*% V %*% z))
  df <- if (is.null(o$df)) Inf else o$df
  crit <- if (is.finite(df)) qt(0.975, df) else qnorm(0.975)
  p <- if (is.finite(df)) 2 * pt(-abs(e / s), df) else 2 * pnorm(-abs(e / s))
  c(est = exp(e), lcl = exp(e - crit * s), ucl = exp(e + crit * s), p = p, beta = e, se = s)
}
term <- function(o,v) lin(o,setNames(1,v))
row_est <- function(label,o,v,name) {e<-term(o,v)
tibble(分析=label,
  模型=ifelse(o$type=="logit","Logistic","改良Poisson"),
  指标=ifelse(o$type=="logit","OR","RR"),
  N=o$n,
  聚类变量=o$cluster,
  聚类数=o$clusters,
  暴露=name,
  EST=e["est"],
  LCL=e["lcl"],
  UCL=e["ucl"],
  P=e["p"],
  `估计值(95%CI)`=ci(e["est"],e["lcl"],e["ucl"]),
  P值=pval(e["p"]))}
pair <- function(label,d,y,f,m,x,type="poisson",weight=NULL,cluster="fid20") {
  o <- fit_cl(d,y,c(f,m,x),type,weight,cluster)
  ef <- row_est(label,o,f,"父亲")
  em <- row_est(label,o,m,"母亲")
  ed <- lin(o,setNames(c(1,-1),c(f,m)))
  list(fit=o,
    rows=bind_rows(ef,em),
    diff=tibble(分析=label,
      模型=ifelse(type=="logit","Logistic","改良Poisson"),
      N=o$n,
      聚类数=o$clusters,
      父母系数比=ed["est"],
      P=ed["p"],
      `父母系数比(父/母)`=sprintf("%.3f",ed["est"]),
      P值=pval(ed["p"])))
}
single <- function(label,d,y,v,name,x=character(),type="poisson") {o<-fit_cl(d,y,c(v,x),type)
list(fit=o,rows=row_est(label,o,v,name))}
mm <- function(o,d) {X<-model.matrix(delete.response(terms(o$fit)),d,contrasts.arg=o$fit$contrasts)
X[,names(coef(o$fit)),drop=FALSE]}
std <- function(o,d) {X<-mm(o,d)
p<-plogis(drop(X%*%coef(o$fit)))
g<-colMeans(X*as.numeric(p*(1-p)))
s<-sqrt(drop(t(g)%*%o$V%*%g))
c(est=mean(p),lcl=max(0,mean(p)-1.96*s),ucl=min(1,mean(p)+1.96*s),se=s)}
std_diff <- function(o,d1,d0) {X1<-mm(o,d1)
X0<-mm(o,d0)
p1<-plogis(drop(X1%*%coef(o$fit)))
p0<-plogis(drop(X0%*%coef(o$fit)))
g<-colMeans(X1*as.numeric(p1*(1-p1)))-colMeans(X0*as.numeric(p0*(1-p0)))
e<-mean(p1)-mean(p0)
s<-sqrt(drop(t(g)%*%o$V%*%g))
c(est=e,lcl=e-1.96*s,ucl=e+1.96*s,p=2*pnorm(abs(e/s),lower.tail=FALSE))}
ame <- function(o,v,name) {d1<-o$data
d0<-o$data
d1[[v]]<-1
d0[[v]]<-0
a<-std(o,d1)
b<-std(o,d0)
r<-std_diff(o,d1,d0)
tibble(暴露=name,
  参与时预测概率=a["est"],
  未参与时预测概率=b["est"],
  概率差=r["est"],
  概率差LCL=r["lcl"],
  概率差UCL=r["ucl"],
  P=r["p"],
  `参与/未参与预测概率`=sprintf("%.1f%% / %.1f%%",100*a["est"],100*b["est"]),
  `标准化概率差百分点(95%CI)`=sprintf("%.1f (%.1f-%.1f)",100*r["est"],100*r["lcl"],100*r["ucl"]),
  P值=pval(r["p"]))}
BASIC_X <- c("age_z","male","urban","freq20_factor","wording_pattern")
FULL_X <- c(BASIC_X,"income_z","parent_college","support_z","cesd_z")
EXT_X <- c(FULL_X,EXT_VARS)
run_steps <- function(type) {
  a<-single("Model 1a：父亲单独",main,"keep_weekly","father_weekly20","父亲",type=type)
  b<-single("Model 1b：母亲单独",main,"keep_weekly","mother_weekly20","母亲",type=type)
  c<-pair("Model 2：父母共同",main,"keep_weekly","father_weekly20","mother_weekly20",character(),type)
  d<-pair("Model 3：基本调整",main,"keep_weekly","father_weekly20","mother_weekly20",BASIC_X,type)
  e<-pair("Model 4：完全调整",main,"keep_weekly","father_weekly20","mother_weekly20",FULL_X,type)
  list(rows=bind_rows(a$rows,b$rows,c$rows,d$rows,e$rows),full=e)
}
LOG <- run_steps("logit")
RR <- run_steps("poisson")
AME <- bind_rows(ame(LOG$full$fit,"father_weekly20","父亲"),ame(LOG$full$fit,"mother_weekly20","母亲"))
NDR <- pair("次要结局：频率等级未下降",main,"no_decline","father_weekly20","mother_weekly20",FULL_X,"poisson")
EXTR <- pair("扩展调整：父母年龄、健康、就业及青少年健康",ext,"keep_weekly","father_weekly20","mother_weekly20",EXT_X,"poisson")
main_int <- main |>
  mutate(father_mother=father_weekly20*mother_weekly20)
PLOG <- fit_cl(main_int,"keep_weekly",c("father_weekly20","mother_weekly20","father_mother",FULL_X),"logit")
PRR <- fit_cl(main_int,"keep_weekly",c("father_weekly20","mother_weekly20","father_mother",FULL_X),"poisson")
PATTERN <- bind_rows(lapply(list(c(0,0,"双亲均低参与"),c(1,0,"仅父亲每周参与"),c(0,1,"仅母亲每周参与"),c(1,1,"双亲均每周参与")),
  function(v){d<-PLOG$data
d$father_weekly20<-as.numeric(v[1])
d$mother_weekly20<-as.numeric(v[2])
d$father_mother<-d$father_weekly20*d$mother_weekly20
p<-std(PLOG,d)
tibble(父母模式=v[3],
  调整后预测概率=p["est"],
  LCL=p["lcl"],
  UCL=p["ucl"],
  `概率(95%CI)`=sprintf("%.1f%% (%.1f%%-%.1f%%)",100*p["est"],100*p["lcl"],100*p["ucl"]))}))
pint_row <- function(o,m) {e<-term(o,"father_mother")
tibble(模型=m,
  指标="父亲×母亲",
  EST=e["est"],
  LCL=e["lcl"],
  UCL=e["ucl"],
  P=e["p"],
  `exp(β)(95%CI)`=ci(e["est"],e["lcl"],e["ucl"]),
  P值=pval(e["p"]))}
PINT <- bind_rows(pint_row(PLOG,"Logistic"),pint_row(PRR,"改良Poisson"))
CONT_L <- pair("父母两波均每周参与",cont,"keep_weekly","father_cont","mother_cont",FULL_X,"logit")
CONT_R <- pair("父母两波均每周参与",cont,"keep_weekly","father_cont","mother_cont",FULL_X,"poisson")
TRANS_COUNT <- transition |>
  count(y20_weekly,y22_weekly,name="N") |>
  mutate(状态=case_when(y20_weekly==0&y22_weekly==0~"持续不足每周",
    y20_weekly==0&y22_weekly==1~"开始每周参与",
    y20_weekly==1&y22_weekly==0~"退出每周参与",
    y20_weekly==1&y22_weekly==1~"保持每周参与")) |>
  select(状态,N)
eligible <- dats |>
  filter(y20_weekly==1,
    !is.na(father_weekly20),
    !is.na(mother_weekly20),
    complete.cases(across(all_of(c("age_z",
      "male",
      "urban",
      "wording20",
      "freq20_factor",
      "income_z",
      "parent_college",
      "support_z",
      "cesd_z"))))) |>
  mutate(selected=as.numeric(pid %in% main$pid)) |>
  droplevels()
IPWX <- c("father_weekly20",
  "mother_weekly20",
  "age_z",
  "age14_17",
  "male",
  "urban",
  "wording20",
  "freq20_factor",
  "income_z",
  "parent_college",
  "support_z",
  "cesd_z")
PS <- glm(reformulate(IPWX,"selected"),data=eligible,family=binomial())
eligible$ps <- pmin(pmax(predict(PS,type="response"),1e-6),1-1e-6)
sr <- mean(eligible$selected)
eligible$ipw_raw <- ifelse(eligible$selected==1,sr/eligible$ps,NA_real_)
q1 <- quantile(eligible$ipw_raw,c(.01,.99),na.rm=TRUE)
q5 <- quantile(eligible$ipw_raw,c(.05,.95),na.rm=TRUE)
eligible <- eligible |>
  mutate(ipw_p1p99=ifelse(selected==1,pmin(pmax(ipw_raw,q1[1]),q1[2]),NA_real_),
    ipw_p5p95=ifelse(selected==1,pmin(pmax(ipw_raw,q5[1]),q5[2]),NA_real_))
main_ipw <- main |>
  left_join(eligible |>
  filter(selected==1) |>
  select(pid,ipw_raw,ipw_p1p99,ipw_p5p95),by="pid")
ess <- function(w) sum(w)^2/sum(w^2)
IPW_DIAG <- tibble(指标=c("目标风险集N","主分析入选N","入选率","P1-P99下限","P1-P99上限","截尾后均值","截尾后标准差","截尾后ESS"),
  数值=c(nrow(eligible),sum(eligible$selected),sr,q1[1],q1[2],mean(main_ipw$ipw_p1p99),sd(main_ipw$ipw_p1p99),ess(main_ipw$ipw_p1p99)))
wm <- function(x, w) {
  ok <- is.finite(x) & is.finite(w) & w > 0
  x <- x[ok]
  w <- w[ok]

  if (!length(x) || sum(w) <= 0) {
    return(c(m = NA_real_, v = NA_real_))
  }

  w <- w / sum(w)
  m <- sum(w * x)

  c(
    m = m,
    v = sum(w * (x - m)^2)
  )
}

smd_safe <- function(mean_a, mean_b, var_a, var_b) {
  den <- sqrt((var_a + var_b) / 2)

  if (!is.finite(den)) {
    return(NA_real_)
  }

  if (den == 0) {
    return(ifelse(isTRUE(all.equal(mean_a, mean_b)), 0, NA_real_))
  }

  (mean_b - mean_a) / den
}
Xm <- model.matrix(delete.response(terms(PS)),eligible)
Xm <- Xm[,colnames(Xm)!="(Intercept)",drop=FALSE]
IPW_BAL <- bind_rows(
  lapply(seq_len(ncol(Xm)), function(j) {
    x <- Xm[, j]
    target <- wm(x, rep(1, length(x)))
    selected_unweighted <- wm(
      x,
      ifelse(eligible$selected == 1, 1, NA_real_)
    )
    selected_weighted <- wm(
      x,
      ifelse(
        eligible$selected == 1,
        eligible$ipw_p1p99,
        NA_real_
      )
    )

    tibble(
      变量 = colnames(Xm)[j],
      目标均值或比例 = target["m"],
      入选者未加权 = selected_unweighted["m"],
      入选者加权 = selected_weighted["m"],
      加权前SMD = smd_safe(
        target["m"],
        selected_unweighted["m"],
        target["v"],
        selected_unweighted["v"]
      ),
      加权后SMD = smd_safe(
        target["m"],
        selected_weighted["m"],
        target["v"],
        selected_weighted["v"]
      )
    )
  })
) |>
  mutate(
    加权前绝对SMD = abs(加权前SMD),
    加权后绝对SMD = abs(加权后SMD)
  )

if (!any(is.finite(IPW_BAL$加权后SMD))) {
  stop("IOPW平衡诊断计算失败：加权后SMD全部缺失")
}

IPW_DIAG <- bind_rows(
  IPW_DIAG,
  tibble(
    指标 = c("最大加权前绝对SMD", "最大加权后绝对SMD"),
    数值 = c(
      max(IPW_BAL$加权前绝对SMD, na.rm = TRUE),
      max(IPW_BAL$加权后绝对SMD, na.rm = TRUE)
    )
  )
)
sens <- function(label,
  d,
  x=FULL_X,
  w=NULL,
  cl="fid20") pair(label,
  d,
  "keep_weekly",
  "father_weekly20",
  "mother_weekly20",
  x,
  "poisson",
  w,
  cl)$rows
SENS <- bind_rows(
  sens("主模型",main),sens("两轮题干状态一致",main |>
    filter(wording_same==1)),sens("两轮均未明确提示体育课",main |>
    filter(both_no_pe==1)),sens("基线年龄10-15岁",main |>
    filter(age20<=15)),sens("基线父母均同住",main |>
    filter(both_parents_home==1)),
      sens("互动支持8题完整",main8),
      EXTR$rows,
      sens("IOPW P1-P99截尾",main_ipw,w="ipw_p1p99"),
      sens("IOPW未截尾",main_ipw,w="ipw_raw"),
      sens("IOPW P5-P95截尾",main_ipw,w="ipw_p5p95"),
      sens("PSU聚类",main,cl="psu")
)
survey_analysis <- dats |>
  select(pid, keep_weekly, father_weekly20, mother_weekly20, all_of(FULL_X))
survey_base <- p20 |>
  select(pid, psu, subpopulation) |>
  left_join(p22 |>
    select(pid, rswt_natpn1022n), by = "pid") |>
  left_join(survey_analysis, by = "pid") |>
  mutate(
    main_flag = pid %in% main$pid,
    subpopulation = factor(subpopulation)
  ) |>
  filter(
    !is.na(psu),
    !is.na(subpopulation),
    is.finite(rswt_natpn1022n),
    rswt_natpn1022n > 0
  )
des_all <- survey::svydesign(
  ids = ~psu,
  strata = ~subpopulation,
  weights = ~rswt_natpn1022n,
  data = survey_base,
  nest = TRUE
)
des_main <- subset(des_all, main_flag)
nested_psu <- function(d) {
  nrow(dplyr::distinct(d, subpopulation, psu))
}
npsu_all <- nested_psu(survey_base)
npsu_main <- nested_psu(filter(survey_base, main_flag))
svy_pair <- function(type = c("logit", "poisson")) {
  type <- match.arg(type)
  fit <- survey::svyglm(
    reformulate(c("father_weekly20", "mother_weekly20", FULL_X), "keep_weekly"),
    design = des_main,
    family = if (type == "logit") quasibinomial("logit") else quasipoisson("log")
  )
  o <- list(
    fit = fit,
    V = vcov(fit),
    n = length(fitted(fit)),
    clusters = npsu_main,
    cluster = "PSU+subpopulation分层",
    type = type,
    df = fit$df.residual
  )
  rows <- bind_rows(
    row_est("官方纵向权重复杂抽样domain分析", o, "father_weekly20", "父亲"),
    row_est("官方纵向权重复杂抽样domain分析", o, "mother_weekly20", "母亲")
  )
  diff <- lin(o, c(father_weekly20 = 1, mother_weekly20 = -1))
  contrast <- tibble(
    分析 = "官方纵向权重复杂抽样domain分析",
    模型 = ifelse(type == "logit", "Logistic", "改良Poisson"),
    N = o$n,
    聚类变量 = o$cluster,
    聚类数 = o$clusters,
    暴露 = "父亲/母亲",
    EST = diff["est"],
    LCL = diff["lcl"],
    UCL = diff["ucl"],
    P = diff["p"],
    `估计值(95%CI)` = ci(diff["est"], diff["lcl"], diff["ucl"]),
    P值 = pval(diff["p"])
  )
  list(fit = o, rows = rows, contrast = contrast)
}
SVY_RR <- svy_pair("poisson")
SVY_ROWS <- SVY_RR$rows
SENS <- bind_rows(SENS, SVY_ROWS)
SVY_RESULTS <- bind_rows(SVY_ROWS, SVY_RR$contrast)
SVY_COVER <- tibble(
  指标 = c(
    "正纵向权重宽框架N",
    "宽框架嵌套PSU数",
    "宽框架分层数",
    "主分析样本N",
    "主分析中官方权重有效N",
    "domain分析N",
    "domain嵌套PSU数",
    "domain分层数",
    "原始设计自由度",
    "模型残差分母自由度",
    "解释边界"
  ),
  数值 = c(
    nrow(survey_base),
    npsu_all,
    n_distinct(survey_base$subpopulation),
    nrow(main),
    sum(is.finite(main$rswt_natpn1022n) & main$rswt_natpn1022n > 0),
    SVY_RR$fit$n,
    npsu_main,
    n_distinct(survey_base$subpopulation[survey_base$main_flag]),
    survey::degf(des_main),
    SVY_RR$fit$df,
    "仅作复杂抽样敏感性分析，不恢复研究特定筛选后的全国代表性"
  )
)
strict_pair <- function(label,d,y,f,m,type) pair(label,d,y,f,m,FULL_X,type)$rows
A <- main |>
  filter(y20_high==1) |>
  mutate(yy=y22_high,ff=father_weekly20,mm=mother_weekly20)
B <- main |>
  mutate(yy=keep_weekly,ff=father_high20,mm=mother_high20)
C <- main |>
  filter(y20_high==1) |>
  mutate(yy=y22_high,ff=father_high20,mm=mother_high20)
D <- main |>
  filter(y20_high30==1) |>
  mutate(yy=y22_high30,ff=father_high30_20,mm=mother_high30_20)
A2 <- A |>
  filter(wording_same==1)
STRICT <- bind_rows(lapply("poisson",
  function(t) bind_rows(strict_pair("A：父母每周参与→青少年保持每周至少3次",A,"yy","ff","mm",t),
    strict_pair("B：父母每周至少3次→青少年保持每周至少1次",B,"yy","ff","mm",t),
    strict_pair("C：亲子均以每周至少3次定义",C,"yy","ff","mm",t),
    strict_pair("D：亲子均每周至少3次且每次至少30分钟",D,"yy","ff","mm",t),
    strict_pair("A2：方案A且两轮题干一致",A2,"yy","ff","mm",t))))
word_int <- main |>
  mutate(father_x_bothno=father_weekly20*both_no_pe,mother_x_bothno=mother_weekly20*both_no_pe)
WI <- fit_cl(word_int,
  "keep_weekly",
  c("father_weekly20","mother_weekly20","both_no_pe","father_x_bothno","mother_x_bothno",setdiff(FULL_X,"wording_pattern")),
  "poisson")
WORD_INT <- bind_rows(row_est("题干口径交互",WI,"father_x_bothno","父亲×两轮均未明确提示体育课"),
  row_est("题干口径交互",WI,"mother_x_bothno","母亲×两轮均未明确提示体育课"))
mod_test <- function(v,label,type) {d<-main
iv<-paste0("father_x_",v)
d[[iv]]<-d$father_weekly20*d[[v]]
o<-fit_cl(d,"keep_weekly",c("father_weekly20","mother_weekly20",v,iv,setdiff(FULL_X,v)),type)
e<-term(o,iv)
tibble(模型=ifelse(type=="logit","Logistic","改良Poisson"),
  修饰变量=label,
  EST=e["est"],
  LCL=e["lcl"],
  UCL=e["ucl"],
  P=e["p"])}
MOD <- bind_rows(lapply(c("logit","poisson"),
  function(t) bind_rows(mod_test("male","性别",t),mod_test("urban","城乡",t),mod_test("age14_17","年龄组",t)))) |>
  group_by(模型) |>
  mutate(Holm_P=p.adjust(P,"holm")) |>
  ungroup() |>
  mutate(`交互项exp(β)(95%CI)`=ci(EST,LCL,UCL),P值=pval(P),Holm_P值=pval(Holm_P))
FLOW <- tibble(步骤=c("2020年10-17岁且体育频率有效","基线每周至少1次","2022年体育结局有效","父亲基线体育信息有效","双亲基线体育信息有效","基线协变量完整","主分析样本"),
  N=c(nrow(child20),
    sum(dat$y20_weekly==1,na.rm=TRUE),
    sum(dat$y20_weekly==1&!is.na(dat$keep_weekly),na.rm=TRUE),
    sum(dat$y20_weekly==1&!is.na(dat$keep_weekly)&!is.na(dat$father_weekly20),na.rm=TRUE),
    nrow(candidate),
    nrow(n662),
    nrow(main))) |>
  mutate(上一阶段N=lag(N),排除N=上一阶段N-N)
WORDING <- main |>
  count(wording_pattern,name="N") |>
  left_join(main |>
  group_by(wording_pattern) |>
  summarise(保持人数=sum(keep_weekly),保持率=mean(keep_weekly),.groups="drop"),by="wording_pattern")
FREQ_TRANS <- main |>
  count(freq20_label,freq22_label,name="N")
FREQ_CHANGE <- main |>
  count(freq_change,name="N") |>
  mutate(比例=N/sum(N))
HIDDEN <- tibble(指标=c("保持者人数","保持者中频率下降","保持者中下降至少2级","基线每周至少3次后降至每周1-2次","基线每周5次及以上后降至每周1-2次"),
  N=c(sum(main$keep_weekly==1),
    sum(main$keep_weekly==1&main$freq22_rank<main$freq20_rank),
    sum(main$keep_weekly==1&main$freq20_rank-main$freq22_rank>=2),
    sum(main$freq20_rank>=4&main$freq22==3),
    sum(main$freq20_rank>=5&main$freq22==3)))
desc_cont <- function(v,
  lab) tibble(变量=lab,
  总体=sprintf("%.2f (%.2f)",mean(main[[v]]),sd(main[[v]])),
  保持=sprintf("%.2f (%.2f)",mean(main[[v]][main$keep_weekly==1]),sd(main[[v]][main$keep_weekly==1])),
  未保持=sprintf("%.2f (%.2f)",mean(main[[v]][main$keep_weekly==0]),sd(main[[v]][main$keep_weekly==0])))
desc_bin <- function(v,lab) {f<-function(x){n<-sum(x==1,na.rm=TRUE)
sprintf("%d (%.1f%%)",n,100*n/sum(!is.na(x)))}
tibble(变量=lab,总体=f(main[[v]]),保持=f(main[[v]][main$keep_weekly==1]),未保持=f(main[[v]][main$keep_weekly==0]))}
DESC <- bind_rows(desc_cont("age20","年龄/岁"),
  desc_cont("support_mean","家庭互动支持"),
  desc_cont("cesd8_20","CESD8"),
  desc_bin("male","男性"),
  desc_bin("urban","城镇"),
  desc_bin("parent_college","父母至少一方大专及以上"),
  desc_bin("wording20","2020题干提示体育课"),
  desc_bin("wording22","2022题干提示体育课"),
  desc_bin("y20_high","基线每周至少3次"),
  desc_bin("father_weekly20","父亲基线每周参与"),
  desc_bin("mother_weekly20","母亲基线每周参与"))
PARENT_PATTERN_RAW <- main |>
  group_by(parent_pattern) |>
  summarise(N=n(),保持率=mean(keep_weekly),.groups="drop")
stage_mom <- function(x) {
  c(m = mean(x, na.rm = TRUE), v = var(x, na.rm = TRUE))
}
stage_smd_one <- function(d, selected, variable, label) {
  ok <- !is.na(selected) & !is.na(d[[variable]])
  a <- ok & selected == 0
  b <- ok & selected == 1
  ma <- stage_mom(d[[variable]][a])
  mb <- stage_mom(d[[variable]][b])
  den <- sqrt((ma["v"] + mb["v"]) / 2)
  smd <- ifelse(den > 0, (mb["m"] - ma["m"]) / den, NA_real_)
  tibble(
    阶段 = label,
    变量 = variable,
    未入选有效N = sum(a),
    入选有效N = sum(b),
    未入选均值或比例 = ma["m"],
    入选均值或比例 = mb["m"],
    SMD = smd,
    绝对SMD = abs(smd)
  )
}
stage_vars <- c(
  "age_z", "male", "urban", "wording20", "y20_high",
  "income_z", "parent_college", "cesd_z", "support_z"
)
stage_dat <- dats
stage1 <- filter(stage_dat, y20_weekly == 1)
sel1 <- as.numeric(!is.na(stage1$keep_weekly))
stage2 <- filter(stage1, !is.na(keep_weekly))
sel2 <- as.numeric(!is.na(stage2$father_weekly20) & !is.na(stage2$mother_weekly20))
stage3 <- filter(stage2, !is.na(father_weekly20), !is.na(mother_weekly20))
sel3 <- as.numeric(stage3$pid %in% main$pid)
STAGE_SMD <- bind_rows(
  lapply(stage_vars, function(v) stage_smd_one(stage1, sel1, v, "基线每周参与者：2022结局可观测 vs 不可观测")),
  lapply(stage_vars, function(v) stage_smd_one(stage2, sel2, v, "2022结局可观测者：双亲暴露可观测 vs 不可观测")),
  lapply(stage_vars, function(v) stage_smd_one(stage3, sel3, v, "双亲暴露可观测者：进入主分析 vs 未进入"))
)
TABS <- list(
  T01_flow=FLOW, T02_desc=DESC, T03_wording=WORDING,
  T04_freq_transition=FREQ_TRANS, T05_freq_change=FREQ_CHANGE,
  T06_hidden_decline=HIDDEN, T07_main_OR=LOG$rows, T08_main_RR=RR$rows,
  T09_main_parent_diff=RR$full$diff, T11_AME=AME,
  T12_secondary=NDR$rows, T14_secondary_diff=NDR$diff,
  T17_parent_pattern_raw=PARENT_PATTERN_RAW, T18_parent_pattern_adj=PATTERN,
  T19_parent_interaction=PINT, T20_parent_copresence=bind_rows(CONT_L$rows,CONT_R$rows),
  T21_transition_count=TRANS_COUNT, T23_sensitivity=SENS,
  T24_official_survey=SVY_RESULTS, T24b_official_coverage=SVY_COVER,
  T25_IPW_diag=IPW_DIAG, T26_IPW_balance=IPW_BAL,
  T26b_stage_SMD=STAGE_SMD, T27_strict=STRICT,
  T28_wording_interaction=WORD_INT, T29_effect_modification=MOD)
for (n in names(TABS)) wcsv(TABS[[n]], n)

figure_dir <- file.path(OUT_DIR, "figures")
dir.create(figure_dir, showWarnings=FALSE)
write.csv(data.frame(
  stage=c("eligible_2020","weekly_baseline","valid_followup","both_parents",
          "primary","households","weekly_followup","below_weekly_followup",
          "same_or_higher","lower_frequency"),
  n=c(FLOW$N[c(1,2,3,5,7)],n_distinct(main$fid20),sum(main$keep_weekly),
      sum(main$keep_weekly==0),sum(main$no_decline),HIDDEN$N[2])),
  file.path(figure_dir,"Figure1_data.csv"),row.names=FALSE)
write.csv(data.frame(parent=c("Father","Mother"),n=nrow(main),
  below_weekly=AME[["未参与时预测概率"]],at_least_weekly=AME[["参与时预测概率"]],
  difference=AME[["概率差"]],lower_ci=AME[["概率差LCL"]],upper_ci=AME[["概率差UCL"]]),
  file.path(figure_dir,"Figure2_data.csv"),row.names=FALSE)
figure3_map <- setNames(c("primary","same_prompt","no_prompt","inclusion_weighted","survey_weighted"),
  c("主模型","两轮题干状态一致","两轮均未明确提示体育课","IOPW P1-P99截尾","官方纵向权重复杂抽样domain分析"))
figure3 <- SENS[SENS$分析 %in% names(figure3_map),]
write.csv(data.frame(analysis=unname(figure3_map[figure3$分析]),
  parent=ifelse(figure3$暴露=="父亲","Father","Mother"),n=figure3$N,
  aRR=figure3$EST,lower_ci=figure3$LCL,upper_ci=figure3$UCL),
  file.path(figure_dir,"Figure3_data.csv"),row.names=FALSE)
