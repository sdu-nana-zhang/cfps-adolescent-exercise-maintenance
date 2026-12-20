p18=read_sel(file.path(DATA_DIR,"cfps2018person_202012.dta"),c("pid","age","school","qp701")) |> clean("pid")
stopifnot(!anyDuplicated(p18$pid))
hist18=function(id){
 x=p18$qp701[match(id,p18$pid)]
 ifelse(x %in% 0:50,as.numeric(x>=1),NA_real_)
}
augment=function(d){
 idx=match(d$pid,p18$pid)
 d |> mutate(linked=!is.na(idx), age18=p18$age[idx], prior=hist18(pid),
  pe18=wording(p18$school[idx]),fp=hist18(pid_a_f),mp=hist18(pid_a_m),
  childOK=!is.na(prior),parentsOK=!is.na(fp)&!is.na(mp),
  allOK=childOK & parentsOK, complete18=allOK & !is.na(pe18))
}
d=augment(main)
evaluate=function(df,label,extra=character()){
 m=fit_cl(df,"keep_weekly",c("father_weekly20","mother_weekly20",FULL_X,extra),"poisson")
 stopifnot(m$fit$converged)
 estimates <- rbind(father=term(m,"father_weekly20"),mother=term(m,"mother_weekly20"),
                    contrast=lin(m,c(father_weekly20=1,mother_weekly20=-1)))
 data.frame(model=label,n=m$n,households=m$clusters,term=rownames(estimates),
            estimate=estimates[,"est"],lower=estimates[,"lcl"],
            upper=estimates[,"ucl"],p=estimates[,"p"],row.names=NULL)
}
sub1=filter(d,childOK,!is.na(pe18))
sub2=filter(d,complete18)
history_results <- bind_rows(
 evaluate(d,"primary"),
 evaluate(sub1,"child subset"),
 evaluate(sub1,"child history",c("prior","pe18")),
 evaluate(sub2,"trio subset"),
 evaluate(sub2,"trio history",c("prior","pe18","fp","mp")),
 evaluate(filter(d,parentsOK),"parent subset"),
 evaluate(filter(d,parentsOK),"parent history",c("fp","mp")))
write.csv(history_results,file.path(OUT_DIR,"CFPS_history.csv"),row.names=FALSE)
