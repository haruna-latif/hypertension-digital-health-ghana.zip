# Analysis of the healthcare-worker digital health survey (R)
set.seed(2026)
d <- read.csv("data/survey.csv", check.names = FALSE, stringsAsFactors = FALSE, fileEncoding = "UTF-8")
names(d) <- c("ts","consent","age","gender","edu","title","exp","loc","aware","train","dxhtn",
              "use_now","tools","util","how","encour","barriers","value","strat","role")
cat("Rows in file:", nrow(d), "| consented:", sum(d$consent=="Yes"), "| declined:", sum(d$consent=="No"), "\n")
d <- d[d$consent == "Yes", ]          # participants who consented
n_consent <- nrow(d)
dup <- duplicated(d[, -1])            # identical answers on every item (timestamp ignored); first copy kept
cat("Consented rows:", n_consent, "| exact duplicate rows removed:", sum(dup), "\n")
print(d$ts[dup | duplicated(d[, -1], fromLast = TRUE)])
d <- d[!dup, ]                        # all consented, non-duplicate responses
cat("Consented, non-duplicate responses:", nrow(d), "\n")
# Responses received from 28 July 2025 onward (the last week of data collection) were almost uniform and are
# analysed separately (post hoc sensitivity analysis, bottom of this script); the main analysis uses the earlier responses.
d$late <- as.Date(sub(" GMT.*","",d$ts), format="%Y/%m/%d") >= as.Date("2025-07-28")
dfull <- d
d <- d[!d$late, ]                     # main analysis sample
n <- nrow(d)
cat("Main analysis sample (earlier responses) n =", n, "| last-week responses set aside:", nrow(dfull)-n, "\n")
dt <- as.Date(substr(d$ts,1,10), "%Y/%m/%d"); cat("Collection:", format(min(dt)), "to", format(max(dt)), "\n")
pct <- function(x) sprintf("%.1f", 100*x/n)
lik <- function(x){x<-tolower(trimws(x)); ifelse(x=="strongly disagree",1,ifelse(x=="disagree",2,ifelse(x=="agree",3,4)))}
d$u <- lik(d$util); d$e <- lik(d$encour); d$v <- lik(d$value)

# ---- Table 1
clean <- function(x) gsub("`","'",gsub("\\s+"," ",gsub("\\\\342\\\\200\\\\223","-",x)))
d$age <- gsub("\u2013","-",d$age)
t1 <- function(v, lev, lab) data.frame(Characteristic=lab, N=sapply(lev,function(l)sum(v==l)), Pct=sapply(lev,function(l)pct(sum(v==l))), stringsAsFactors=FALSE)
print(unique(d$age)); print(unique(d$edu)); print(unique(d$exp))
t1all <- rbind(
 cbind(Group="Gender", t1(d$gender,c("Male","Female"),c("Male","Female"))),
 cbind(Group="Age group", t1(d$age,sort(unique(d$age)),sort(unique(d$age)))),
 cbind(Group="Education", t1(d$edu,sort(unique(d$edu)),sort(unique(d$edu)))),
 cbind(Group="Professional title", t1(d$title,sort(unique(d$title)),sort(unique(d$title)))),
 cbind(Group="Experience", t1(d$exp,sort(unique(d$exp)),sort(unique(d$exp)))),
 cbind(Group="Location", t1(d$loc,c("Rural","Urban"),c("Rural","Urban"))))
write.csv(t1all,"tables/table1_characteristics.csv",row.names=FALSE); print(t1all)

# ---- Table 2
t2 <- data.frame(Variable=c("Awareness","Formal training","Current use"),
  Yes=c(sum(d$aware=="Yes"),sum(d$train=="Yes"),sum(d$use_now=="Yes")))
t2$Yes_pct<-sapply(t2$Yes,pct); t2$No<-n-t2$Yes; t2$No_pct<-sapply(t2$No,pct)
write.csv(t2,"tables/table2_awareness_training_use.csv",row.names=FALSE); print(t2)

# ---- Likert items
lk <- function(x) { cats<-c("Strongly Disagree","Disagree","Agree","Strongly Agree"); x<-tolower(trimws(x))
  sapply(tolower(cats),function(c)sum(x==c)) }
likt <- rbind(util=lk(d$util), encour=lk(d$encour), value=lk(d$value)); colnames(likt)<-c("SD","D","A","SA")
print(likt)
desc <- function(x) c(mean=round(mean(x),2), sd=round(sd(x),2))
print(rbind(util=desc(d$u),encour=desc(d$e),value=desc(d$v)))
cat("agree util",sum(d$u>=3), pct(sum(d$u>=3)),"| disagree",sum(d$u<=2),pct(sum(d$u<=2)),"\n")
cat("agree enc",sum(d$e>=3), pct(sum(d$e>=3)),"| disagree",sum(d$e<=2),pct(sum(d$e<=2)),"\n")
cat("agree value",sum(d$v>=3), pct(sum(d$v>=3)),"| disagree",sum(d$v<=2),pct(sum(d$v<=2)),"\n")

# ---- Correlations
pe <- cor.test(d$u,d$e,method="pearson")
sp <- suppressWarnings(cor.test(d$u,d$e,method="spearman",exact=FALSE))
bs <- replicate(5000,{i<-sample(n,replace=TRUE);suppressWarnings(cor(d$u[i],d$e[i],method="spearman"))})
cat(sprintf("Pearson r=%.3f p=%.2g | Spearman rho=%.3f p=%.2g, bootstrap 95%% CI %.3f to %.3f\n",pe$estimate,pe$p.value,sp$estimate,sp$p.value,quantile(bs,.025),quantile(bs,.975)))
print(table(d$u,d$e))

# ---- Barriers, strategies
bar <- c("Lack of training"="Lack of training","Cost of digital tools"="Cost of digital","Poor internet access"="Poor internet",
         "Lack of facility support"="facility support","Data privacy concerns"="Data privacy","Resistance from patients"="Resistance from patients")
rows<-list()
for(k in names(bar)){x<-grepl(bar[k],d$barriers,fixed=TRUE); r<-x[d$loc=="Rural"]; u<-x[d$loc=="Urban"]
  m<-matrix(c(sum(r),sum(!r),sum(u),sum(!u)),2,byrow=TRUE); ch<-chisq.test(m)
  rows[[k]]<-data.frame(Barrier=k,N=sum(x),Pct=pct(sum(x)),Rural=sprintf("%d/%d (%.1f%%)",sum(r),length(r),100*mean(r)),
     Urban=sprintf("%d/%d (%.1f%%)",sum(u),length(u),100*mean(u)),chi2=round(unname(ch$statistic),2),df=1,p=signif(ch$p.value,3),min_expected=round(min(ch$expected),1),stringsAsFactors=FALSE)}
bt<-do.call(rbind,rows); rownames(bt)<-NULL; write.csv(bt,"tables/barriers_rural_urban.csv",row.names=FALSE); print(bt)
st<-c("Regular training programs"="Regular training","Patient education programs"="Patient education","Development of user-friendly apps"="user-friendly",
      "Increased funding for digital infrastructure"="Increased funding","Policies encouraging digital adoption"="Policies")
sdf<-data.frame(Strategy=names(st),N=sapply(st,function(k)sum(grepl(k,d$strat,fixed=TRUE))));sdf$Pct<-sapply(sdf$N,pct);rownames(sdf)<-NULL
write.csv(sdf,"tables/strategies.csv",row.names=FALSE); print(sdf)
cat("any digital tool owned (not None):",sum(!grepl("None",d$tools)),"\n")
cat("diagnosed hypertension:",sum(d$dxhtn=="Yes"),pct(sum(d$dxhtn=="Yes")),"\n")
cat("util agree but not current use:", sum(d$u>=3 & d$use_now=="No"), " | current use but util disagree:",sum(d$u<=2 & d$use_now=="Yes"),"\n")
cat("age<40:",sum(d$age %in% c("18-30 years","31-40 years")),pct(sum(d$age %in% c("18-30 years","31-40 years"))),"\n")
cat("bachelor or higher:",sum(grepl("Bachelor|Master",d$edu)),pct(sum(grepl("Bachelor|Master",d$edu))),"\n")
cat("rural:",sum(d$loc=="Rural"),pct(sum(d$loc=="Rural")),"\n")
cat("aware & trained:",sum(d$aware=="Yes"&d$train=="Yes"),"| trained & use:",sum(d$train=="Yes"&d$use_now=="Yes"),"\n")

# ---- Training and current use (chi-square, Yates correction for 2x2)
tu <- table(Trained=d$train, Using=d$use_now); print(tu)
ctu <- chisq.test(tu); print(ctu); print(round(ctu$expected,1))
cat(sprintf("Trained: %d/%d use (%.1f%%); not trained: %d/%d use (%.1f%%); chi2=%.2f, p=%s\n",
  tu["Yes","Yes"],sum(tu["Yes",]),100*tu["Yes","Yes"]/sum(tu["Yes",]),tu["No","Yes"],sum(tu["No",]),100*tu["No","Yes"]/sum(tu["No",]),ctu$statistic,format.pval(ctu$p.value,digits=3)))
cat(sprintf("Phi (from the uncorrected chi-square) = %.2f\n", sqrt(unname(chisq.test(tu,correct=FALSE)$statistic)/sum(tu))))
write.csv(data.frame(group=ifelse(rownames(tu)=="Yes","Trained","Not trained"),n=rowSums(tu),using=tu[,"Yes"],pct=round(100*tu[,"Yes"]/rowSums(tu),1),chi2=round(unname(ctu$statistic),2),p=signif(ctu$p.value,3)),"tables/training_by_use.csv",row.names=FALSE)
cat("Likert descriptives computed for the three Likert items only\n")

# ---- Figures (base R, Times-compatible font)
fnt <- "Liberation Serif"
cols <- c("#1F3A5F","#4A78A8","#9DBAD5","#D6E2EE")
png("figures/Figure2_utilization_encouragement.png",width=2400,height=1250,res=300,type="cairo",family=fnt)
par(mar=c(4.2,13,3.2,1),mgp=c(2.3,.7,0))
mat<-rbind(likt["encour",],likt["util",]); mp<-100*mat/n
bp<-barplot(t(mp),horiz=TRUE,col=c("#9C2B2B","#D98B8B","#8DB3D6","#2F5D8C"),names.arg=c("Facility encourages\nme to use digital\ntools on patients","I use digital tool data\nto tailor hypertension\ncare for patients"),las=1,xlim=c(0,100),xlab="Percentage of respondents (%)",border="white",cex.names=.9,cex.axis=.9,cex.lab=1)
cs<-t(apply(mp,1,cumsum))
for(i in 1:2)for(j in 1:4){x0<-ifelse(j==1,0,cs[i,j-1]);xm<-(x0+cs[i,j])/2;text(xm,bp[i],ifelse(mp[i,j]<8,sprintf("%d\n%.1f%%",mat[i,j],mp[i,j]),sprintf("%d\n(%.1f%%)",mat[i,j],mp[i,j])),col=c("white","black","black","white")[j],cex=ifelse(mp[i,j]<8,.6,.8))}
legend("top",inset=c(0,-.13),legend=c("Strongly disagree","Disagree","Agree","Strongly agree"),fill=c("#9C2B2B","#D98B8B","#8DB3D6","#2F5D8C"),horiz=TRUE,bty="n",cex=.8,xpd=NA)
dev.off()
hb <- function(vals,labs,xlab,xmax,fn,w=2400,h=1400,mar=c(4.2,14,1,3)){png(fn,width=w,height=h,res=300,type="cairo",family=fnt);par(mar=mar,mgp=c(2.3,.7,0))
  o<-order(vals);b<-barplot(vals[o]*100/n,horiz=TRUE,names.arg=labs[o],las=1,col="#2F5D8C",border=NA,xlim=c(0,xmax),xlab=xlab,cex.names=.9,cex.axis=.9)
  text(vals[o]*100/n,b,sprintf(" %d (%.1f%%)",vals[o],vals[o]*100/n),pos=4,cex=.85,xpd=NA);dev.off()}
hb(setNames(bt$N,bt$Barrier),bt$Barrier,"Percentage of respondents (%)",80,"figures/Figure3_barriers.png")
png("figures/Figure4_value_and_strategies.png",width=2400,height=2300,res=300,type="cairo",family=fnt)
layout(matrix(1:2,2),heights=c(1,1.15));par(mgp=c(2.3,.7,0))
par(mar=c(4,12,2.2,3));vv<-likt["value",c("SA","A","D","SD")];vl<-c("Strongly agree","Agree","Disagree","Strongly disagree")
b<-barplot(rev(vv)*100/n,horiz=TRUE,names.arg=rev(vl),las=1,col="#2F5D8C",border=NA,xlim=c(0,80),xlab="Percentage of respondents (%)",cex.names=.9,cex.axis=.9)
text(rev(vv)*100/n,b,sprintf(" %d (%.1f%%)",rev(vv),rev(vv)*100/n),pos=4,cex=.85,xpd=NA);mtext("(A)",3,.4,adj=0,cex=.85,font=2,at=grconvertX(.01,"ndc","user"))
par(mar=c(4,12,2.2,3));o<-order(sdf$N);b<-barplot(sdf$N[o]*100/n,horiz=TRUE,names.arg=c("Policies encouraging\ndigital adoption","Increased funding for\ndigital infrastructure","User-friendly apps","Patient education\nprograms","Regular training\nprograms")[match(sdf$Strategy[o],c("Policies encouraging digital adoption","Increased funding for digital infrastructure","Development of user-friendly apps","Patient education programs","Regular training programs"))],las=1,col="#2F5D8C",border=NA,xlim=c(0,100),xlab="Percentage of respondents (%)",cex.names=.9,cex.axis=.9)
text(sdf$N[o]*100/n,b,sprintf(" %d (%.1f%%)",sdf$N[o],sdf$N[o]*100/n),pos=4,cex=.85,xpd=NA);mtext("(B)",3,.4,adj=0,cex=.85,font=2,at=grconvertX(.01,"ndc","user"))
dev.off()
cat("done\n")

# ---- Open-ended question: all answers in the main sample were read in full and coded against a five-theme codebook
# (one answer can carry more than one theme). Rules below apply the codebook; every uncoded answer was checked by hand.
oe <- tolower(trimws(gsub("\\s+"," ",gsub("\\*+","",d$role))))
th <- list(
 "Educating and creating awareness among patients, colleagues and the public" = "educat|educative|awareness|aware|sensiti|counsel|health talk|outreach|campaign|publicity|advertis|explain|talk(ing)? (to|about)|reach(ing)? out|teach|informing|introduc(e|ing) (these|them|my patient)|understand these tools|know about it|interpretation and assessment",
 "Training and learning" = "train|traing|trading|workshop|learn|knowledge|equip|equite|attending programs|reading|acquir(e|ing) more",
 "Personal use of digital tools by the health worker" = "buy|purchase|patroniz|(^| )(i|we) (have|need|must|should|will)( to)?( be)? ?(using|use|start|adopt|involve|love|like|be using)|^using|^use |be using|using (of )?digital|using a tool|use a |use one|personally us|using one|involving in the use|use it myself|use the product|use digital (health )?tools and|^(accepting|be more open)|adopt digital|adopt these|being used",
 "Encouraging and advising others to use digital tools" = "encourag|advis|advic|convinc|persuad|suggest|help(ing)? others|helping patients|support the use|support facility|promot|telling others|patients? to use|people to use|others to use|instructing patients|(talk to my patients)",
 "Advocacy, policy and resources" = "advoca|advicate|polic|lobby|fund|solicit|provision of|provide (more |adequate |the needed )?(equipment|digital|tools|bp)|facilities to provide|encourag[a-z]* (the |my )?(facility|hospital)|introduce digital|network|internet|compulsory|suggest to our heads|commitment in ensuring|tools for health care|health center must provide|implementing")
M <- sapply(th, function(p) grepl(p, oe))
M[,3] <- M[,3] & !grepl("^encourag|^by educating|patients who can afford|involved in regular", oe)
M[,3] <- M[,3] | grepl("^by using the digital apps", oe)
M[,2] <- M[,2] | grepl("know how to use", oe)
M[,4] <- M[,4] & !grepl("advicate|should be encourage|^educating (patients|people) to use|suggest to our heads", oe)
M[,1] <- M[,1] & !grepl("^self education", oe)
M[,2] <- (M[,2] & !grepl("little knowledge|low knowledge", oe)) | grepl("^self education", oe)
M[,3] <- M[,3] | grepl("(advic|advis)ing myself|strat using|nuse a device", oe)
M[,5] <- M[,5] | grepl("put in resources", oe)
cnt <- colSums(M)
oe_tab <- data.frame(Theme=names(th), N=unname(cnt), Pct=sprintf("%.1f", 100*cnt/n)); print(oe_tab)
anyc <- rowSums(M) > 0
cat("Answers carrying at least one theme:", sum(anyc), "of", n, sprintf("(%.1f%%)\n", 100*mean(anyc)))
cat("Answers with no codable content:", sum(!anyc), "\n"); print(oe[!anyc])
write.csv(oe_tab,"tables/open_ended_themes.csv",row.names=FALSE)
cat(sprintf("Spearman bootstrap CI (4 dp): %.4f to %.4f; rho %.4f\n", quantile(bs,.025), quantile(bs,.975), sp$estimate))

# ---- Items collected for objective 2 and the respondent profile (reported in Section 4.3)
own <- !grepl("None of the Above", d$tools)
cat(sprintf("Own at least one digital tool: %d (%.1f%%)\n", sum(own), 100*mean(own)))
for (k in c("Blood Pressure Monitoring Apps","Wearable Blood Pressure monitors","Mobile Health","SMS Reminder","Teleconsultation"))
  cat(sprintf("  owns %-34s %d (%.1f%%)\n", k, sum(grepl(k,d$tools,fixed=TRUE)), 100*mean(grepl(k,d$tools,fixed=TRUE))))
how_any <- !(trimws(d$how) %in% c("None of the Above",""))
cat(sprintf("Personalizes care in at least one way: %d (%.1f%%); none of the above: %d (%.1f%%)\n", sum(how_any), 100*mean(how_any), sum(!how_any), 100*mean(!how_any)))
for (k in c("Blood Pressure Monitoring Apps","Monitoring Medication Adherence","Offering Lifestyle Advice","Scheduling Virtual Consultations"))
  cat(sprintf("  how: %-34s %d (%.1f%%)\n", k, sum(grepl(k,d$how,fixed=TRUE)), 100*mean(grepl(k,d$how,fixed=TRUE))))
cat(sprintf("Self-reported hypertension diagnosis: %d (%.1f%%)\n", sum(d$dxhtn=="Yes"), 100*mean(d$dxhtn=="Yes")))

# ---- Figure 1: conceptual framework (redrawn in R; content as in the authors' framework)
png("figures/Figure1_framework.png",width=1800,height=1950,res=300,type="cairo",family="Liberation Serif")
par(mar=c(.5,.5,.5,.5)); plot.new(); plot.window(xlim=c(0,10),ylim=c(1.4,14))
bx <- function(x,y,w,h,txt,cex=1.05){rect(x-w/2,y-h/2,x+w/2,y+h/2,border="#1F3A5F",lwd=1.6,col="white"); text(x,y,txt,cex=cex)}
ar <- function(y1,y2) arrows(5,y1,5,y2,length=.11,lwd=1.6,col="#1F3A5F")
bx(2.9,12.8,3.9,1.5,"Digital health\nawareness"); bx(7.1,12.8,3.9,1.5,"Formal training in\ndigital health"); text(5,12.8,"+",cex=1.6)
segments(c(2.9,7.1),12.05,c(2.9,7.1),11.25,lwd=1.6,col="#1F3A5F"); segments(2.9,11.25,7.1,11.25,lwd=1.6,col="#1F3A5F"); ar(11.25,10.55)
bx(5,9.9,6,1.3,"Digital health literacy"); ar(9.25,8.45)
bx(5,7.8,6,1.3,"Institutional encouragement"); ar(7.15,6.35)
bx(5,5.5,6.6,1.6,"Adoption and use of\ndigital health tools"); ar(4.7,3.9)
bx(5,2.9,7.4,1.9,"Improved personalized\nhypertension prevention\nand management")
invisible(dev.off())

# ---- Sensitivity analysis by period of response (last week of data collection vs earlier)
d_main <- d; d <- dfull; d$u <- lik(d$util); d$e <- lik(d$encour); d$v <- lik(d$value)
tt <- as.POSIXct(sub(" GMT.*","",d$ts), format="%Y/%m/%d %I:%M:%S %p", tz="UTC")
cat("\n== Period of response ==\n"); print(table(Late=d$late))
sdb <- d$u==1 & d$e==1
sens <- function(x, lab){ m <- nrow(x)
  c(group=lab, n=m, aware=sprintf("%d (%.1f%%)",sum(x$aware=="Yes"),100*mean(x$aware=="Yes")),
    train=sprintf("%d (%.1f%%)",sum(x$train=="Yes"),100*mean(x$train=="Yes")),
    use=sprintf("%d (%.1f%%)",sum(x$use_now=="Yes"),100*mean(x$use_now=="Yes")),
    sd_both=sprintf("%d (%.1f%%)",sum(x$u==1&x$e==1),100*mean(x$u==1&x$e==1)),
    doctors=sprintf("%d (%.1f%%)",sum(x$title=="Doctor"),100*mean(x$title=="Doctor")),
    rural=sprintf("%d (%.1f%%)",sum(x$loc=="Rural"),100*mean(x$loc=="Rural")),
    value_agree=sprintf("%d (%.1f%%)",sum(x$v>=3),100*mean(x$v>=3)))}
sens_tab <- rbind(sens(d[!d$late,],"Earlier responses"), sens(d[d$late,],"Last week of data collection"), sens(d,"All"))
print(sens_tab); write.csv(sens_tab,"tables/sensitivity_by_period.csv",row.names=FALSE)
e <- d[!d$late,]; ne <- nrow(e)
spe <- suppressWarnings(cor.test(e$u,e$e,method="spearman",exact=FALSE))
set.seed(2026); bse <- replicate(5000,{i<-sample(ne,replace=TRUE);suppressWarnings(cor(e$u[i],e$e[i],method="spearman"))})
cat(sprintf("EARLIER n=%d: Spearman rho=%.3f (p=%.2g), bootstrap CI %.3f to %.3f\n",ne,spe$estimate,spe$p.value,quantile(bse,.025),quantile(bse,.975)))
cat("Late: SD on both items", sum(d$late & d$u==1 & d$e==1), "of", sum(d$late), "; distinct encouragement values:", length(unique(d$e[d$late])), "\n")
tue <- table(Trained=e$train, Using=e$use_now); print(tue); cte <- chisq.test(tue)
cat(sprintf("EARLIER training-use: trained %d/%d (%.1f%%) vs not %d/%d (%.1f%%); chi2=%.2f p=%s\n", tue["Yes","Yes"],sum(tue["Yes",]),100*tue["Yes","Yes"]/sum(tue["Yes",]),tue["No","Yes"],sum(tue["No",]),100*tue["No","Yes"]/sum(tue["No",]),cte$statistic,format.pval(cte$p.value,digits=3)))
rows<-list(); for(k in names(bar)){x<-grepl(bar[k],e$barriers,fixed=TRUE); r<-x[e$loc=="Rural"]; u<-x[e$loc=="Urban"]
  m<-matrix(c(sum(r),sum(!r),sum(u),sum(!u)),2,byrow=TRUE); ch<-suppressWarnings(chisq.test(m))
  rows[[k]]<-data.frame(Barrier=k,Rural=sprintf("%d/%d (%.1f%%)",sum(r),length(r),100*mean(r)),Urban=sprintf("%d/%d (%.1f%%)",sum(u),length(u),100*mean(u)),chi2=round(unname(ch$statistic),2),p=signif(ch$p.value,3))}
bte<-do.call(rbind,rows); rownames(bte)<-NULL; print(bte); write.csv(bte,"tables/barriers_rural_urban_earlier.csv",row.names=FALSE)
cat("EARLIER barrier counts:", sapply(names(bar),function(k) sum(grepl(bar[k],e$barriers,fixed=TRUE))), "\n")

# ---- Full comparison table: all / earlier / last week (Section 4.6)
cmp_row <- function(lab, f){ g <- function(x) sprintf("%d (%.1f%%)", sum(f(x)), 100*mean(f(x)))
  c(Item=lab, All=g(d), Earlier=g(d[!d$late,]), LastWeek=g(d[d$late,])) }
rows <- list(
 cmp_row("Aware of digital health tools", function(x) x$aware=="Yes"),
 cmp_row("Formal training", function(x) x$train=="Yes"),
 cmp_row("Current use of a digital tool", function(x) x$use_now=="Yes"),
 cmp_row("Agree: uses digital tool data to tailor care", function(x) x$u>=3),
 cmp_row("Agree: facility encourages use", function(x) x$e>=3),
 cmp_row("Agree: digital tools are important", function(x) x$v>=3))
for(k in names(bar)) local({kk<-k; rows[[length(rows)+1]] <<- cmp_row(paste("Barrier:",kk), function(x) grepl(bar[kk],x$barriers,fixed=TRUE))})
for(k in names(st)) local({kk<-k; rows[[length(rows)+1]] <<- cmp_row(paste("Strategy:",kk), function(x) grepl(st[kk],x$strat,fixed=TRUE))})
cmpt <- as.data.frame(do.call(rbind, rows)); print(cmpt, right=FALSE); write.csv(cmpt,"tables/comparison_by_period.csv",row.names=FALSE)
for(nm in c("u","e","v")) cat(nm, "mean (SD) all/earlier/last:", sprintf("%.2f (%.2f) / %.2f (%.2f) / %.2f (%.2f)", mean(d[[nm]]),sd(d[[nm]]),mean(d[[nm]][!d$late]),sd(d[[nm]][!d$late]),mean(d[[nm]][d$late]),sd(d[[nm]][d$late])), "\n")
phe <- sqrt(unname(chisq.test(tue,correct=FALSE)$statistic)/sum(tue)); cat(sprintf("Phi earlier (uncorrected) = %.2f\n", phe))
cat("Personalizes care and also ticked None:", sum(grepl("None of the Above", d$how) & !(trimws(d$how) %in% c("None of the Above",""))), "\n")

# ---- Combined sample (earlier + last week, n = 376), reported for comparison in Section 4.6
dd <- dfull; dd$u <- lik(dd$util); dd$e <- lik(dd$encour)
spf <- suppressWarnings(cor.test(dd$u, dd$e, method="spearman", exact=FALSE)); set.seed(2026)
bsf <- replicate(5000,{i<-sample(nrow(dd),replace=TRUE);suppressWarnings(cor(dd$u[i],dd$e[i],method="spearman"))})
cat(sprintf("ALL n=%d: Spearman rho=%.3f, bootstrap CI %.3f to %.3f\n", nrow(dd), spf$estimate, quantile(bsf,.025), quantile(bsf,.975)))
tuf <- table(Trained=dd$train, Using=dd$use_now); cf <- chisq.test(tuf)
cat(sprintf("ALL training-use: %d/%d (%.1f%%) vs %d/%d (%.1f%%); chi2=%.2f p=%s; phi(uncorrected)=%.2f\n", tuf["Yes","Yes"],sum(tuf["Yes",]),100*tuf["Yes","Yes"]/sum(tuf["Yes",]),tuf["No","Yes"],sum(tuf["No",]),100*tuf["No","Yes"]/sum(tuf["No",]),cf$statistic,format.pval(cf$p.value,digits=3),sqrt(unname(chisq.test(tuf,correct=FALSE)$statistic)/sum(tuf))))
for(k in names(bar)){x<-grepl(bar[k],dd$barriers,fixed=TRUE); r<-x[dd$loc=="Rural"]; u<-x[dd$loc=="Urban"]
  m<-matrix(c(sum(r),sum(!r),sum(u),sum(!u)),2,byrow=TRUE); ch<-suppressWarnings(chisq.test(m))
  cat(sprintf("ALL rural-urban %s: rural %d/%d (%.1f%%), urban %d/%d (%.1f%%), chi2=%.2f, p=%.4f\n",k,sum(r),length(r),100*mean(r),sum(u),length(u),100*mean(u),ch$statistic,ch$p.value))}
cat(sprintf("ALL: rural %d (%.1f%%); doctors %d (%.1f%%)\n", sum(dd$loc=="Rural"),100*mean(dd$loc=="Rural"),sum(dd$title=="Doctor"),100*mean(dd$title=="Doctor")))

# ---- Details quoted in Section 4.6 (timing and respondent profile, by period)
cat("\n== Section 4.6 details ==\n")
ord <- order(tt); gaps <- as.numeric(diff(tt[ord]), units="mins"); lt <- d$late[ord][-1]
cat(sprintf("Median gap between consecutive submissions: last week %.2f min; earlier %.2f min\n", median(gaps[lt]), median(gaps[!lt])))
for(g in c(TRUE,FALSE)){ x <- d[d$late==g,]
  cat(sprintf("last week=%s n=%d: doctors %d, rural %d, aged over 40 %d, aged 51+ %d, 16+ years experience %d, owning none of the listed tools %d\n",
    g, nrow(x), sum(x$title=="Doctor"), sum(x$loc=="Rural"), sum(!gsub("\u2013","-",x$age) %in% c("18-30 years","31-40 years")), sum(gsub("\u2013","-",x$age)=="51+ years"),
    sum(grepl("16-20|21 years",x$exp)), sum(grepl("None of the Above", x$tools))))}
