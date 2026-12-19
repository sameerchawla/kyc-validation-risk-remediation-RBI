# Standalone R 4.5 script. Run with source(file.choose()).
# Outputs are written under the current working directory.
options(stringsAsFactors=FALSE, timeout=1800)
pkgs <- c('data.table','openxlsx','ggplot2','lubridate')
missing <- setdiff(pkgs, rownames(installed.packages()))
if(length(missing)) install.packages(missing, repos='https://cloud.r-project.org')
invisible(lapply(pkgs, library, character.only=TRUE))
kdir <- file.path(getwd(),'01_KYC_Validation_Remediation')
for(sub in c('Data','Results','Images','MIS')) dir.create(file.path(kdir,sub),recursive=TRUE,showWarnings=FALSE)
export <- function(tables, folder, filename, charts=list()) {
  for(sub in c("Results","Images","MIS")) dir.create(file.path(folder,sub),recursive=TRUE,showWarnings=FALSE)
  wb <- createWorkbook()
  for(nm in names(tables)) {
    x <- as.data.frame(tables[[nm]])
    fwrite(x,file.path(folder,'Results',paste0(nm,'.csv')))
    # Excel limit: full data retained in CSV, preview only in workbook.
    addWorksheet(wb,nm); writeData(wb,nm,head(x,50000),withFilter=nrow(x)>0)
    if(ncol(x)) { addStyle(wb,nm,createStyle(fgFill='#17365D',fontColour='white',textDecoration='bold'),rows=1,cols=seq_len(ncol(x)),gridExpand=TRUE); setColWidths(wb,nm,seq_len(ncol(x)),widths=20) }
    freezePane(wb,nm,firstRow=TRUE)
  }
  if(length(charts)) {
    addWorksheet(wb,'Charts')
    for(i in seq_along(charts)) {
      p <- charts[[i]]; print(p)
      img <- file.path(folder,'Images',paste0(names(charts)[i],'.png'))
      ggsave(img,p,width=8,height=4.5,dpi=150)
      insertImage(wb,'Charts',img,startRow=1+(i-1)*25,startCol=1,width=8,height=4.5)
    }
  }
  saveWorkbook(wb,file.path(folder,'MIS',filename),overwrite=TRUE)
}
bar <- function(d,x,y,title) ggplot(d,aes(x=.data[[x]],y=.data[[y]]))+geom_col(fill='#245D85')+labs(title=title,x=NULL,y='Count')+theme_minimal()+theme(axis.text.x=element_text(angle=20,hjust=1))
# ========================= PROJECT 1 =========================
set.seed(123); n <- 1000; asof <- as.Date('2026-12-18')
k <- data.table(customer_id=sprintf('CUST%04d',1:n),
 type=sample(c('Individual','Private company','Trust'),n,TRUE,c(.70,.25,.05)),
 identity_ok=sample(c(TRUE,FALSE),n,TRUE,c(.96,.04)),
 address_ok=sample(c(TRUE,FALSE),n,TRUE,c(.95,.05)),
 purpose_ok=sample(c(TRUE,FALSE),n,TRUE,c(.97,.03)),
 pep=sample(c(TRUE,FALSE),n,TRUE,c(.03,.97)),
 potential_match=sample(c(TRUE,FALSE),n,TRUE,c(.015,.985)),
 geography=sample(c('Low','Medium','High'),n,TRUE,c(.8,.15,.05)),
 last_kyc=asof-sample(1:4200,n,TRUE),last_risk_review=asof-sample(1:300,n,TRUE))
k[,`:=`(identity_ref=sprintf('SYN%06d',1:.N),source_funds_ok=runif(.N)>.15,senior_approval=runif(.N)>.20)]
ix <- sample(n,30); k[ix[1:15],identity_ref:=k$identity_ref[ix[16:30]]]
k[,duplicate_ref:=duplicated(identity_ref)|duplicated(identity_ref,fromLast=TRUE)]
# Document register: simplified required evidence categories, not full legal checklist.
req <- list(Individual=c('Identity evidence','Address evidence','PAN or Form 60'),
 'Private company'=c('Incorporation','MOA and AOA','Company PAN','Authority resolution','Authorised person CDD','Senior management details','Registered office','BO evidence'),
 Trust=c('Registration','Trust deed','PAN or Form 60','Authorised person CDD','Trust parties register','Registered office','Trustee authority','BO evidence'))
docs <- k[,.(document=unlist(req[type])),by=.(customer_id,type)]
docs[,status:=sample(c('Verified','Missing','Unverified','Expired where applicable'),.N,TRUE,c(.965,.015,.015,.005))]
# BO register: illustrative unlisted private companies and trusts only.
bo <- k[type!='Individual',.(role=if(type=='Private company') c('Controlling shareholder','Control by other means') else c('Settlor','Trustee','Beneficiary >=10%','Ultimate controller')),by=.(customer_id,type)]
bo[,`:=`(identified=runif(.N)>.04,verified=runif(.N)>.04)]
badbo <- bo[!identified|!verified,unique(customer_id)]
k[,risk_score:=2L*(geography=='Medium')+4L*(geography=='High')+4L*pep+4L*potential_match+1L*(type!='Individual')]
k[,risk:=fifelse(risk_score>=4,'High',fifelse(risk_score>=2,'Medium','Low'))]
k[,period_years:=fcase(risk=='High',2L,risk=='Medium',8L,default=10L)]
k[,period_due:=last_kyc %m+% years(period_years)]
k[,update_deadline:=period_due]
k[type=='Individual' & risk=='Low',update_deadline:=pmax(period_due %m+% years(1),as.Date('2026-06-30'))]
k[,risk_review_due:=last_risk_review %m+% months(6)]
# Control IDs link every exception to the mapping table.
map <- data.table(control=c('K01','K02','K03','K04','K05','K06','K07','K08','K09','K10'),
 check=c('Identity evidence','Address evidence','Purpose of relationship','Duplicate identity reference','Document completeness','BO identification and verification','Potential screening match','PEP enhanced review','Periodic KYC updation','Risk categorisation review'),
 reference=c('Chapter V; VI-A','Chapter VI-A / VI-C','Paragraph 5 CDD definition','Internal data quality control','Chapter VI-A / VI-C','Paragraphs 5 and 38','Chapter on sanctions obligations; internal review','Paragraph 45','Paragraph 42(1)-(2)','Paragraph 41(1)'),
 interpretation=c('Simplified verification proxy','Simplified address evidence proxy','Where applicable; assumed applicable here','Investigate; not automatic rejection','Type-specific simplified evidence list','Illustrative BO roles; not complete ownership analysis','Potential match requires human review; not confirmed match','Source of funds and senior approval evidence','2/8/10 years; low-risk individual grace tracked separately','Six-month review, distinct from periodic KYC'),
 severity=c('High','Medium','Medium','High','Medium','High','High','High','Medium','Medium'),
 source='https://www.rbi.org.in/Scripts/NotificationUser.aspx?Id=13141')
flags <- list(!k$identity_ok,!k$address_ok,!k$purpose_ok,k$duplicate_ref,k$customer_id %in% docs[status!='Verified',customer_id],k$customer_id %in% badbo,k$potential_match,k$pep & (!k$source_funds_ok|!k$senior_approval),asof>k$period_due,asof>k$risk_review_due)
issues <- rbindlist(lapply(seq_along(flags),function(i) data.table(customer_id=k$customer_id[flags[[i]]],control=rep(map$control[i],sum(flags[[i]])))))
issues <- merge(issues,map[,.(control,check,severity)],by='control')
issues <- merge(issues,k[,.(customer_id,risk,update_deadline)],by='customer_id')
issues[,issue_id:=sprintf('GAP%05d',1:.N)]
# Retrospective synthetic case history; SLA is internal, not RBI law.
issues[,opened:=asof-sample(0:120,.N,TRUE)]
issues[,sla_days:=ifelse(severity=='High',10L,30L)]
issues[,due:=opened+sla_days]
issues[,closure:=as.Date(NA)]
issues[control!='K07' & runif(.N)<.35,closure:=opened+sample(1:45,.N,TRUE)]
issues[closure>asof,closure:=as.Date(NA)]
issues[,`:=`(age_days=as.integer(fcoalesce(closure,rep(asof,.N))-opened),status=fcase(!is.na(closure),'Closed',asof>due,'Overdue',default='Open'))]
issues[,age_bucket:=cut(age_days,c(-1,30,60,90,Inf),labels=c('0-30','31-60','61-90','90+'))]
issues[,escalate:=is.na(closure)&(severity=='High'|status=='Overdue')]
issues[,regulatory_update_past_deadline:=control=='K09' & is.na(closure) & asof>update_deadline]
issues[,owner:=ifelse(escalate,'Senior reviewer','KYC analyst')]
issues[,closure_evidence:=ifelse(is.na(closure),'Pending','Simulated evidence accepted')]
k[,open_gaps:=0L]; k[issues[status!='Closed',.N,by=customer_id],on='customer_id',open_gaps:=i.N]
k[,workflow:=fcase(open_gaps>0,'Remediation / review',risk=='High','EDD review',default='Ready for analyst recheck')]
# A ready status is NOT final approval or a live KYC decision.
stopifnot(uniqueN(k$customer_id)==n,all(issues$age_days>=0),all(issues$due>=issues$opened),all(issues$customer_id %in% k$customer_id))
ks <- data.table(metric=c('Customers','Document records','BO role records','Identified gaps','Open or overdue gaps','Overdue gaps','Closed gaps','High risk customers','Escalations','Ready for recheck'),value=c(n,nrow(docs),nrow(bo),nrow(issues),sum(issues$status!='Closed'),sum(issues$status=='Overdue'),sum(issues$status=='Closed'),sum(k$risk=='High'),sum(issues$escalate),sum(k$workflow=='Ready for analyst recheck')))
kr <- k[,.N,by=risk]; ka <- issues[status!='Closed',.N,by=age_bucket]; kg <- issues[,.N,by=check]; kw <- k[,.N,by=workflow]
kn <- data.table(item=c('Data','Evidence','Closure','SLA','Approval','Scope'),detail=c('Synthetic customers and documents','Baseline flags are illustrative, not verified identity records','Closure events are simulated; baseline evidence is not rewritten; analyst recheck required','10/30 day internal example, not statutory deadlines','No final approval or account restriction','Limited CDD controls; no full legal compliance or PMLA certification'))
export(list(MIS=ks,Methodology=kn,Risk=kr,Ageing=ka,Gap_types=kg,Workflow=kw,Regulatory_mapping=map,Remediation=issues,Customers=k,Documents=docs,BO_register=bo),kdir,'KYC_MIS.xlsx',list(Risk=bar(kr,'risk','N','Customer risk distribution'),Ageing=bar(ka,'age_bucket','N','Open remediation ageing'),Workflow=bar(kw,'workflow','N','KYC workflow')))
fwrite(k[,.(customer_id,type,identity_ref,identity_ok,address_ok,purpose_ok,pep,potential_match,geography,last_kyc,last_risk_review,source_funds_ok,senior_approval)],file.path(kdir,'Data','Synthetic_customers.csv'))
fwrite(docs,file.path(kdir,'Data','Synthetic_documents.csv'))
fwrite(bo,file.path(kdir,'Data','Synthetic_BO.csv'))
print(ks)
message('Completed: ',normalizePath(kdir))
