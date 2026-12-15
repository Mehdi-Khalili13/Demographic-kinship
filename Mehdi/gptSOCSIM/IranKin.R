# Fewer Kin, Greater Inequality? The Transformation of Kinship Networks during Iran's Rapid Demographic Transition
# R >= 4.2. Run from a project folder. Demo uses base R only.
mode <- "simulate"   # demo | existing | simulate | plots
root <- "/Users/mehdikhalili/Desktop/IranKin_Results" # CHANGE to a NEW directory such as "Iran01" for Iranian data
book <- "/Users/mehdikhalili/Desktop/iran.xlsx" 
asfr_divisor <- 1  # 1000 per thousand women, 1 per woman
first <- 1950L; last <- 2050L; end_month <- NA_integer_ # existing raw RDS only
opop_file <- "opop.rds"; omar_file <- "omar.rds"
projection_start <- NA_integer_ # first projected year per input documentation
seeds <- 120423L  # e.g. 120423:120432 for independent runs
scenarios <- "S11" # c("S11","S00","S10","S01","Slow")
burn <- 100L # optional c(100,75,125)
initial_n <- 1000L
per_cell <- 100L # per single age and sex. Inf takes all
extended <- FALSE # includes aunts/uncles, first cousins and nieces/nephews
step <- 5L
# Optional calibrated SOCSIM rate blocks, one text file per year (marriage, divorce etc.)
union_dir <- ""
# Optional year-specific replacement birth blocks for calibrated parity/marital schedules
birth_dir <- ""
max_records <- 5e6 # post-run analysis guard, not a simulator memory limit
options(scipen=999)
csv <- function(x,f) write.csv(x,f,row.names=FALSE,na="")
bind <- function(x) do.call(rbind,unname(x))
avg <- function(x,w) if(any(is.finite(x))) weighted.mean(x,w,na.rm=TRUE) else NA_real_
ratio <- function(a,b) if(b>0) a/b else NA_real_
curveK <- function(x,w){
  i <- order(x); z <- x[i]*w[i]
  data.frame(p=c(0,cumsum(w[i])/sum(w)),L=if(sum(z)>0) c(0,cumsum(z)/sum(z)) else NA_real_)
}
gini <- function(x,w=rep(1,length(x))){
  a <- curveK(x,w)
  1-sum(diff(a$p)*(head(a$L,-1)+tail(a$L,-1)))
}
# Accept single-year long schedules or wide years as in the original preparation.
rates <- function(){
  getSheet <- function(s,field){
    d <- as.data.frame(readxl::read_excel(book,sheet=s))
    stopifnot("Age"%in%names(d))
    if(!"Year"%in%names(d)){
      ys <- setdiff(names(d),"Age")
      d <- bind(lapply(ys,function(y)data.frame(Age=d$Age,Year=y,v=d[[y]])))
      names(d)[3] <- field
    }
    d
  }
  f <- getSheet("1","ASFR")
  if("q"%in%readxl::excel_sheets(book)){
    q <- getSheet("q","qx")
  } else {
    a <- getSheet("women","qx"); b <- getSheet("men","qx")
    q <- merge(a,b,by=c("Year","Age"),all=TRUE,suffixes=c("_F","_M"))
  }
  clean <- function(d,fields){
    stopifnot(all(fields%in%names(d)))
    d$Age <- as.numeric(sub("[+-]$","",trimws(d$Age)))
    d$Year <- as.numeric(d$Year)
    for(k in fields) d[[k]] <- as.numeric(d[[k]])
    stopifnot(all(is.finite(as.matrix(d[c("Year","Age",fields)]))),
              all(d$Age%%1==0),all(d$Year%%1==0),!anyDuplicated(d[c("Year","Age")]))
    d[order(d$Year,d$Age),]
  }
  f <- clean(f,"ASFR"); q <- clean(q,c("qx_F","qx_M"))
  if(!asfr_divisor%in%c(1,1000)) stop("Set asfr_divisor explicitly")
  f$ASFR <- f$ASFR/asfr_divisor
  ys <- unique(f$Year)
  stopifnot(length(ys)>1,all(diff(ys)==1),identical(ys,unique(q$Year)),
            all(f$ASFR>=0),all(q$qx_F>=0 & q$qx_F<=1),all(q$qx_M>=0 & q$qx_M<=1))
  lapply(ys,function(y){
    a <- f[f$Year==y,]; b <- q[q$Year==y,]
    stopifnot(all(a$Age==sort(unique(f$Age))),all(diff(a$Age)==1),
              min(a$Age)>=1,min(a$Age)<=15,max(a$Age)>=49,max(a$Age)<100,
              sum(a$ASFR)>.1,sum(a$ASFR)<13,
              min(b$Age)==0,all(diff(b$Age)==1),max(b$Age)>=90,max(b$Age)<=110,
              max(b$Age)==max(q$Age))
    list(y=y,f=a,q=b)
  })
}
scenarioRates <- function(R,s){
  n <- length(R)
  lapply(seq_len(n),function(i){
    a <- R[[i]]
    if(s%in%c("S00","S01")) a$f <- R[[1]]$f
    if(s%in%c("S00","S10")) a$q <- R[[1]]$q
    if(s=="Slow"){
      # Linear interpolation of endpoint schedules. Check that the observed decline is faster.
      t <- (i-1)/(n-1)
      a$f$ASFR <- (1-t)*R[[1]]$f$ASFR+t*R[[n]]$f$ASFR
    }
    a
  })
}
prepare <- function(R,path,seed,B){
  dir.create(file.path(path,"rates"),recursive=TRUE,showWarnings=FALSE)
  set.seed(seed)
  init <- matrix(0,initial_n,14)
  init[,1] <- seq_len(initial_n); init[,2] <- sample(0:1,initial_n,TRUE)
  init[,3] <- 1; init[,5] <- sample(600:1200,initial_n,TRUE); init[1,5] <- 1200
  write.table(init,file.path(path,"presim.opop"),row.names=FALSE,col.names=FALSE)
  file.create(file.path(path,"presim.omar"))
  sup <- c(paste("segments",length(R)+1),"input_file presim","bint 12","hetfert 1",
           "marriage_queues 1","marriage_eval distribution","marriage_after_childbirth 1","random_father 0")
  block <- function(h,age,v)c(h,sprintf("%d 0 %.15f",as.integer(age),v),"")
  for(a in R){
    f <- a$f; q <- a$q
    birth <- function(status) block(paste("birth 1 F",status,0),c(min(f$Age),f$Age+1,120),c(0,f$ASFR/12,0))
    death <- function(sex,x){
      # Close the open interval by imposing death near its lower boundary.
      stopifnot(all(head(x,-1)<1))
      v <- -expm1(log1p(-head(x,-1))/12)
      block(paste("death 1",sex,"single"),c(head(q$Age,-1)+1,120),c(v,.999999999))
    }
    extra <- function(dir,y) readLines(file.path(dir,paste0(y,".txt")),warn=FALSE)
    z <- if(nzchar(birth_dir)) extra(birth_dir,f$Year[1]) else c(birth("single"),birth("married"))
    z <- c(z,death("F",q$qx_F),death("M",q$qx_M))
    if(nzchar(union_dir)) z <- c(z,extra(union_dir,a$y))
    writeLines(z,file.path(path,"rates",paste0("IR",a$y)))
  }
  for(i in c(0,seq_along(R))){
    y <- R[[max(i,1)]]$y
    sup <- c(sup,paste("duration",if(i==0)12*B else 12),paste0("include rates/IR",y),"run")
  }
  writeLines(sup,file.path(path,"Iran.sup"))
}
simulate <- function(R,path,seed,B){
  path <- normalizePath(path,winslash="/")
  cache <- file.path(path,"raw.rds")
  if(!file.exists(cache)){
    prepare(R,path,seed,B)
    ok <- rsocsim::socsim(folder=path,supfile="Iran.sup",seed=as.character(seed),process_method="future")
    if(!isTRUE(ok==1)) stop("SOCSIM failed. Inspect log.")
    p <- rsocsim::read_opop(path,"Iran.sup",as.character(seed))
    m <- rsocsim::read_omar(path,"Iran.sup",as.character(seed))
    stopifnot(nrow(p)>0)
    saveRDS(list(p=p,m=m),paste0(cache,".tmp"),compress=FALSE)
    stopifnot(file.rename(paste0(cache,".tmp"),cache))
    return(list(p=p,m=m))
  }
  readRDS(cache)
}
# Direct pedigree traversal. Keep dead intermediaries and count each living PID once.
pedigree <- function(p,m=NULL){
  p <- as.data.frame(p)[c("pid","dob","dod","fem","mom","pop")]
  p[] <- lapply(p,function(x)if(is.numeric(x))x else as.numeric(as.character(x)))
  stopifnot(nrow(p)>0,nrow(p)<=max_records,!anyNA(p),!anyDuplicated(p$pid),
            all(p$pid>0),all(p$fem%in%0:1),all(p$dod==0 | p$dod>=p$dob))
  link <- function(x){
    i <- match(x,p$pid,0L)
    stopifnot(all(x==0 | i>0))
    i
  }
  ma <- link(p$mom); pa <- link(p$pop)
  stopifnot(all(p$fem[ma]==1),all(p$fem[pa]==0),
            all(p$dob[ma]<p$dob[ma>0]),all(p$dob[pa]<p$dob[pa>0]))
  par <- c(ma,pa); ix <- order(par,method="radix")
  # Integer adjacency offsets avoid allocating a list for every parent
  kids <- (ix-1L)%%nrow(p)+1L
  ends <- cumsum(tabulate(par+1L,nbins=nrow(p)+1L))
  children <- function(x){
    if(!length(x))return(integer())
    unique(unlist(lapply(x,function(j){
      a <- ends[j]; b <- ends[j+1L]
      if(b>a) kids[(a+1L):b] else integer()
    }),use.names=FALSE))
  }
  parents <- function(x)setdiff(c(ma[x],pa[x]),0L)
  sibs <- function(x)setdiff(children(parents(x)),x)
  if(!is.null(m)&&nrow(m)){
    m <- as.data.frame(m)
    m$a <- link(m$wpid); m$b <- link(m$hpid)
    stopifnot(all(m$a>0&m$b>0),all(m$dend==0|m$dend>=m$dstart))
  } else m <- NULL
  rm(par,ix)
  function(month,seed){
    alive <- p$dob<=month & (p$dod==0|p$dod>month)
    age <- (month-p$dob)/12
    who <- which(alive)
    if(!length(who))stop("No survivors")
    couple <- rep(FALSE,nrow(p))
    if(!is.null(m)){
      j <- m$dstart<=month & (m$dend==0|m$dend>month) & alive[m$a] & alive[m$b]
      couple[c(m$a[j],m$b[j])] <- TRUE
    }
    set.seed(seed)
    cells <- split(who,2*pmin(floor(age[who]),85)+p$fem[who])
    one <- function(i){
      P <- parents(i); G <- parents(P); GG <- parents(G)
      C <- children(i); D <- children(C); S <- sibs(i)
      A <- N <- K <- integer()
      if(extended){
        A <- setdiff(children(G),P); K <- children(A); N <- children(S)
      }
      live <- function(x) x[alive[x]]
      V <- live(unique(c(P,G,GG,C,D)))
      H <- live(setdiff(c(S,K),c(i,V)))
      allkin <- setdiff(unique(c(V,H,live(A),live(N))),i)
      a <- age[allkin]; n <- length(a)
      count <- function(x)sum(alive[x])
      np <- count(P); ns <- count(S); nc <- count(C)
      close <- np+ns+nc==0
      c(id=p$pid[i],female=p$fem[i],age=floor(age[i]),total=n,vertical=length(V),horizontal=length(H),
        parents=np,grandparents=count(G),greatgrandparents=count(GG),children=nc,grandchildren=count(D),
        siblings=ns,cousins=count(K),aunts_uncles=count(A),nieces_nephews=count(N),
        ancestors=count(unique(c(P,G,GG))),descendants=count(unique(c(C,D))),
        generations=sum(c(np,count(G),count(GG),nc,count(D))>0),
        meanAge=if(n)mean(a) else NA_real_,gap=if(n)mean(a)-age[i] else NA_real_,
        absGap=if(n)mean(abs(a-age[i])) else NA_real_,sdAge=sd(a),
        iqrAge=if(n>=2)IQR(a) else NA_real_,adultKin=sum(a>=20&a<65),
        noChild=nc==0,noSibling=ns==0,neither=nc+ns==0,noClose=close,
        noCloseSpouse=if(is.null(m)) NA else close&&!couple[i],
        noChildSiblingSpouse=if(is.null(m)) NA else nc+ns==0&&!couple[i],
        noKin=n==0,limited2=n<=2,limited5=n<=5,noAdult=sum(a>=20&a<65)==0,
        missingFather=pa[i]==0,missingMother=ma[i]==0)
    }
    bind(lapply(cells,function(z){
      ids <- z[sample.int(length(z),min(length(z),per_cell))]
      d <- as.data.frame(bind(lapply(ids,one)))
      d$w <- length(z)/length(ids)
      d
    }))
  }
}
report <- function(d,w=d$w){
  cols <- setdiff(names(d),c("id","female","age","w","sex","band","stratum"))
  z <- vapply(d[cols],avg,numeric(1),w=w)
  pct <- match(c("noChild","noSibling","neither","noClose","noCloseSpouse","noChildSiblingSpouse",
                 "noKin","limited2","limited5","noAdult","missingFather","missingMother"),names(z))
  z[pct] <- 100*z[pct]
  z <- c(z,gini=gini(d$total,w),giniV=gini(d$vertical,w),giniH=gini(d$horizontal,w),
         VHR=ratio(unname(z["vertical"]),unname(z["horizontal"])),
         Vshare=100*ratio(unname(z["vertical"]),sum(z[c("vertical","horizontal")])),
         meanAbsPairDiff=2*gini(d$total,w)*unname(z["total"]),
         sampleN=nrow(d),weightSum=sum(w),ageN=sum(d$total>0),sdN=sum(d$total>1))
  as.data.frame(as.list(z))
}
grouped <- function(d,ref){
  d$sex <- ifelse(d$female==1,"Women","Men")
  d$band <- cut(d$age,c(-1,15,24,64,Inf),labels=c("0-15","16-24","25-64","65+"))
  d$stratum <- pmin(d$age%/%5,17)
  out <- list(); curves <- list()
  for(s in c("Women","Men","Both")){
    a <- if(s=="Both")d else d[d$sex==s,]
    if(!nrow(a))next
    r <- ref[[s]]
    tot <- tapply(a$w,a$stratum,sum)
    sw <- a$w*as.numeric(r[as.character(a$stratum)]/tot[as.character(a$stratum)])
    sw[is.na(sw)] <- 0
    valid <- all(names(r)%in%names(tot))
    sets <- list(All=rep(TRUE,nrow(a)),Over30=a$age>30,Over65=a$age>65)
    for(b in levels(d$band)) sets[[b]] <- a$band==b
    for(k in sort(unique(a$age)))sets[[paste0("age",k)]] <- a$age==k
    for(b in names(sets)){
      x <- a[sets[[b]],]
      if(nrow(x))out[[length(out)+1]] <- data.frame(sex=s,group=b,report(x))
    }
    if(valid){
      x <- a[sw>0,]; w <- sw[sw>0]
      out[[length(out)+1]] <- data.frame(sex=s,group="Standard",report(x,w))
      curves[[s]] <- data.frame(sex=s,curveK(x$total,w))
    } else warning("Standardization omitted: missing baseline age stratum")
  }
  list(stats=bind(out),lorenz=bind(curves))
}
reference <- function(d){
  a <- lapply(list(Women=d$female==1,Men=d$female==0,Both=rep(TRUE,nrow(d))),function(i)
    tapply(d$w[i],pmin(d$age[i]%/%5,17),sum))
  a
}
# Synthetic pedigree only. These records are not estimates for Iran.
demoData <- function(){
  set.seed(12)
  p <- data.frame(pid=1:120,fem=rep(0:1,60),dob=rep(1200-12*(60:1),each=2),
                  dod=0,mom=0,pop=0)
  for(y in 0:40){
    t <- 1200+y*12
    a <- p$pid[(t-p$dob)>=20*12&(t-p$dob)<44*12]
    n <- if(y<20) 5 else 3
    p <- rbind(p,data.frame(pid=nrow(p)+seq_len(n),fem=sample(0:1,n,TRUE),dob=t,dod=0,
                 mom=sample(a[p$fem[a]==1],n,TRUE),pop=sample(a[p$fem[a]==0],n,TRUE)))
  }
  p$dod <- p$dob+12*sample(75:95,nrow(p),TRUE)
  p$dod[p$dod>1680] <- 0
  list(p=p,m=NULL)
}
tests <- function(){
  stopifnot(abs(gini(c(0,2,8,15,25))-.504)<1e-10,
            abs(gini(c(0,3),c(2,1))-gini(c(0,0,3)))<1e-10,is.na(gini(0)))
  p <- data.frame(pid=11:17,fem=c(1,0,1,0,0,1,0),dob=c(100,110,400,410,690,700,700),
                  dod=c(0,0,700,0,0,0,0),mom=c(0,0,11,0,13,13,0),pop=c(0,0,12,0,14,14,0))
  m <- data.frame(wpid=11,hpid=12,dstart=300,dend=0)
  d <- pedigree(p,m)(700,1)
  a <- d[d$id==16,]
  stopifnot(!13%in%d$id,a$age==0,a$siblings==1,a$parents==1,a$grandparents==2,
            a$total==4,d$total[d$id==17]==0,d$noKin[d$id==17]==1)
}
# Calendar-year person-month exposure and events, both sexes, single ages.
validate <- function(p,t,R,y){
  born <- which(p$dob>t-12&p$dob<=t)
  mom <- match(p$mom[born],p$pid)
  ageM <- floor((p$dob[born]-p$dob[mom])/12)
  bind(lapply(0:1,function(s){
    i <- which(p$fem==s&p$dob<=t&(p$dod==0|p$dod>t-12))
    b <- p$dob[i]; e <- p$dod[i]; ages <- 0:119
    expo <- numeric(120)
    for(j in (t-11):t){
      k <- b<=j & (e==0|e>=j)
      expo <- expo+tabulate(floor((j-b[k])/12)+1,120)/12
    }
    k <- e>t-12&e<=t
    death <- tabulate(floor((e[k]-b[k])/12)+1,120)
    births <- if(s==1)tabulate(ageM+1,120) else rep(NA_real_,120)
    F0 <- M0 <- rep(NA_real_,120)
    if(!is.null(R)){
      if(s==1){F0[] <- 0; F0[R$f$Age+1] <- R$f$ASFR}
      q <- if(s==1) R$q$qx_F else R$q$qx_M
      M0[head(R$q$Age,-1)+1] <- -log1p(-head(q,-1))
    }
    data.frame(year=y,sex=c("Men","Women")[s+1],age=ages,exposure=expo,births,deaths=death,
               ASFR=ifelse(expo>0,births/expo,NA),targetF=F0,
               ASMR=ifelse(expo>0,death/expo,NA),targetM=M0,
               fatherMissingBirths=mean(p$pop[born]==0),motherMissingBirths=mean(is.na(mom)))
  }))
}
runOne <- function(raw,path,Y,Tend,seed,R,refFile){
  p <- as.data.frame(raw$p)
  stopifnot(is.finite(Tend),max(p$dob,p$dod)<=Tend)
  getKin <- pedigree(p,raw$m)
  ys <- sort(unique(c(seq(min(Y),max(Y),by=step),max(Y),intersect(Y,projection_start-1L))))
  for(y in ys){
    file <- file.path(path,paste0("summary_",y,".rds"))
    if(file.exists(file)&&file.exists(refFile))next
    t <- Tend-12*(max(Y)-y)
    message(path,"  ",y)
    d <- getKin(t,seed+y)
    if(!file.exists(refFile)) saveRDS(reference(d),refFile)
    z <- grouped(d,readRDS(refFile))
    z$check <- validate(p,t,if(is.null(R))NULL else R[[match(y,Y)]],y)
    z$stats$year <- y
    if(!is.null(z$lorenz))z$lorenz$year <- y
    saveRDS(z,paste0(file,".tmp"))
    stopifnot(file.rename(paste0(file,".tmp"),file))
  }
  Z <- lapply(ys,function(y)readRDS(file.path(path,paste0("summary_",y,".rds"))))
  lapply(names(Z[[1]]),function(k)bind(lapply(Z,"[[",k))) |> setNames(names(Z[[1]]))
}
# Paired end minus baseline. Negative size change and positive Gini change indicate co-movement.
contrasts <- function(d){
  d <- d[d$group%in%c("All","Standard","65+","Over30","age65"),]
  keys <- c("sex","group","scenario","seed","burn")
  a <- d[d$year==min(d$year),c(keys,"total","gini","noKin")]
  u <- merge(d,a,by=keys,suffixes=c("",".base"))
  with(u,data.frame(u[c(keys,"year")],deltaSize=total-total.base,deltaGini=gini-gini.base,
                    deltaNoKin=noKin-noKin.base,joint=total<total.base & gini>gini.base))
}
effects <- function(d){
  d <- d[d$group%in%c("Standard","All","65+","Over30"),]
  keys <- c("year","sex","group","seed","burn")
  bind(lapply(c("total","gini","noClose","noChild","noSibling","vertical","horizontal","Vshare"),function(v){
    x <- reshape(d[c(keys,"scenario",v)],idvar=keys,timevar="scenario",direction="wide")
    names(x) <- sub(paste0("^",v,"[.]"),"",names(x))
    for(k in c("S00","S01","S10","S11","Slow"))if(!k%in%names(x))x[[k]] <- NA_real_
    with(x,data.frame(x[keys],metric=v,fertility=(S10-S00+S11-S01)/2,
                      mortality=(S01-S00+S11-S10)/2,combined=S11-S00,pathDifference=S11-Slow))
  }))
}
figures <- function(d,L,Q,E,folder,label){
  pdf(file.path(folder,"Figures.pdf"),width=10,height=7.4,onefile=TRUE,useDingbats=FALSE)
  on.exit(dev.off())
  pal <- c("#126B73","#BC4C2B","#574388","#977420","#263C52")
  page <- function(title,n=2,m=2){
    par(mfrow=c(n,m),mar=c(3.3,4,2.1,1),oma=c(1,0,4,0),mgp=c(2,.6,0),
        col.axis="#34475B",col.main="#19354C",las=1,bty="l",cex.main=1.1)
    plot.new()
    mtext(title,outer=TRUE,side=3,line=2,font=2,cex=1.12)
    mtext(label,outer=TRUE,side=3,line=.45,cex=.78)
    par(mfg=c(1,1))
  }
  panel <- function(x,y,g,title,xlab="Year",logy=FALSE){
    keep <- is.finite(y)&is.finite(x)&(!logy|y>0)
    if(!any(keep)){plot.new();title(main=paste(title,"(unavailable)"));return(invisible(NULL))}
    z <- aggregate(y[keep],list(g=as.character(g[keep]),t=x[keep]),mean)
    lim <- range(if(logy)log10(z$x) else z$x)
    lim[2] <- lim[2]+.22*diff(lim)
    plot(z$t,z$x,ylim=if(logy)10^lim else lim,type="n",xlab=xlab,ylab="",main=title,log=if(logy)"y" else "")
    grid(col="#E4EAEE")
    if(xlab=="Year"&&is.finite(projection_start))abline(v=projection_start-.5,lty=3)
    gs <- sort(unique(z$g))
    for(j in seq_along(gs)){
      u <- z[z$g==gs[j],]; u <- u[order(u$t),]
      lines(u$t,u$x,col=pal[j],lwd=2,lty=j,type=if(nrow(u)<25)"o" else "l",pch=15+j,cex=.58)
    }
    legend("top",legend=gs,col=pal[seq_along(gs)],lty=seq_along(gs),lwd=2,bty="n",horiz=TRUE,cex=.72,
           inset=c(0,-.015))
  }
  b <- d$burn[1]
  a <- subset(d,scenario=="S11"&burn==b)
  main <- subset(a,group=="Standard"&sex!="Both")
  if(!nrow(main))main <- subset(a,group=="All"&sex!="Both")
  show4 <- function(z,heading,titles){
    page(heading)
    for(k in names(titles))panel(z$year,z[[k]],z$sex,titles[[k]])
  }
  show4(main,paste("01   Network size and inequality   /",main$group[1]),
        c(total="Mean living blood kin",gini="Gini coefficient",meanAbsPairDiff="Mean absolute pairwise difference",noKin="No living blood kin (%)"))
  show4(main,"02   Generational structure",c(vertical="Direct-line kin",horizontal="Same-generation kin",
        Vshare="Direct-line share of V + H (%)",VHR="Ratio of mean counts (V/H)"))
  show4(main,"03   Ages within the network",c(meanAge="Mean kin age",gap="Kin minus focal age",absGap="Absolute age gap",sdAge="Within-network SD (years)"))
  show4(subset(a,group=="Over30"&sex!="Both"),"04   Adults older than 30   /   living relatives",
        c(noChild="No child (%)",noSibling="No sibling (%)",neither="Neither child nor sibling (%)",noClose="No parent, child or sibling (%)"))
  show4(subset(a,group=="65+"&sex!="Both"),"05   Aging with limited kin   /   age 65+",
        c(limited2="At most two kin (%)",noAdult="No kin aged 20-64 (%)",adultKin="Mean kin aged 20-64",noCloseSpouse="No close blood kin or spouse (%)"))
  page("06   Life-course profiles   /   both sexes")
  z <- subset(a,startsWith(group,"age") & sex=="Both")
  z$age <- as.numeric(sub("age","",z$group))
  yrs <- unique(round(seq(min(z$year),max(z$year),length.out=3)))
  yrs <- unique(sapply(yrs,function(i)z$year[which.min(abs(z$year-i))]))
  z <- z[z$year%in%yrs&z$age<=90,]
  for(k in c("total","gini","vertical","horizontal"))panel(z$age,z[[k]],z$year,k,"Focal age")
  if(!is.null(L)&&nrow(L)){
    page("07   Age-standardized Lorenz curves   /   first replicate",1,2)
    for(s in c("Women","Men")){
      z <- L[L$scenario=="S11"&L$sex==s&L$year%in%yrs&L$seed==min(L$seed)&L$burn==b,]
      plot(0:1,0:1,type="l",lty=3,col="grey50",xlab="Cumulative population share",ylab="Cumulative kin share",main=s)
      for(j in seq_along(yrs)){
        u <- z[z$year==yrs[j],]; lines(u$p,u$L,lwd=2,col=pal[j])
      }
      legend("topleft",legend=as.character(yrs),col=pal,lwd=2,bty="n")
    }
  }
  page("08   Age and period patterns   /   both sexes",1,2)
  z <- subset(a,startsWith(group,"age")&sex=="Both")
  z$age <- as.numeric(sub("age","",z$group))
  for(k in c("meanAge","gini")){
    tab <- tapply(z[[k]],list(z$year,z$age),function(x)mean(x,na.rm=TRUE))
    # Explicit numeric ordering for age columns
    xx <- as.numeric(rownames(tab)); yy <- as.numeric(colnames(tab))
    if(!any(is.finite(tab))){plot.new();next}
    image(xx,yy,tab,col=hcl.colors(50,"YlGnBu",rev=TRUE),xlab="Year",ylab="Focal age",main=k)
    if(length(xx)>1&&length(yy)>1)contour(xx,yy,tab,add=TRUE,col="#6C4035",labcex=.8)
  }
  page("09   Model checks   /   simulated and target rates")
  q <- subset(Q,scenario=="S11"&burn==b&year==max(a$year))
  for(s in c("Women","Men")){
    u <- subset(q,sex==s&age<100)
    panel(rep(u$age,2),c(u$ASMR,u$targetM),rep(c("Model","Target"),each=nrow(u)),paste("Death rate",s),"Age",TRUE)
  }
  u <- subset(q,sex=="Women"&age>=12&age<=55)
  panel(rep(u$age,2),c(u$ASFR,u$targetF),rep(c("Model","Target"),each=nrow(u)),"Fertility rate","Age")
  u <- subset(Q,scenario=="S11"&burn==b&sex=="Women"&age==0)
  panel(u$year,100*u$fatherMissingBirths,u$scenario,"Births without linked father (%)")
  if(length(unique(d$scenario))>1){
    page("10   Counterfactual trajectories   /   both sexes")
    u <- subset(d,group=="Standard"&sex=="Both"&burn==b)
    for(k in c("total","gini","noClose","noChild"))panel(u$year,u[[k]],u$scenario,k)
    if(any(is.finite(E$fertility))){
      page("11   Symmetric decomposition   /   both sexes")
      for(k in c("total","gini","noClose","vertical")){
        u <- subset(E,group=="Standard"&sex=="Both"&burn==b&metric==k)
        panel(rep(u$year,2),c(u$fertility,u$mortality),rep(c("Fertility","Mortality"),each=nrow(u)),k)
        abline(h=0,lty=3)
      }
    }
  }
}
main <- function(){
  stopifnot(mode%in%c("demo","simulate","existing","plots"),per_cell>=1,step>=1)
  if(mode=="plots"){
    z <- readRDS(file.path(root,"tables.rds"))
    return(figures(z$d,z$L,z$Q,z$E,root,z$label))
  }
  tests()
  if(mode!="demo" && root=="demo")stop("Choose a separate project folder")
  dir.create(root,showWarnings=FALSE,recursive=TRUE)
  out <- function(x)file.path(root,x)
  R <- NULL
  if(mode=="simulate" || (mode=="existing"&&file.exists(book))){
    R <- rates(); Y <- vapply(R,function(x)x$y,numeric(1))
  } else Y <- first:last
  if(mode=="demo")Y <- seq(1980,2020)
  if(mode=="existing")stopifnot(is.finite(end_month),min(Y)==first,max(Y)==last)
  S <- if(mode=="simulate")unique(c("S11",scenarios)) else "S11"
  stopifnot(all(S%in%c("S00","S01","S10","S11","Slow")),!(nzchar(birth_dir)&&"Slow"%in%S))
  grid <- if(mode=="simulate")expand.grid(scenario=S,seed=seeds,burn=burn,stringsAsFactors=FALSE) else
    data.frame(scenario="S11",seed=seeds[1],burn=0)
  files <- c(if(!is.null(R))book,if(mode=="existing")c(opop_file,omar_file),
             if(nzchar(union_dir))list.files(union_dir,full.names=TRUE),
             if(nzchar(birth_dir))list.files(birth_dir,full.names=TRUE))
  cfg <- list(mode,Y,end_month,grid,asfr_divisor,projection_start,per_cell,extended,step,initial_n,
              if(length(files))tools::md5sum(files[file.exists(files)]),
              if(mode=="simulate")as.character(packageVersion("rsocsim")))
  if(file.exists(out("config.rds"))&&!identical(cfg,readRDS(out("config.rds"))))stop("Inputs changed. Use a new root.")
  saveRDS(cfg,out("config.rds"))
  writeLines(c(R.version.string,if(mode=="simulate")as.character(packageVersion("rsocsim"))),out("session.txt"))
  if(!is.null(R)){
    schedules <- bind(lapply(S,function(s)bind(lapply(scenarioRates(R,s),function(a){
      e <- function(q){l <- cumprod(c(1,1-head(q,-1)));sum(l)-.5}
      data.frame(scenario=s,year=a$y,TFR=sum(a$f$ASFR),e0F=e(a$q$qx_F),e0M=e(a$q$qx_M))
    }))))
    csv(schedules,out("InputTrends.csv"))
    pdf(out("InputTrends.pdf"),width=9,height=8)
    par(mfrow=c(3,1),mar=c(3,4,2,1))
    for(k in c("TFR","e0F","e0M")){
      matplot(Y,matrix(schedules[[k]],nrow=length(Y)),type="l",lwd=2,col=seq_along(S),xlab="",ylab=k)
      legend("topright",legend=S,col=seq_along(S),lty=seq_along(S),horiz=TRUE,bty="n")
    }
    dev.off()
  }
  jobs <- lapply(seq_len(nrow(grid)),function(i){
    g <- grid[i,]; s <- g$scenario
    path <- out(paste(s,g$seed,g$burn,sep="_"))
    dir.create(path,showWarnings=FALSE)
    r <- if(!is.null(R))scenarioRates(R,s) else NULL
    raw <- switch(mode,demo=demoData(),existing=list(p=readRDS(opop_file),m=if(file.exists(omar_file))readRDS(omar_file) else NULL),
                  simulate=simulate(r,path,g$seed,g$burn))
    t <- switch(mode,demo=1680,existing=end_month,simulate=1200+12*(g$burn+length(Y)))
    ans <- runOne(raw,path,Y,t,g$seed,r,out("standard.rds"))
    lapply(ans,function(z)if(!is.null(z))data.frame(z,scenario=s,seed=g$seed,burn=g$burn))
  })
  collect <- function(k)bind(lapply(jobs,"[[",k))
  d <- collect("stats"); L <- collect("lorenz"); Q <- collect("check")
  E <- effects(d); ch <- contrasts(d)
  label <- if(mode=="demo")"SYNTHETIC TEST ONLY / NOT IRAN" else "Iran   |   model estimates   |   means across replicates unless indicated"
  csv(d,out("Indicators.csv"));csv(ch,out("JointChanges.csv"));csv(Q,out("Validation.csv"))
  if(!is.null(L))csv(L,out("Lorenz.csv"))
  if(length(S)>1)csv(E,out("Decomposition.csv"))
  key <- c("year","scenario","sex","group","burn")
  summary <- bind(lapply(split(ch,interaction(ch[key],drop=TRUE)),function(a){
    data.frame(a[1,key],runs=nrow(a),jointFraction=mean(a$joint),
               meanDeltaSize=mean(a$deltaSize),sdDeltaSize=sd(a$deltaSize),
               meanDeltaGini=mean(a$deltaGini),sdDeltaGini=sd(a$deltaGini))
  }))
  csv(summary,out("Replicates.csv"))
  saveRDS(list(d=d,L=L,Q=Q,E=E,label=label),out("tables.rds"))
  figures(d,L,Q,E,root,label)
  message("Completed: ",normalizePath(root))
}
main()
