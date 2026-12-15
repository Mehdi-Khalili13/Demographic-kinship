# Optional synthetic regression checks. Run in the directory containing IranKin.R.
# Load definitions without starting main().
code <- parse("IranKin.R")
stopifnot(identical(code[[length(code)]],quote(main())))
for(i in seq_len(length(code)-1L))eval(code[[i]])
tests()
temp <- tempfile("kin_check_")
dir.create(temp)
u <- list(y=1950,f=data.frame(Year=1950,Age=15:49,ASFR=.05),
          q=data.frame(Age=0:100,qx_F=.02,qx_M=.03))
prepare(list(u),temp,1,100)
stopifnot(file.exists(file.path(temp,"Iran.sup")))
d <- demoData()
z <- pedigree(d$p)(1200,1)
a <- grouped(z,reference(z))
a$stats$year <- 1980
a$lorenz$year <- 1980
add <- function(x)do.call(rbind,lapply(c("S11","S00","S01","S10","Slow"),
  function(s)data.frame(rbind(x,transform(x,year=2020)),scenario=s,seed=1,burn=100)))
D <- add(a$stats)
E <- effects(D)
stopifnot(all(E$combined==0,na.rm=TRUE))
D$total <- D$total+unname(c(S00=0,S01=1,S10=2,S11=4,Slow=3)[D$scenario])
delta <- subset(effects(D),metric=="total")
stopifnot(nrow(delta)>0,all(abs(delta$fertility-2.5)<1e-8),
          all(abs(delta$mortality-1.5)<1e-8),all(abs(delta$pathDifference-1)<1e-8))
figures(add(a$stats),add(a$lorenz),add(validate(d$p,1200,NULL,1980)),E,temp,"SYNTHETIC SCENARIO TEST")
message("Tests completed. Temporary output in ",temp)
