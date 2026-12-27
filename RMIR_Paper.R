# Sick-Pay Liability, Prevention Incentives, and the Design of Cost Sharing
# RStudio: run the whole file with Source. Data are embedded below.
# One-time setup for Excel: install.packages("openxlsx")
# After running: names(rmir$analyses), View(rmir$analyses$contracts)
# Tables: rmir$tables$Table_B3. Checks: rmir$checks.
rmir <- local({
  out <- file.path(getwd(), "RMIR_paper")
  format_figures <- "png"    # "png" (600 dpi) or "pdf" (vector)
  excel <- TRUE              

  if(excel && !requireNamespace("openxlsx", quietly=TRUE))
    stop("Run install.packages('openxlsx') once, or set excel <- FALSE.")
  stopifnot(format_figures %in% c("png","pdf"))
  dir.create(out,recursive=TRUE,showWarnings=FALSE)
  results <- list()
  keep <- function(name,x) {
    rownames(x) <- NULL
    results[[name]] <<- x
    invisible(x)
  }

# Iterate through parameter lists with the first parameter changing slowest.
grid <- function(.fun, ...) {
  pars <- expand.grid(rev(list(...)),stringsAsFactors=FALSE)
  do.call(rbind,lapply(seq_len(nrow(pars)),function(i)
    do.call(.fun,as.list(pars[i,,drop=FALSE]))))
}
near <- function(x,y) stopifnot(length(x)==length(y),max(abs(x-y))<1e-7)

# 1. Payment profiles (Sections 2-4, Appendix B.1)
# Monetary quantities are EUR per employee-year except where stated.
# D acts on the long component. I prevents a representative fraction phi.
H <- function(t,d=40,w=.15) 65*((1-w)*4*exp(-t/4)+w*d*exp(-t/d))
model <- function(w=.15,d=40,T=12,t=0,r=NULL,hold=FALSE) {
  tail <- function(a) H(a,60,w)
  if(is.null(r)) r <- 1-tail(16)/tail(T)
  if(hold) d <- 60-(60-d)*exp(t/60)
  stopifnot(all(d>0))
  q <- 65*w*exp(-t/60)
  G <- q*(60-d)
  saved <- function(a,s) {
    u <- max(a-t,0)
    G-(1-s)*q*(60*exp(-u/60)-d*exp(-u/d))
  }
  list(L=tail(0),A=tail(0)-tail(16),A1=tail(0)-(1-r)*tail(T),
       G=G,B=saved(16,0),C=saved(T,r),r=r)
}
base <- model()
L <- base$L
A <- base$A
B <- base$B
C <- base$C
G <- base$G
rho <- base$r
phi <- 195/L
m0 <- A/L
alt <- model(r=.10)
port <- c("none","I","D","ID")
benefit <- function(a,b,f) c(0,f*a,b,f*a+(1-f)*b)
choose_plan <- function(l,a,g,b,i=82,j=4,f=phi,V=0,mi=1,md=mi) {
  cost <- c(0,i,j,i+j-f*V)
  private <- benefit(a,b,f)-c(0,mi*i,md*j,mi*i+md*(j-f*V))
  k <- which.max(round(private,10))
  list(plan=port[k],W=benefit(l,g,f)[k]-cost[k])
}
exposure <- data.frame(T=c(16,12,12),share=c(0,rho,.1),
                       A=c(A,A,alt$A1),B=c(B,C,alt$C))
exposure$k <- phi*(exposure$A-exposure$B)
keep("exposure",exposure)
keep("Table_1",exposure)
lower <- function(day) pmax(rho,1-H(16,60)/H(day,60))
keep("cutoffs",data.frame(neutral_late_share=rho,
  renewal_late_share=1-(L-G-82/phi)/H(12),phi_for38_old=38/(A-B),
  phi_for38_new=38/(A-C),m_lower=C/G,m_upper=(A-C)/(L-G),
  m_delay7_lower=lower(7),m_robust=m0))
risk <- do.call(rbind,lapply(1:3,function(i){
  T <- exposure$T[i]; s <- exposure$share[i]
  d <- c(4,60); w <- c(.85,.15); h <- exp(-T/d)
  mu <- sum(w*d*(1-(1-s)*h))
  e2 <- sum(w*(2*d^2*(1-(1+T/d)*h)+2*s*d*(T+s*d)*h))
  variance <- 130^2*(e2-mu^2)
  data.frame(T,share=s,mean_per_spell=130*mu,SD_per_spell=sqrt(variance),
             variance_per_spell=variance)
}))
keep("risk",risk)
split <- grid(function(b){
  z <- choose_plan(L,A,G,b,155,180,mi=(A-C)/(L-G),md=C/G)
  data.frame(B=b,plan=z$plan,W=z$W)
},b=c(B,C))
near(split$W,c(40,15))
keep("separate_shares",split)
change <- function(w,d,r=NULL) {
  a <- model(w,d,r=r)
  100*((a$A1-a$C)/(a$A-a$B)-1)
}
root <- uniroot(function(d) change(.15,d,.1),c(40,50),tol=1e-10)$root
keep("additional_results",data.frame(break_even_days=root,
  reduction_365=1-exp(-365/120),half_response_365=.5*(1-exp(-365/30)),
  nonmonotone_saving_ratio=rho))

# 2. Integrate over program costs. At fixed I cost x, the employer takes D
# below the cutoff y. Integrate over y analytically, then over x at the
# breakpoints of the cutoff. Three Gauss nodes integrate degree <= 5 exactly.
population <- function(T,s,m,kind="flat",d=40,f=phi,q=1,K=390) {
  a <- L-(1-s)*H(T,60)
  b <- q*(a-H(0,d)+(1-s)*H(T,d))
  g <- q*9.75*(60-d)
  efficient <- m==0  # internal flag: maximize joint payoff directly
  z <- if(efficient) g else b
  h <- f*(if(efficient) L else a)
  if(efficient) m <- 1
  if(kind=="equal") {
    v <- c(0,h,z,h+(1-f)*z); u <- m*c(0,1,1,2)
    cross <- as.vector(outer(v,v,"-")/outer(u,u,"-"))
    knots <- sort(unique(c(0,K,cross[is.finite(cross)&cross>0&cross<K])))
    x <- head(knots,-1)+diff(knots)/2
    k <- vapply(x,function(t) which.max(v-u*t),integer(1))
    w <- diff(knots)/K
    I <- sum(w*(k %in% c(2,4))); D <- sum(w*(k>2))
    ID <- sum(w*(k==4)); cost <- sum(w*x*u[k])/m
  } else {
    X <- if(kind=="cheap_I") 100 else K
    Y <- if(kind=="asymmetric") 100 else K
    coef <- function(k) switch(kind,low=c(2/k,-2/k^2),high=c(0,2/k^2),c(1/k,0))
    ax <- coef(X); ay <- coef(Y)
    knots <- sort(unique(pmax(0,pmin(X,c(0,X,(h-f*z)/m,h/m,(h-z)/m+Y,(h-z)/m)))))
    half <- diff(knots)/2
    x <- rep(head(knots,-1)+half,each=3)+rep(half,each=3)*c(-sqrt(.6),0,sqrt(.6))
    w <- rep(half,each=3)*c(5,8,5)/9*(ax[1]+ax[2]*x)
    i <- h-m*x
    y <- pmin(Y,pmax(0,(z+pmax(0,i-f*z)-pmax(0,i))/m))
    pd <- ay[1]*y+ay[2]*y^2/2
    both <- pd*(i>f*z)
    pi_use <- (1-pd)*(i>0)+both
    I <- sum(w*pi_use); D <- sum(w*pd); ID <- sum(w*both)
    cost <- sum(w*(x*pi_use+ay[1]*y^2/2+ay[2]*y^3/3))
  }
  gross <- f*L*I+g*(D-f*ID)
  emp <- f*a*I+b*(D-f*ID)
  ins <- gross-emp-(1-m)*cost
  answer <- c(W=gross-cost,employer_net=emp-m*cost,insurer_net=ins,
    subsidy=(1-m)*cost,insurer_gross=gross-emp,shift_to_employer=a-A,
    use_I=I,use_D=D,use_both=ID,employer_vs_original_no_program=emp-m*cost-(a-A),
    insurer_vs_original_no_program=ins+a-A)
  if(efficient) answer[-1] <- NA_real_
  answer
}
profiles <- list(base=c(40,phi,1),phi05=c(40,.05,1),phi10=c(40,.1,1),
  phi15=c(40,.15,1),mild=c(50,phi,1),strong=c(30,phi,1),half_respond=c(20,phi,.5))
schedules <- list(original=c(16,0),neutral=c(12,rho),proposed=c(12,.1))
contracts <- grid(function(scenario,costs,schedule,m) {
  a <- profiles[[scenario]]; b <- schedules[[schedule]]
  z <- population(b[1],b[2],m,costs,a[1],a[2],a[3])
  data.frame(scenario,costs,schedule,m=if(m==0) "efficient" else as.character(m),
             as.list(z))
},scenario=names(profiles),costs=c("flat","low","high","equal","asymmetric","cheap_I"),
schedule=names(schedules),m=c(1,m0,0))
keep("contracts",contracts)
active <- subset(contracts,m!="efficient")
near(active$W,active$employer_net+active$insurer_net)
near(active$insurer_gross,active$insurer_net+active$subsidy)
keep("Table_2",subset(active,scenario=="base"&costs=="flat",
  select=c(schedule,m,employer_vs_original_no_program,insurer_vs_original_no_program,subsidy,W)))
diagW <- subset(active,scenario=="base"&costs=="equal"&m=="1")$W
keep("diagonal",data.frame(before=diagW[1],after=diagW[2],change=diff(diagW[1:2])))
keep("Table_B2",grid(function(test) {
  sc <- if(test %in% names(profiles)) test else "base"
  kind <- if(test %in% names(profiles)) "flat" else test
  z <- subset(active,scenario==sc & costs==kind)
  data.frame(test,timing_W=z$W[3]-z$W[1],subsidy_W=z$W[2]-z$W[1],
             subsidy_insurer=z$insurer_net[2]-z$insurer_net[1])
},test=c(names(profiles),"equal","cheap_I","asymmetric")))
rates <- (1:1000)/1000
curve_at <- function(T,s,kind="flat",f=phi,K=390) {
  t(vapply(rates,function(m) population(T,s,m,kind,f=f,K=K)[c(1,3)],numeric(2)))
}
original <- curve_at(16,0)
neutral <- curve_at(12,rho)
keep("shares",data.frame(m=rates,W_original=original[,1],W_neutral=neutral[,1],
    insurer_original=original[,2],insurer_neutral=neutral[,2]))
sensitivity <- grid(function(scenario) {
  K <- switch(scenario,wide=780,narrow=195,390)
  kind <- if(scenario=="cheap_I") "cheap_I" else "flat"
  f <- if(scenario=="phi05") .05 else phi
  vals <- if(scenario=="benchmark") neutral else curve_at(12,rho,kind,f,K)
  ref <- population(12,rho,m0,kind,f=f,K=K)
  i <- which.max(vals[,1]); j <- which.max(vals[,2])
  data.frame(scenario,K_I=if(kind=="cheap_I") 100 else K,K_D=K,phi=f,m_ref=m0,
      m_W=rates[i],W_peak=vals[i,1],W_ref=ref[1],W_gap=vals[i,1]-ref[1],
      m_P=rates[j],P_peak=vals[j,2],P_ref=ref[3],P_gap=vals[j,2]-ref[3])
},scenario=c("benchmark","wide","narrow","cheap_I","phi05"))
keep("rate_sensitivity",sensitivity)
keep("Table_B3",sensitivity[,c("scenario","m_W","W_gap","m_P","P_gap")])


# 3. Portfolio transitions and loss areas (Appendix B.2)
# Each row represents an affine function of (1, c_I, c_D).
pay <- function(i,d,f=phi) rbind(c(0,0,0),c(i,-1,0),c(d,0,-1),
                                c(i+(1-f)*d,-1,-1))
rect <- function(x,y=x) cbind(1,c(0,x,x,0),c(0,0,y,y))
# Intersection with a half-plane. Preserve vertex order.
clip <- function(P,h) {
  if(!nrow(P)) return(P)
  v <- drop(P%*%h)
  if(all(v>=0)) return(P)
  if(all(v<0)) return(P[FALSE,,drop=FALSE])
  ans <- list()
  for(i in seq_len(nrow(P))) {
    j <- i%%nrow(P)+1
    if(v[i]>=0) ans[[length(ans)+1]] <- P[i,]
    if((v[i]<0)!=(v[j]<0))
      ans[[length(ans)+1]] <- P[i,]+v[i]/(v[i]-v[j])*(P[j,]-P[i,])
  }
  do.call(rbind,ans)
}
region <- function(P,M,k) {
  for(j in (1:4)[-k]) P <- clip(P,M[k,]-M[j,])
  P
}
# Integrate the probability and first moments with a cubic triangle rule.
moments <- function(P,kind,K) {
  v <- numeric(3)
  if(nrow(P)<3) return(v)
  nodes <- rbind(rep(1/3,3),diag(3)*.4+.2)
  for(j in 3:nrow(P)) {
    triangle <- P[c(1,j-1,j),]
    pts <- nodes%*%triangle
    x <- pts[,2]/K; y <- pts[,3]/K
    density <- switch(kind,flat=1,low=4*(1-x)*(1-y),high=4*x*y)
    v <- v+colSums(pts*density*c(-27,25,25,25)/48)*abs(det(triangle))/(2*K^2)
  }
  v
}
regions <- function(a=base,m=1,kind="flat",K=390,f=phi) {
  old <- pay(f*a$A/m,a$B/m,f); new <- pay(f*a$A1/m,a$C/m,f)
  joint <- pay(f*a$L,a$G,f)
  P <- matrix(0,4,4,dimnames=list(port,port))
  z <- c(W0=0,W1=0,gain_pct=0,loss_pct=0,gross_gain=0,gross_loss=0)
  for(i in 1:4) {
    initial <- region(rect(K),old,i)
    for(j in 1:4) {
      area <- region(initial,new,j)
      v <- moments(area,kind,K)
      P[i,j] <- v[1]
      z[1:2] <- z[1:2]+drop(joint[c(i,j),]%*%v)
      if(i!=j) for(k in 1:2) {
        diff <- c(1,-1)[k]*(joint[j,]-joint[i,])
        part <- moments(clip(area,diff),kind,K)
        z[2+k] <- z[2+k]+100*part[1]
        z[4+k] <- z[4+k]+sum(diff*part)
      }
    }
  }
  near(sum(P),1); near(z[2]-z[1],z[5]-z[6])
  list(z=z,P=P)
}
P <- regions()$P
keep("transitions",data.frame(initial=port,share_pct=100*rowSums(P),100*P/rowSums(P)))
keep("replication_B1",grid(function(m,d) {
  data.frame(mean_after=d,m,as.list(regions(model(d=d),m)$z))
},m=c(1,.5),d=c(50,40,30)))
dist <- grid(function(rate,index) {
  kind <- c("flat","flat","flat","low","high")[index]
  K <- c(195,390,780,390,390)[index]
  a <- regions(model(r=rate),kind=kind,K=K)
  P <- a$P; z <- a$z
  data.frame(rate,density=kind,max=K,as.list(z),mean_change=z[2]-z[1],
    ID_pct=100*sum(P[4,]),exit_given_ID_pct=100*P[4,3]/sum(P[4,]),
    exit_given_I_or_ID_pct=100*sum(P[c(2,4),3])/sum(P[c(2,4),]),
    mean_loss_if_loss=100*z[6]/z[4])
},rate=c(rho,.1),index=1:5)
keep("distribution",dist)
keep("Table_B1",dist[1:5,c("density","max","exit_given_ID_pct","loss_pct","mean_change")])
fs <- c(0,.05,.1,.15,phi)
keep("phi",grid(function(f) {
  a <- regions(f=f); pr <- a$P
  data.frame(phi=f,k0=f*(A-B),k1=f*(A-C),as.list(a$z),
    ID_pct=100*sum(pr[4,]),exit_pct=if(f>0) 100*pr[4,3]/sum(pr[4,]) else NA)
},f=fs))
# Independent polygon check of the grid peaks and reference values.
for(k in 1:nrow(sensitivity)) {
  a <- sensitivity[k,]; f <- a$phi
  for(m in c(m0,a$m_W,a$m_P)) {
    priv <- pay(f*A/m,C/m,f); joint <- pay(f*L,G,f)
    val <- numeric(2)
    for(i in 1:4) {
      poly <- region(rect(a$K_I,a$K_D),priv,i)
      v <- moments(poly,"flat",1)/(a$K_I*a$K_D)
      val <- val+drop(rbind(joint[i,],joint[i,]-m*priv[i,])%*%v)
    }
    if(m==m0) near(val,c(a$W_ref,a$P_ref))
    if(m==a$m_W) near(val[1],a$W_peak)
    if(m==a$m_P) near(val[2],a$P_peak)
  }
}

# 4. Alternative technologies, renewal offers and timing
x <- phi*(A-C); u <- phi*(A-B); v <- phi*(L-G)-x
keep("offers",grid(function(kind,low){
  Fcost <- function(t) {
    t <- min(t,u)
    switch(kind,flat=t/u,low=t*(780-t)/(u*(780-u)),high=(t/u)^2)
  }
  paid <- Fcost(x+2)-Fcost(low); add <- Fcost(x+2)-Fcost(x)
  data.frame(density=kind,minimum_cost=low,paid_per1000=1000*paid,
    induced_per1000=1000*add,induced_pct=100*add/paid,net_per1000=1000*(add*v-2*paid))
},kind=c("flat","low","high"),low=c(0,60)))
keep("renewal",data.frame(cutoff_old=u,cutoff_new=x,insurer_saving=v,
  break_even_fraction=2/v,private_gain_exit=82-x,insurer_gain_with_offer=v-2))
keep("costs",grid(function(V,K){
  k <- x+phi*V+K
  data.frame(variable=V,fixed=4-V,real_exit_cost=K,cutoff=k,choice=if(k>82)"ID" else "D",
    joint_gain_retention_vs_exit=phi*(L-G+V)-82+K)
},V=0:4,K=c(0,.25,.5,1,1.5)))
sel <- grid(function(g){
  f <- (3-9*g)/3.4
  saving <- function(T,r) 65*(3.4*f*(1-(1-r)*exp(-T/4))+6*g*(1-(1-r)*exp(-T/40)))
  data.frame(short=f,long=g,k0=saving(16,0),k1=saving(12,rho),joint=195*(1-g))
},g=c(.15,phi,.30))
keep("selective",sel)
keep("selective_cutoffs",data.frame(long=sel$long,before=sel$k0/m0,after=sel$k1/m0,
    exit_payoff_difference_at_129=129-sel$joint))
keep("scenarios",grid(function(w,T,d,s,f){
  a <- model(w,d,T,r=if(s=="fixed10") .1 else NULL)
  old <- choose_plan(a$L,a$A,a$G,a$B,f=f)
  new <- choose_plan(a$L,a$A1,a$G,a$C,f=f)
  data.frame(long_share=w,cutoff=T,mean_after=d,schedule=s,rate=a$r,phi=f,
    A0=a$A,A1=a$A1,B0=a$B,B1=a$C,k0=f*(a$A-a$B),k1=f*(a$A1-a$C),
    pct_change=if(f>0) 100*((a$A1-a$C)/(a$A-a$B)-1) else NA,
    initial=old$plan,final=new$plan,delta_W=new$W-old$W)
},w=c(.05,.1,.15,.25,.35),T=c(7,10,12,14),d=c(60,50,40,30),s=c("neutral","fixed10"),f=fs))
keep("timing",grid(function(hold,t) {
  a <- model(t=t,hold=hold)
  o <- choose_plan(L,A,a$G,a$B); n <- choose_plan(L,A,a$G,a$C)
  data.frame(model=if(hold)"fixed_gain" else "fixed_hazard_after_start",
    delay=t,G=a$G,B0=a$B,B1=a$C,k0=phi*(A-a$B),k1=phi*(A-a$C),
    before=o$plan,after=n$plan,delta_W=n$W-o$W,max_D_given_I_before=(1-phi)*a$B)
},hold=c(FALSE,TRUE),t=c(0,3,7,10,12,14,16,28,49)))
keep("late",grid(function(fee,take,d,fixed) {
  a <- model(t=49,d=d)
  V <- .5*.15*exp(-49/60)*take*fee
  at <- function(b) choose_plan(L,A,a$G*take,b*take,j=fixed+V,V=V)
  o <- at(a$B); n <- at(a$C)
  data.frame(fee,take_up=take,residual_mean=d,fixed_cost=fixed,variable_cost=V,
    G=a$G*take,B1=a$C*take,max_fixed_given_I=(1-phi)*(a$C*take-V),
    before=o$plan,after=n$plan,delta_W=n$W-o$W)
},fee=c(53,78),take=c(.5,1),d=c(50,40,30),fixed=c(0,2,4)))


# 5. NAV 2026a (Diagnose, B8:Y9 and B11:Y19) and 2026b (Antall sykefraværstilfeller, Z4 and Z6:Z10).
# https://www.nav.no/_/attachment/download/0a9bb9ec-9026-4c3d-8c7f-7703783a011f:5b3c1288b58132325af038f43dafaca596d26a0c/Gjennomsnittlig%20varighet%20for%20avsluttede%20sykefrav%C3%A6rstilfeller.%20Etter%20fylke%20og%20diagnosegrupper.%20%C3%85r%20_2025.xlsx
means <- read.csv(check.names=FALSE,text="group,2002,2003,2004,2005,2006,2007,2008,2009,2010,2011,2012,2013,2014,2015,2016,2017,2018,2019,2020,2021,2022,2023,2024,2025
I alt,38.843049586538,40.9415459360871,43.8237975973848,37.7286318295382,38.7557250294834,37.4680965221504,38.5289446159528,39.708123333606,41.9404613169606,39.9507014272619,38.4924826453033,39.2176488207527,40.0665821281711,40.5385234803334,40.6573602330112,40.489358006565,39.8465606224132,39.5458206632156,41.6846457818848,39.2303120165822,32.8731624614515,38.1212547553651,40.98372642534,40.9645986131578
Allment og uspesifisert,30.287158372425,32.1961027912441,34.611193251677,31.4471656893182,34.2934940326017,35.388949065904,37.799595530499,39.4043463798647,42.8014081024453,40.767467939159,40.9915736680097,41.9952634984191,41.6221634067604,43.6587933534069,42.8613670746802,42.0923657145501,42.2401002265888,41.0668521407119,37.9364785366743,36.0833311889384,41.0157752279105,47.5768897109372,49.1781012514036,49.0316140192411
Andre lidelser,29.5373381018195,30.7867877269881,33.0343776013319,29.966424534722,30.1517856514797,30.5403995922245,31.0320669893951,33.4188450100859,33.5750534266226,33.2527271684752,33.1084222944782,33.3601091349747,33.223015108138,33.9325717901426,34.6910791493867,34.7703221259267,33.8815718928508,33.5171357195831,38.3562153368335,35.8386620441705,33.8428088642283,32.903277060576,32.8129330815059,33.1983506264989
Hjerte- og kar sykdommer,77.0026773761714,77.0138846035174,79.5023081275873,71.0074388636697,72.8298483985572,70.7898461457815,71.6733899048258,71.483509725034,70.2726293103448,66.4491498490386,63.3149654602192,65.7957620697121,63.8042465482678,64.2794605162497,63.3037850007035,63.2251139127275,62.6407778363498,61.4111367400047,68.282022898349,63.0046539923954,63.9600699322531,62.7694986072423,63.923246842138,62.8139325423939
Muskel-/skjelettlidelser,53.1465139635572,55.1709133962613,57.3156773370641,49.3999824359863,50.25523960955,48.2864727384214,49.0733049911319,52.6448487096169,52.5764257763434,51.4132653862286,49.3445675072769,49.9616594482651,50.2435043817413,52.1328513248847,53.0162528406307,52.3627800511393,52.8248219985269,51.3911666002281,57.1102697128863,54.3911219926133,54.050395852106,53.8990925565293,55.2709826020643,55.5613281766646
Psykiske lidelser,65.2046515863002,67.5671155107794,69.2589591900865,61.1788766704744,62.8513022449005,62.9872365065481,62.0711869966519,66.8320264613957,67.1962155443101,64.7863508938206,63.6386223330627,63.5723072994946,63.7605467172507,67.6359516125539,68.3603591552828,67.7738455919797,66.7640639052537,66.5438813645183,71.9638640553109,67.2689045128853,70.0425027147486,72.2154469517038,76.488741885267,76.4723250402453
Svangerskapssykdommer,48.9362716172666,53.9312835411371,54.6020410205103,51.8429827164157,53.3196660769191,52.9999835258068,53.6161521055749,55.3520023039379,53.9319530887506,52.4300106478827,52.613696819776,52.6597012362637,52.7908077702467,54.3555988218262,53.6960720299667,54.3372455652057,55.2797547057321,55.7859100270634,57.0432556432373,55.4995011525097,55.8985626872903,55.4444942849548,58.1697083239123,58.9453402483105
Sykdom i fordøyelsesorganene,21.6775497881242,24.5253800002434,25.2132355818777,23.6085591418868,22.8569538418511,22.7002281629851,22.1756977061835,24.1125537792237,22.6132794367941,23.1275518079728,22.5225813603318,23.362859922543,23.2708938455637,24.3922164657785,23.8536948641568,23.6551694879301,22.5876936690263,22.3728306452272,27.5544683957577,26.3648257404662,20.8588865145212,19.8223749660848,20.2460234190824,20.7187173771022
Sykdommer i luftveiene,10.2874630446487,10.5077378235586,11.4372819798133,10.1584394298795,10.336270329804,10.0349081863984,10.138701106298,9.984379564413,10.6001421560602,9.94178515927186,9.8170554818853,9.88695106997624,9.7494690790863,9.35117865984404,9.13675156374656,9.19640753442589,9.03239401374495,8.92184044905596,11.6738013230551,10.4199530862239,8.77035172294548,8.39907940028627,8.47441877040819,8.01757929619694
Sykdommer i nervesystemet,42.5961874560819,44.6706542661318,47.5744930387409,42.5374979635429,43.9708379475821,41.6428797568543,42.2721764385016,44.3999762237347,44.2759463336959,42.6409675094589,42.0583463845631,41.0953223694623,42.2657239610638,42.5266065131994,42.8274425462268,42.2495235902749,43.2806849434399,41.889299292555,45.5535869005613,43.1308444803846,41.7860025453873,40.9637671055515,42.2060320182962,42.5461303739408")
# https://www.nav.no/_/attachment/download/59a46c99-5b54-4b8d-b60f-ad3d9584c33c:3ebbaf21edc49586555d41e36b3607733cba9402/Varighet%20for%20avsluttede%20sykefrav%C3%A6r.%20Varighetsgruppe.%20%C3%85r_2025.xlsx
counts <- read.csv(check.names=FALSE,text="duration,count2025
I alt,1774535.0
16 dager og under,1141915.0
16 dager til 8 uker,317947
8 uker til 12 uker,75357
12 uker til 26 uker,117212
26 uker og over,122104")

M <- as.matrix(means[,-1])
N <- counts$count2025
stopifnot(all(colnames(M)==as.character(2002:2025)),sum(N[-1])==N[1])
labels <- c("National","General","Other","Cardiovascular","Musculoskeletal",
            "Mental","Pregnancy","Digestive","Respiratory","Nervous")
lambda <- c(1,.9,.8,.75,.7,.6,.5)
yrs <- sapply(lambda,function(l)rowSums(M>16+36/l))
colnames(yrs) <- paste0("years_",round(lambda*100))
mu <- M[,24]
nav <- data.frame(group=labels,mean2025=mu,
  threshold_lambda2025=ifelse(mu>16,36/(mu-16),NA),years_gt57=rowSums(M>57),yrs)
keep("NAV_sensitivity",nav)
keep("Table_C1",nav[c(6,4,7,5,1),c(1,2,5:8,10)])
near(yrs[6,c(4,6)],c(17,2))
# Only the five_bins construction is used for the national example in Section 5.
keep("national",grid(function(typ,case){
  if(typ=="original") {
    avg <- 41; w <- .64; weights <- c(.29,.07)
    days <- c((41-.64*12-.07*200)/.29,200)
  } else {
    avg <- M[1,24]; w <- N[2]/N[1]; weights <- N[3:6]/N[1]
    days <- c(30,70,120,(avg-12*w-sum(weights[1:3]*c(30,70,120)))/weights[4])
    stopifnot(days[4]>=182)
  }
  h <- if(case=="A") 0 else 2*w/3
  a <- 65*(12*w+16*(1-w)); b <- 26*(1-w+h)
  g <- 13*(sum(weights*(days-14))+2*h)
  neutral_rate <- 4*(1-w+h)/(avg-12+4*h)
  grid(function(s){
    aa <- if(is.na(s)) a else 65*(avg-(1-s)*(avg-12+4*h))
    bb <- if(is.na(s)) b else s*g
    z <- choose_plan(65*avg,aa,g,bb,205,4)
    data.frame(source=typ,case,top_days=tail(days,1),
      rate=if(is.na(s))"old" else as.character(s),A=aa,change_A=aa-a,
      B=bb,k=phi*(aa-bb),choice=z$plan,W=z$W)
  },s=c(NA,neutral_rate,.1))
},typ=c("original","five_bins"),case=c("A","B")))

# 6. Appendix A. Direct feasibility check by half-plane intersection.
# Each strict inequality is tightened by epsilon, including the loss itself.
# Above the stand-alone payoff cutoff a program is never chosen. A rectangle
# just beyond both cutoffs therefore covers every possible switching pattern.
test_bounds <- function(g,b,c1,md,V=0,mi=md,split=FALSE) {
  z <- b/md-V; Z <- c1/md-V; h <- phi*L; q <- phi*A/mi
  old <- pay(q,z); new <- pay(q,Z); joint <- pay(h,g-V)
  if(split) {
    old <- pay(phi*A,b); new <- pay(phi*A,c1)
    old[,2:3] <- sweep(old[,2:3],2,c(mi,md),"*")
    new[,2:3] <- sweep(new[,2:3],2,c(mi,md),"*")
    safe <- md>=c1/g-1e-10 && mi<=(A-c1)/(L-g)+1e-10 &&
      g-Z>=h-q-1e-10
  } else {
    safe <- Z<=0 || (Z<=g-V+1e-10 &&
      (if(z>1e-10) q-phi*Z>=h-phi*(g-V)-1e-10 else g-V-Z>=h-q-1e-10))
  }
  eps <- c(1e-7,0,0)
  wins <- function(P,M,i) {
    for(j in (1:4)[-i]) P <- clip(P,M[i,]-M[j,]-eps*(j<i))
    P
  }
  observed <- TRUE
  for(i in 1:4) {
    P <- wins(rect(q+1,max(Z,0)+1),old,i)
    if(!nrow(P)) next
    for(j in (1:4)[-i]) {
      Q <- wins(P,new,j)
      if(nrow(clip(Q,joint[i,]-joint[j,]-eps))) observed <- FALSE
    }
  }
  stopifnot(safe==observed)
  data.frame(G=g,B=b,B_new=c1,m_I=mi,m_D=md,V,split,prediction=safe,verified=observed)
}
profiles_check <- c(lapply(c(30,40,50),function(d) model(d=d)),
                     lapply(c(5,50,195),function(g) list(G=g,B=0,C=rho*g)))
tests <- list()
for(a in profiles_check) {
  g <- a$G; b <- a$B; c1 <- a$C
  for(md in c(.05,rho,.15,.3,m0,.5,.75,1,c1/g,(A-c1)/(L-g))) {
    for(V in sort(unique(c(0,4,b/md,(b+c1)/(2*md),c1/md,c1/md+1))))
      tests[[length(tests)+1]] <- test_bounds(g,b,c1,md,V)
  }
  if(b>0) for(mi in c(.05,.25,m0,.46,.48,.5,(A-c1)/(L-g),.8,1))
    for(md in c(.01,c1/g,c1/g+.001,c1/g+.005,.13,.2,m0,.8,1))
      tests[[length(tests)+1]] <- test_bounds(g,b,c1,md,mi=mi,split=TRUE)
}
checks <- do.call(rbind,tests)
stopifnot(sum(checks$split)==243,sum(!checks$split)==330)
keep("bounds_checks",checks)


# 7. Six manuscript tables. Keep numeric cells at full precision.
tables <- results[c("Table_1","Table_2","Table_B1","Table_B2","Table_B3","Table_C1")]
tables$Table_1$T <- paste(tables$Table_1$T,"days")
tables$Table_2$schedule <- c(original="16 days, then 0%",neutral="12 days, then 7.724%",
                             proposed="12 days, then 10%")[tables$Table_2$schedule]
tables$Table_2$m <- as.numeric(tables$Table_2$m)
tables$Table_B1$density <- c(flat="Uniform",low="Decreasing",high="Increasing")[tables$Table_B1$density]
tables$Table_B1[3:4] <- tables$Table_B1[3:4]/100
tables$Table_B2$test <- c("Benchmark","Prevention averts 5%","Prevention averts 10%",
  "Prevention averts 15%","Long mean falls to 50 days","Long mean falls to 30 days",
  "Half respond to D","Identical costs","Prevention costs up to EUR 100","D costs up to EUR 100")
tables$Table_B3$scenario <- c("Both costs EUR 0–390","Both costs EUR 0–780",
  "Both costs EUR 0–195","Prevention EUR 0–100","Prevention averts 5%")
tables$Table_C1$group <- c("Mental disorders","Cardiovascular","Pregnancy-related",
                           "Musculoskeletal","All diagnoses")
headers <- list(
  c("Full liability","Later share","Baseline","D alone","Add I to D"),
  c("Liability schedule","Employer share","Employer net","Insurer net","Subsidy","Joint surplus"),
  c("Density","Cost limit","Exit given both","Loss overall","Mean change"),
  c("Assumption","Timing only","Subsidy only","Insurer gain"),
  c("Assumption","Best m for surplus","Surplus gap","Best m for insurer","Insurer gap"),
  c("Diagnosis group","2025 mean","100%","90%","80%","75%","60%"))
for(i in seq_along(tables)) names(tables[[i]]) <- headers[[i]]

write_tables <- function(tables) {
  wb <- openxlsx::createWorkbook(creator="RMIR")
  titles <- c("Employer payments and savings","Financial returns by contract",
    "Program costs and portfolio changes","Changes from the original contract",
    "Employer contributions under the neutral schedule","Years above the duration threshold, 2002–2025")
  notes <- c("EUR per employee-year. I denotes prevention and D denotes earlier return.",
    "EUR per employee-year relative to the original schedule without programs. Insurer net includes subsidies.",
    "Exit is conditional on initial use of both programs. Mean change is in EUR per employee-year.",
    "EUR per employee-year. The first two estimates measure joint surplus. The last measures the insurer’s gain from reimbursement.",
    "Gaps are EUR per employee-year relative to the baseline employer share. The grid step is 0.1 percentage point.",
    "Mean duration in days. Percentages indicate the relative daily benefit after day 16.")
  money <- '"€"#,##0.00;[Red]-"€"#,##0.00'
  formats <- list(c("0.000%",rep(money,3)),c("0.00%",rep(money,4)),
    c('"€"0',"0.00%","0.00000%",money),rep(money,3),
    c("0.0%",money,"0.0%",money),c("0.00",rep("0",5)))
  widths <- list(c(27,18,18,18,18),c(27,19,17,17,15,17),c(24,16,20,19,19),
    c(39,20,20,20),c(30,22,18,22,18),c(28,16,12,12,12,12,12))
  style <- openxlsx::createStyle
  for(i in seq_along(tables)) {
    sheet <- sub("_"," ",names(tables)[i])
    d <- tables[[i]]
    openxlsx::addWorksheet(wb,sheet,gridLines=FALSE)
    cols <- seq_len(ncol(d)); rows <- seq_len(nrow(d))+3
    put <- function(s,r,c=cols)
      openxlsx::addStyle(wb,sheet,s,rows=r,cols=c,gridExpand=TRUE,stack=TRUE)
    for(r in c(1,max(rows)+2)) {
      openxlsx::mergeCells(wb,sheet,cols=cols,rows=r)
      openxlsx::writeData(wb,sheet,if(r==1) paste0(sheet,". ",titles[i]) else notes[i],startRow=r)
      openxlsx::setRowHeights(wb,sheet,rows=r,heights=32)
      put(style(fontSize=if(r==1) 14 else 10,fontColour=if(r==1)"#1C3654" else "#485464",
                valign="center",wrapText=TRUE),r)
    }
    openxlsx::setColWidths(wb,sheet,cols=cols,widths=widths[[i]])
    openxlsx::writeData(wb,sheet,d,startRow=3)
    put(style(fgFill="#E7EDF3",textDecoration="bold",valign="center"),3)
    put(style(halign="right"),3,cols[-1])
    put(style(fgFill="#F5F7F9"),rows[seq_along(rows)%%2==0])
    put(style(valign="center"),rows)
    for(j in cols[-1]) put(style(numFmt=formats[[i]][j-1]),rows,j)
    openxlsx::setRowHeights(wb,sheet,rows=c(3,rows),heights=23)
  }
  # No sheet contains drawings. Remove unused placeholder references.
  wb$worksheets_rels <- lapply(wb$worksheets_rels, function(rel)
    rel[!grepl("relationships/(drawing|vmlDrawing)",rel)])
  openxlsx::saveWorkbook(wb,file.path(out,"Tables.xlsx"),overwrite=TRUE)
}
if(excel) write_tables(tables)

# 8. Figure data and rendering

day <- seq(0,20,by=.05)
limits <- data.frame(day,minimum_pct=100*lower(day),maximum_pct=100*m0)
keep("range",limits)
durations <- seq(30,60,by=.1)
mix <- c(.05,.15,.35)
fig2 <- do.call(rbind,lapply(mix,function(w)
  data.frame(long_share=w,days=durations,neutral=change(w,durations),
             fixed10=change(w,durations,.1))))
keep("Figure_2_data",fig2)
ink <- "#202020"
blue <- "#214F85"
red <- "#AA3641"
pct <- function(x) sprintf("%.2f%%",100*x)
figure <- function(id,width,height,draw) {
  path <- file.path(out,paste0("Figure_",id,".",format_figures))
  if(format_figures=="pdf") {
    if(capabilities("cairo")) cairo_pdf(path,width=width,height=height,pointsize=10)
    else pdf(path,width=width,height=height,pointsize=10,useDingbats=FALSE)
  } else png(path,width=width,height=height,units="in",res=600,pointsize=10)
  on.exit(dev.off())
  par(family="sans",col=ink,col.axis=ink,col.lab=ink,col.main=ink,fg=ink,
      xaxs="i",yaxs="i",mgp=c(2,.55,0),tcl=-.2,las=1)
  draw()
}
axes <- function(xs,ys,ylabels=TRUE) {
  abline(h=ys,col="#E8E8E8",lwd=.75)
  axis(1,at=xs,lwd=.8,cex.axis=.95)
  if(ylabels) segments(par("usr")[1],par("usr")[3],par("usr")[1],par("usr")[4],lwd=.8)
  if(ylabels) axis(2,at=ys,lwd=.8,cex.axis=.95)
}
key <- function(labels,cols,types) {
  par(fig=c(0,1,0,1),mar=rep(0,4),oma=rep(0,4),new=TRUE)
  plot.new()
  legend("bottom",labels,horiz=TRUE,bty="n",lwd=2,lty=types,col=cols,
         seg.len=2.7,cex=.96)
}
figure(1,7.2,3.55,function(){
  par(mar=c(3.35,3.9,2.1,1.15))
  plot.new(); plot.window(c(0,20),c(0,50))
  axes(c(0,4,7,10,12,16,20),seq(0,50,10))
  polygon(c(day,rev(day)),c(limits$minimum_pct,rev(limits$maximum_pct)),
          col="#DFDFDF",border=NA)
  lines(day,limits$minimum_pct,lwd=1.8,col="black")
  abline(h=100*m0,lwd=1.55,col="black")
  text(19.8,46.6,pct(m0),adj=1)
  for(t in c(7,12)) {
    y <- 100*lower(t)
    segments(t,0,t,y,lty=3,col="#505050")
    points(t,y,pch=16,cex=.8)
    text(t-.25,y-2.7,pct(lower(t)),adj=1)
  }
  title(main="Employer contributions that preserve joint surplus",line=.55,font.main=1,cex.main=1.1)
  title(xlab="Earliest effect (days)")
  mtext("Employer share of program costs (%)",side=2,line=2.35,las=0)
})
figure(2,8.2,3.65,function(){
  par(mfrow=c(1,3),oma=c(3.9,2,0,0),mar=c(1.95,1.9,2.25,.85),cex=1)
  for(w in mix) {
    z <- fig2[fig2$long_share==w,]
    plot.new(); plot.window(c(29,61),c(-8,8))
    axes(seq(30,60,10),seq(-6,6,3),w==mix[1])
    abline(h=0,col="#747474",lwd=.85)
    lines(z$days,z$neutral,col=blue,lwd=2.15)
    lines(z$days,z$fixed10,col=red,lty=2,lwd=2.15)
    title(main=sprintf("Long component (%.0f%%)",100*w),line=.55,cex.main=1.06,font.main=1)
  }
  mtext("Change in renewal cutoff (%)",2,outer=TRUE,line=.3,las=0)
  mtext("Mean duration after intervention, long component (days)",1,outer=TRUE,line=.32)
  key(c("Cost-neutral","Fixed 10%"),c(blue,red),1:2)
})
figure(3,7.8,3.75,function(){
  par(mfrow=c(1,2),oma=c(3.9,2,0,0),mar=c(1.95,2.3,2.25,1),cex=1)
  for(j in 1:2) {
    plot.new(); plot.window(c(30,70),if(j==1)c(40,70) else c(10,48))
    axes(seq(30,70,10),if(j==1)seq(40,70,5) else seq(10,40,10))
    abline(v=100*m0,lty=3,lwd=1.5,col="#505050")
    lines(100*rates,original[,j],col=red,lty=2,lwd=2.1)
    lines(100*rates,neutral[,j],col=blue,lwd=2.1)
    i <- which.max(neutral[,j])
    points(100*rates[i],neutral[i,j],pch=16,cex=.85,col=blue)
    text(100*rates[i]+if(j==1)-.75 else .75,neutral[i,j]+1.85,
         sprintf("%.1f%%",100*rates[i]),adj=if(j==1)1 else 0,col=blue)
    title(main=c("Joint surplus","Insurer net return")[j],line=.55,cex.main=1.1,font.main=1)
  }
  mtext("EUR per employee-year",2,line=.45,outer=TRUE,las=0)
  mtext("Employer share of program costs (%)",1,outer=TRUE,line=.32)
  key(c("Neutral reform","Original schedule",paste0("Baseline share (",pct(m0),")")),
      c(blue,red,"#505050"),1:3)
})

# Sanity checks against published rounded results. No result file is read.
near(round(sensitivity$W_gap,2),c(.49,.45,32.63,16.64,15.37))
near(round(sensitivity$P_gap,2),c(.66,.18,3.09,15.89,11.92))
near(round(dist$loss_pct[2],5),.01137)
near(round(dist$mean_change[2],2),4.73)
near(round(contracts$W[1:9],2),c(37.11,55.91,88.33,41.84,64.50,88.33,44.29,67.28,88.33))

message("Output folder: ",normalizePath(out))
message("Six tables in rmir$tables. Additional results in rmir$analyses.")
list(tables=tables,analyses=results[setdiff(names(results),c(names(tables),"bounds_checks"))],
     checks=checks,folder=normalizePath(out))
})
