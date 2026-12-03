# Trial-based cost-effectiveness simulator, teaching edition 1.3
# Original app concept: Tobias Niedermaier (2025); statistical redesign (2026).
# Run: shiny::runApp('path/to/ceac_simulator')
# Self-tests: Rscript app.R --test (base R only)

# ---- Statistical engine (base R; no Shiny dependencies) -------------------
check <- function(ok, msg) { if (!isTRUE(ok)) stop(msg, call. = FALSE) }
is_num <- function(x) is.numeric(x) && length(x) == 1L && is.finite(x)
arm <- function(n=200, me=.5, se=.15, mc=500, sc=500, rho=0) {
  list(n=n, me=me, se=se, mc=mc, sc=sc, rho=rho)
}
settings <- function(a=arm(), b=arm(), B=10000, seed=1234,
                     mode='repeat', edist='normal') {
  list(a=a,b=b,B=B,seed=seed,mode=mode,edist=edist)
}
beta_par <- function(mu, sd) {
  k <- mu*(1-mu)/sd^2 - 1
  c(shape1=mu*k, shape2=(1-mu)*k)
}
# The upper bound is attained only by a two-point distribution, not a proper Beta.
beta_sd_limit <- function(mu) sqrt(mu*(1-mu))
# The UI uses hundredths. Stay strictly below the theoretical bound, even
# when the bound itself is on the grid (e.g. mean .5, SD .5).
beta_sd_ui_max <- function(mu) {
  check(is_num(mu) && mu>=0 && mu<=1, 'Beta mean outside [0,1].')
  max(0,floor((beta_sd_limit(mu)-1e-12)*100)/100)
}
normalize_beta_arm <- function(a) {
  if(is_num(a$me)) a$me <- min(1,max(0,a$me))
  if(is_num(a$me) && is_num(a$se)) a$se <- min(beta_sd_ui_max(a$me),max(0,a$se))
  # A constant outcome cannot have a correlation with another variable.
  if(is_num(a$se) && a$se==0) a$rho <- 0
  a
}
beta_input_message <- function(mu, sd) {
  if(!is_num(mu) || !is_num(sd)) return('Enter finite QALY mean and SD.')
  if(mu<0 || mu>1) return('Beta mean must lie between 0 and 1.')
  if(sd<0) return('SD must be nonnegative.')
  if(mu==0 || mu==1) return(if(sd==0) NULL else 'At mean 0 or 1, SD must be zero (constant outcome).')
  if(sd==0 || sd^2<mu*(1-mu)) return(NULL)
  sprintf('With mean %.6g, a proper Beta requires SD strictly below %.8g; entered SD = %.6g. Reduce SD or select Normal (unbounded QALYs).',mu,beta_sd_limit(mu),sd)
}
gamma_par <- function(mu, sd) c(shape=(mu/sd)^2, rate=mu/sd^2)
validate_settings <- function(p) {
  check(p$mode %in% c('repeat','bootstrap'), 'Invalid simulation mode.')
  check(p$edist %in% c('normal','beta'), 'Invalid effect distribution.')
  check(is_num(p$B) && p$B == floor(p$B) && p$B >= 100 && p$B <= 50000,
        'Replicates must be an integer from 100 to 50,000.')
  check(is.null(p$seed) || (is_num(p$seed) && p$seed == floor(p$seed) && p$seed >= 0 && p$seed <= 2147483647),
        'Fixed seed must be an integer from 0 to 2,147,483,647.')
  for (i in c('a','b')) {
    a <- p[[i]]; prefix <- if(i=='a') 'Strategy 1: ' else 'Strategy 2: '
    check(all(vapply(a,is_num,logical(1))), paste0(prefix,'all inputs must be finite numbers.'))
    check(a$n == floor(a$n) && a$n >= 2 && a$n <= 5000, paste0(prefix,'n must be an integer from 2 to 5,000.'))
    check(a$se >= 0 && a$sc >= 0 && a$mc >= 0, paste0(prefix,'SDs and mean costs cannot be negative.'))
    check(abs(a$me)<=1e6 && a$se<=1e6 && a$mc<=1e12 && a$sc<=1e12,paste0(prefix,'inputs exceed numerical safety limits.'))
    check(a$mc > 0 || a$sc == 0, paste0(prefix,'zero mean costs require zero SD.'))
    check(abs(a$rho) <= .99, paste0(prefix,'latent correlation must lie between -0.99 and 0.99.'))
    if(p$edist=='beta') {
      msg <- beta_input_message(a$me,a$se)
      check(is.null(msg),paste0(prefix,msg))
      if(a$se > 0) check(all(is.finite(beta_par(a$me,a$se))) && all(beta_par(a$me,a$se)>0), paste0(prefix,'invalid Beta parameters.'))
    }
    if(a$sc>0) {
      g<-gamma_par(a$mc,a$sc); check(all(is.finite(g)) && all(g>0) && g[1]>=.01 && g[1]<=1e10, paste0(prefix,'Gamma shape must be between 0.01 and 1e10 for stable numerical simulation.'))
    }
    check(a$rho == 0 || (a$se>0 && a$sc>0), paste0(prefix,'correlation is undefined for a constant variable; set latent correlation to zero.'))
  }
  work <- sum(vapply(list(p$a,p$b), function(a) if(p$mode=='bootstrap' || !exact_arm(a,p$edist)) a$n*p$B else 0, numeric(1)))
  check(work <= 20000000, 'This setting needs over 20 million patient draws/resampling indices. Reduce n or replicates.')
  invisible(p)
}
exact_arm <- function(a,edist) (a$rho==0 && (edist=='normal' || a$se==0))
clip_u <- function(u) pmin(1-1e-15,pmax(1e-15,u))
# Draw paired patients from a Gaussian copula. rho is latent, not Pearson rho.
patients <- function(a, m, edist) {
  z1 <- rnorm(m); z2 <- a$rho*z1 + sqrt(1-a$rho^2)*rnorm(m)
  e <- if(a$se==0) rep(a$me,m) else if(edist=='normal') a$me+a$se*z1 else {
    q <- beta_par(a$me,a$se); qbeta(clip_u(pnorm(z1)),q[1],q[2])
  }
  c <- if(a$sc==0) rep(a$mc,m) else {
    q <- gamma_par(a$mc,a$sc); qgamma(clip_u(pnorm(z2)),shape=q[1],rate=q[2])
  }
  list(e=e,c=c)
}
# Exact sampling distributions for independent Normal effects and Gamma costs.
# Otherwise simulate paired patients, in bounded-memory chunks.
repeated_arm <- function(a,B,edist,progress=function(done) NULL) {
  progress(0)
  if(exact_arm(a,edist)) {
    e <- if(a$se==0) rep(a$me,B) else rnorm(B,a$me,a$se/sqrt(a$n))
    c <- if(a$sc==0) rep(a$mc,B) else {
      q <- gamma_par(a$mc,a$sc); rgamma(B,shape=a$n*q[1],rate=a$n*q[2])
    }
    progress(B)
    return(list(e=e,c=c,trial=NULL,method='Exact marginal sampling',pearson=if(a$se*a$sc>0) 0 else NA_real_))
  }
  e <- c <- numeric(B); accum <- numeric(6)
  chunk <- max(1L,min(250L,floor(200000/a$n)))
  for(start in seq.int(1L,B,by=chunk)) {
    j <- start:min(B,start+chunk-1L); d <- patients(a,a$n*length(j),edist)
    e[j] <- colMeans(matrix(d$e,nrow=a$n)); c[j] <- colMeans(matrix(d$c,nrow=a$n))
    # Standardize around known population moments for stable pooled correlation.
    if(a$se>0 && a$sc>0) {
      x <- (d$e-a$me)/a$se; y <- (d$c-a$mc)/a$sc
      accum <- accum + c(length(x),sum(x),sum(y),sum(x*x),sum(y*y),sum(x*y))
    }
    progress(tail(j,1L))
  }
  k <- accum[1]; r <- if(k>0) (accum[6]-accum[2]*accum[3]/k)/sqrt((accum[4]-accum[2]^2/k)*(accum[5]-accum[3]^2/k)) else NA_real_
  list(e=e,c=c,trial=NULL,method='Paired patient simulation',pearson=r)
}
# Resample rows jointly within each arm; never resample costs and effects separately.
bootstrap_means <- function(d,B,progress=function(done) NULL) {
  progress(0)
  n <- length(d$e); e <- c <- numeric(B)
  chunk <- max(1L,min(250L,floor(200000/n)))
  for(start in seq.int(1L,B,by=chunk)) {
    j <- start:min(B,start+chunk-1L)
    idx <- sample.int(n,n*length(j),replace=TRUE)
    e[j] <- colMeans(matrix(d$e[idx],nrow=n)); c[j] <- colMeans(matrix(d$c[idx],nrow=n))
    progress(tail(j,1L))
  }
  list(e=e,c=c)
}
bootstrap_arm <- function(d,B,progress=function(done) NULL) {
  m <- bootstrap_means(d,B,progress)
  r <- if(sd(d$e)>0 && sd(d$c)>0) cor(d$e,d$c) else NA_real_
  list(e=m$e,c=m$c,trial=d,method='Within-arm paired bootstrap',pearson=r)
}
# Preserve host RNG state; all outputs belong to one immutable simulation snapshot.
with_seed <- function(seed, fun) {
  had <- exists('.Random.seed',envir=.GlobalEnv,inherits=FALSE)
  if(had) old <- get('.Random.seed',envir=.GlobalEnv,inherits=FALSE)
  oldkind <- RNGkind()
  on.exit({do.call(RNGkind,as.list(oldkind)); if(had) assign('.Random.seed',old,envir=.GlobalEnv) else if(exists('.Random.seed',envir=.GlobalEnv,inherits=FALSE)) rm('.Random.seed',envir=.GlobalEnv)},add=TRUE)
  set.seed(seed,kind='Mersenne-Twister',normal.kind='Inversion',sample.kind='Rejection'); fun()
}
normalize_seed <- function(x) {
  if(!is_num(x)) return(1234)
  min(2147483647,max(0,floor(x)))
}
simulate <- function(p,progress=function(value,detail) NULL) {
  validate_settings(p)
  # Draw a new seed only for an unseeded run, then record it for reproduction.
  # A fixed run preserves the host RNG state; a fresh run advances it once.
  used_seed <- if(is.null(p$seed)) sample.int(2147483647L,1L) else p$seed
  # Work-weighted progress: count patient draws / resampling indices, or exact
  # marginal replicates. This measures completed work, not wall-clock time.
  weights <- vapply(list(p$a,p$b),function(a) if(p$mode=='repeat' && exact_arm(a,p$edist)) 1 else a$n,numeric(1))
  weights <- weights/sum(weights)
  phase <- function(i) {
    offset <- if(i==1) 0 else weights[1]
    force(i); force(offset)
    function(done) progress(.02+.96*(offset+weights[i]*done/p$B),
      sprintf('Strategy %d: %s / %s replicates completed',i,format(done,big.mark=',',scientific=FALSE,trim=TRUE),format(p$B,big.mark=',',scientific=FALSE,trim=TRUE)))
  }
  progress(0,'Preparing simulation')
  with_seed(used_seed,function() {
    if(p$mode=='repeat') {
      a <- repeated_arm(p$a,p$B,p$edist,phase(1)); b <- repeated_arm(p$b,p$B,p$edist,phase(2))
    } else {
      # Both trial arms are generated before resampling: changing B cannot change the observed trial.
      progress(.01,'Generating the two observed trial arms')
      d1 <- patients(p$a,p$a$n,p$edist); d2 <- patients(p$b,p$b$n,p$edist)
      a <- bootstrap_arm(d1,p$B,phase(1)); b <- bootstrap_arm(d2,p$B,phase(2))
    }
    progress(.99,'Checking and assembling results')
    d <- data.frame(e1=a$e,c1=a$c,e2=b$e,c2=b$c)
    d$de <- d$e2-d$e1; d$dc <- d$c2-d$c1
    check(all(is.finite(as.matrix(d))), 'Simulation produced non-finite results; revise input values.')
    truth <- c(de=p$b$me-p$a$me,dc=p$b$mc-p$a$mc)
    point <- if(p$mode=='bootstrap') c(de=mean(b$trial$e)-mean(a$trial$e),dc=mean(b$trial$c)-mean(a$trial$c)) else truth
    result <- list(p=p,used_seed=used_seed,a=a,b=b,d=d,truth=truth,point=point)
    progress(1,'Simulation complete')
    result
  })
}
nb <- function(de,dc,w) {
  x <- w*de; z <- x-dc
  # Treat differences indistinguishable from zero at floating-point precision as ties.
  z[abs(z)<=16*.Machine$double.eps*(abs(x)+abs(dc))] <- 0
  z
}
ce_fraction <- function(de,dc,w) vapply(w,function(x) mean(nb(de,dc,x)>0),numeric(1))
tie_fraction <- function(de,dc,w) vapply(w,function(x) mean(nb(de,dc,x)==0),numeric(1))
# Choose the visible range from decision-switch thresholds, not from an
# ICER-based decision rule. Thresholds exist only when dc/de is positive.
# The 95th percentile of positive finite crossings avoids extreme tails;
# if crossings affect <1% of replicates, use a robust cost/effect scale.
# This is a display heuristic, not a statistical confidence bound.
nice_wtp_max <- function(x) {
  x <- min(1e8,max(.01,x))
  base <- 10^floor(log10(x)); m <- c(1,2,2.5,5,10)*base
  min(1e8,max(.01,min(m[m>=x*(1-1e-12)])))
}
auto_wtp_max <- function(de,dc) {
  ii <- de!=0 & dc!=0 & sign(de)==sign(dc)
  crossing <- dc[ii]/de[ii]
  crossing <- crossing[is.finite(crossing) & crossing>0]
  if(length(crossing)>=max(1,ceiling(.01*length(de)))) {
    target <- 1.1*as.numeric(quantile(crossing,.95,names=FALSE))
  } else {
    es <- median(abs(de)); cs <- median(abs(dc))
    target <- if(es>0 && cs>0) 2*cs/es else 1000
  }
  nice_wtp_max(target)
}
wtp_step <- function(mx) max(.0001,10^floor(log10(mx/100)))
wtp_value <- function(value,mx) {
  if(!is_num(value) || value<0 || value>mx) return(round((mx/2)/wtp_step(mx))*wtp_step(mx))
  value
}
# The grid includes the exact current WTP even if it is not a grid point.
make_curve <- function(de,dc,mx,selected) {
  g <- sort(unique(c(seq(0,mx,length.out=401),selected)))
  p2 <- ce_fraction(de,dc,g); ties <- tie_fraction(de,dc,g)
  data.frame(w=g,p2=p2,p1=pmax(0,1-p2-ties),ties=ties)
}
quadrant <- function(de,dc) ifelse(de>0 & dc>0,'NE: more effective, more costly',ifelse(de>0 & dc<0,'SE: dominant',ifelse(de<0 & dc>0,'NW: dominated',ifelse(de<0 & dc<0,'SW: less effective, less costly','On an axis'))))
icer_label <- function(de,dc) {
  ifelse(de==0 & dc==0,'Equal costs and effects',
  ifelse(de==0,ifelse(dc<0,'Cost-saving; equal effects','More costly; equal effects'),
  ifelse(de>=0 & dc<=0,'Dominant',ifelse(de<=0 & dc>=0,'Dominated',
  paste0(format(round(dc/ifelse(de==0,NA_real_,de),2),trim=TRUE,scientific=FALSE,big.mark=','),' EUR/QALY',ifelse(de<0,' (SW)',' (NE)'))))))
}
ci <- function(x) as.numeric(quantile(x,c(.025,.975),names=FALSE))
# No posterior probability is implied by a bootstrap proportion.
mode_label <- function(s) if(s$p$mode=='repeat') 'Repeated trials' else 'Bootstrap of one trial'
scenarios <- list(
  identical=list(label='Identical strategies',a=arm(),b=arm(),note='With continuous differences, the repeated-trial curve is 50% in expectation at every WTP. A particular bootstrap curve need not be.'),
  dominant=list(label='Dominant strategy',a=arm(),b=arm(me=.65,mc=300),note='Strategy 2 is truly more effective and less costly. Most estimates should lie in the southeast quadrant.'),
  dominated=list(label='Dominated strategy',a=arm(),b=arm(me=.35,mc=750),note='Strategy 2 is truly less effective and more costly. A negative ICER is not proof of cost-effectiveness.'),
  ne=list(label='More effective, more costly',a=arm(),b=arm(me=.55,mc=1000),note='The true break-even threshold is EUR 10,000/QALY. Examine the change in decisions around that threshold.'),
  sw=list(label='Less effective, less costly',a=arm(),b=arm(me=.45,mc=250),note='The true break-even threshold is EUR 5,000/QALY. Increasing WTP makes this strategy less attractive.'),
  small=list(label='Impact of sample size',a=arm(n=25),b=arm(n=25,me=.53,mc=800),note='Compare n=25 with n=100 and n=400. Standard errors shrink with the square root of n; true differences stay fixed.'),
  corr=list(label='Impact of correlation',a=arm(rho=.75),b=arm(me=.53,mc=800,rho=.75),note='Compare latent correlations +0.75, 0 and -0.75 in both arms. Positive covariance can reduce INMB variance for positive WTP.'),
  skew=list(label='Skewed costs',a=arm(n=10,sc=1500),b=arm(n=10,me=.55,mc=800,sc=2000),note='Small Gamma shape means strongly skewed costs. Increase n and observe how the sampling distributions become less skewed.'),
  ties=list(label='Exact ties / constant outcomes',a=arm(se=0,sc=0),b=arm(se=0,sc=0),note='All replicates have INMB=0. Neither strategy has strictly positive incremental net benefit; the tie proportion is 100%.'))

# ---- Automated statistical regression tests -------------------------------
run_tests <- function() {
  close <- function(x,y,tol=1e-8) stopifnot(all(abs(x-y)<tol))
  test <- function(name,fun) {fun(); cat('PASS:',name,'\n')}
  test('Four quadrants and WTP=0; zero effects and ties',function(){
    de <- c(.1,.1,-.1,-.1,0,0,0); dc <- c(1000,-1000,1000,-1000,-1,1,0)
    stopifnot(identical(nb(de,dc,30000)>0,c(TRUE,TRUE,FALSE,FALSE,TRUE,FALSE,FALSE)),length(unique(quadrant(de[1:4],dc[1:4])))==4,icer_label(.1,-1000)=='Dominant',icer_label(-.1,1000)=='Dominated')
    close(ce_fraction(de,dc,0),mean(dc<0));close(ce_fraction(de[1:4],dc[1:4],1e9),mean(de[1:4]>0)); close(tie_fraction(de,dc,30000),1/7)
    close(ce_fraction(de,dc,30000)+ce_fraction(-de,-dc,30000)+tie_fraction(de,dc,30000),1)
  })
  test('Gamma and Beta moments',function(){q<-gamma_par(500,1000);close(q[1]/q[2],500);close(sqrt(q[1])/q[2],1000);q<-beta_par(.4,.2);close(q[1]/sum(q),.4);close(sqrt(prod(q)/(sum(q)^2*(sum(q)+1))),.2)})
  test('Exact sampling: equal strategies, moments and n scaling',function(){
    p<-settings(B=30000);s<-simulate(p);close(ce_fraction(s$d$de,s$d$dc,c(0,1000,30000,100000)),rep(.5,4),.015)
    close(mean(s$a$c),p$a$mc,1);close(sd(s$a$c),p$a$sc/sqrt(p$a$n),1)
    close(sd(s$a$e),p$a$se/sqrt(p$a$n),.0004)
    p$a$n<-800;t<-simulate(p);close(sd(t$a$c)/sd(s$a$c),.5,.015)
  })
  test('Dominance and threshold crossing in NE and SW',function(){
    for(k in c('dominant','dominated','ne','sw')) {
      x<-scenarios[[k]];s<-simulate(settings(x$a,x$b,B=15000));f<-ce_fraction(s$d$de,s$d$dc,c(0,10000,100000))
      if(k=='dominant') stopifnot(all(f>.99));if(k=='dominated') stopifnot(all(f<.01))
      if(k=='ne') stopifnot(f[1]<.01,abs(f[2]-.5)<.03,f[3]>.95)
      if(k=='sw') stopifnot(f[1]>.99,f[3]<.01)
    }
  })
  test('Copula: paired draws, direction of Pearson correlation and Beta bounds',function(){
    for(r in c(-.8,.8)) {d<-with_seed(11,function() patients(arm(me=.4,se=.2,rho=r),100000,'beta'));stopifnot(all(d$e>=0 & d$e<=1),all(d$c>=0),sign(cor(d$e,d$c))==sign(r),abs(cor(d$e,d$c))>.5);close(mean(d$e),.4,.004);close(sd(d$e),.2,.004);close(mean(d$c),500,10)}
  })
  test('Paired bootstrap preserves linear dependence (index check)',function(){
    # A perfectly paired fixture: every resample must preserve y=7*x+3.
    d<-data.frame(e=1:9,c=7*(1:9)+3);m<-with_seed(42,function() bootstrap_means(d,100));close(m$c,7*m$e+3)
    s<-simulate(settings(a=arm(n=30,rho=.8),b=arm(n=40,rho=-.8),B=12000,mode='bootstrap'))
    for(k in c('a','b')) {x<-s[[k]];n<-s$p[[k]]$n;close(mean(x$e),mean(x$trial$e),.002);close(sd(x$e),sd(x$trial$e)*sqrt(n-1)/n,.002);close(cor(x$e,x$c),cor(x$trial$e,x$trial$c),.035)}
    close(s$point['de'],mean(s$b$trial$e)-mean(s$a$trial$e))
  })
  test('Bootstrap trial is unchanged when number of replicates changes',function(){p<-settings(B=100,mode='bootstrap');s<-simulate(p);p$B<-200;t<-simulate(p);stopifnot(identical(s$a$trial,t$a$trial),identical(s$b$trial,t$b$trial),identical(s$point,t$point))})
  test('Break-even threshold and non-monotone curve',function(){close(nb(.55-.5,1000-500,10000),0);a<-arm(n=25,me=.5,se=.35,mc=1000,sc=300,rho=.95);b<-arm(n=25,me=.55,se=.35,mc=1010,sc=300,rho=.95);s<-simulate(settings(a,b,B=18000));f<-ce_fraction(s$d$de,s$d$dc,c(0,1000,10000000));stopifnot(f[2]>f[1]+.1,f[2]>f[3]+.05)})
  test('Constant variables and all ties',function(){a<-arm(se=0,sc=0,mc=0);for(m in c('repeat','bootstrap')) {s<-simulate(settings(a,a,B=100,mode=m));close(ce_fraction(s$d$de,s$d$dc,c(0,50000)),c(0,0));close(tie_fraction(s$d$de,s$d$dc,0),1)}})
  test('Seed reproducibility and RNG state preservation',function(){p<-settings(B=100);set.seed(99);old<-.Random.seed;s<-simulate(p);stopifnot(identical(old,.Random.seed),identical(s,simulate(p)));p$seed<-2;stopifnot(!identical(s$d,simulate(p)$d))})
  test('Input validation rejects invalid Gamma, Beta and correlation',function(){bad<-list(settings(a=arm(mc=0,sc=1)),settings(a=arm(me=.5,se=.5),edist='beta'),settings(a=arm(se=0,rho=.5)));for(p in bad) stopifnot(inherits(try(simulate(p),silent=TRUE),'try-error'))})
  test('Progress callbacks are monotone and do not change simulation results',function(){
    for(m in c('repeat','bootstrap')) {
      p<-settings(a=arm(n=30,rho=.32),b=arm(n=40),B=600,mode=m)
      values<-numeric(); details<-character()
      s<-simulate(p,function(v,d){values<<-c(values,v);details<<-c(details,d)})
      stopifnot(identical(s,simulate(p)),values[1]==0,tail(values,1)==1,all(diff(values)>=-1e-12),any(grepl('Strategy 1',details)),any(grepl('Strategy 2',details)),length(unique(values))>5)
    }
  })
  test('Reported Beta input and valid alternatives',function(){
    a<-arm(n=200,me=.6,se=.5,mc=500,sc=500,rho=.32)
    b<-arm(n=200,me=.5,se=.4,mc=1500,sc=1500)
    p<-settings(a,b,B=3000,seed=1234,edist='beta')
    stopifnot(abs(beta_sd_limit(.6)-sqrt(.24))<1e-12,!is.null(beta_input_message(.6,.5)),is.null(beta_input_message(.5,.4)),is.null(beta_input_message(1,0)),!is.null(beta_input_message(1,.01)),!is.null(beta_input_message(.5,.5)))
    stopifnot(inherits(try(simulate(p),silent=TRUE),'try-error'))
    p$edist<-'normal';stopifnot(nrow(simulate(p)$d)==3000)
    p$edist<-'beta';p$a$se<-.4;stopifnot(nrow(simulate(p)$d)==3000)
  })
  test('Beta UI limits prevent impossible settings, including the reported case',function(){
    close(beta_sd_ui_max(.6),.48);close(beta_sd_ui_max(.5),.49)
    close(beta_sd_ui_max(.2),.39);close(beta_sd_ui_max(0),0);close(beta_sd_ui_max(1),0)
    for(mu in seq(0,1,by=.001)) {
      cap<-beta_sd_ui_max(mu)
      stopifnot(cap>=0,cap==0 || cap^2<mu*(1-mu),is.null(beta_input_message(mu,cap)))
      stopifnot(identical(normalize_beta_arm(arm(me=mu,se=10))$se,cap))
    }
    a<-normalize_beta_arm(arm(n=200,me=.6,se=.5,mc=500,sc=500,rho=.32))
    b<-normalize_beta_arm(arm(n=200,me=.5,se=.4,mc=1500,sc=1500))
    close(a$se,.48);close(b$se,.4);close(a$rho,.32)
    stopifnot(nrow(simulate(settings(a,b,B=3000,seed=1234,edist='beta'))$d)==3000)
    a<-normalize_beta_arm(arm(me=1.2,se=.3,rho=.32))
    stopifnot(a$me==1,a$se==0,a$rho==0)
  })
  test('Optional seed, recorded seed replay, and UI seed normalization',function(){
    p<-settings(B=100,seed=NULL);set.seed(99);old<-.Random.seed
    a<-simulate(p);stopifnot(!identical(old,.Random.seed));b<-simulate(p)
    stopifnot(a$used_seed!=b$used_seed,!identical(a$d,b$d),is.null(a$p$seed))
    p$seed<-a$used_seed;c<-simulate(p);stopifnot(identical(a$d,c$d))
    close(normalize_seed(-123),0);close(normalize_seed(12.9),12)
    close(normalize_seed(1e12),2147483647);close(normalize_seed(NA_real_),1234)
    p$seed<--1;stopifnot(inherits(try(simulate(p),silent=TRUE),'try-error'))
  })
  test('Adaptive WTP range, extreme crossings, ties and selected point',function(){
    de<-c(rep(.15,999),1e-12);dc<-rep(100,1000)
    mx<-auto_wtp_max(de,dc);stopifnot(mx>=100/.15,mx<=2000)
    stopifnot(auto_wtp_max(-de,-dc)==mx,auto_wtp_max(rep(0,100),rep(0,100))==1000)
    stopifnot(is.finite(auto_wtp_max(rep(1e-20,100),rep(1e12,100))))
    g<-make_curve(de,dc,mx,678.123);i<-match(678.123,g$w)
    close(g$p2[i],mean(nb(de,dc,678.123)>0));close(g$p1+g$p2+g$ties,rep(1,nrow(g)))
    stopifnot(max(g$w)==mx,wtp_value(100000,mx)<=mx,wtp_value(123,mx)==123)
    g<-make_curve(rep(0,100),rep(0,100),1000,0);stopifnot(all(g$ties==1))
  })
  cat('All statistical tests passed.\n'); invisible(TRUE)
}
if('--test' %in% commandArgs(trailingOnly=TRUE)) {run_tests(); quit(save='no',status=0)}

# ---- Shiny user interface --------------------------------------------------
library(shiny)
blue <- '#0072B2'; orange <- '#D55E00'; green <- '#007A63'; gray <- '#646B73'
arm_ui <- function(i,label) {
  tags$details(open=NA,tags$summary(label),
    fluidRow(column(6,numericInput(paste0('n',i),'n (per arm)',200,min=2,max=5000,step=1)),column(6,sliderInput(paste0('rho',i),'Latent correlation',-.99,.99,0,step=.01))),
    fluidRow(column(6,numericInput(paste0('me',i),'Mean QALYs',.5,step=.01)),column(6,numericInput(paste0('se',i),'SD QALYs',.15,min=0,step=.01))),
    uiOutput(paste0('beta_hint',i)),
    fluidRow(column(6,numericInput(paste0('mc',i),'Mean cost (EUR)',500,min=0,step=50)),column(6,numericInput(paste0('sc',i),'SD cost (EUR)',500,min=0,step=50))))
}
ui <- fluidPage(
  tags$head(tags$meta(name='viewport',content='width=device-width, initial-scale=1'),tags$script(HTML("(function () {\n  function betaMax(mu) {\n    return Math.max(0, Math.floor((Math.sqrt(mu*(1-mu))-1e-12)*100)/100);\n  }\n  var busy = false;\n  function syncBounds() {\n    if (busy) return;\n    var distribution = document.getElementById('edist');\n    if (!distribution) return;\n    busy = true;\n    try {\n      var beta = distribution.value === 'beta';\n      for (var i = 1; i <= 2; i++) {\n        var mean = document.getElementById('me'+i);\n        var sd = document.getElementById('se'+i);\n        if (!mean || !sd) continue;\n        if (!beta) {\n          mean.removeAttribute('min'); mean.removeAttribute('max');\n          sd.min = '0'; sd.removeAttribute('max');\n          continue;\n        }\n        mean.min = '0'; mean.max = '1'; sd.min = '0';\n        if (mean.value.trim() === '' || !Number.isFinite(Number(mean.value))) {\n          sd.removeAttribute('max'); continue;\n        }\n        var mu = Math.max(0, Math.min(1, Number(mean.value)));\n        var cap = betaMax(mu);\n        sd.max = cap.toFixed(2);\n        if (Number(mean.value) !== mu) {\n          mean.value = String(mu); $(mean).trigger('change');\n        }\n        if (sd.value.trim() !== '' && Number.isFinite(Number(sd.value))) {\n          var bounded = Math.max(0, Math.min(cap, Number(sd.value)));\n          if (Number(sd.value) !== bounded) {\n            sd.value = String(bounded); $(sd).trigger('change');\n          }\n        }\n      }\n    } finally { busy = false; }\n  }\n  // Native input changes are intercepted before Shiny reads the committed value.\n  document.addEventListener('change', function (e) {\n    if (/^(edist|me[12]|se[12])$/.test(e.target.id || '')) syncBounds();\n  }, true);\n  // Also cover programmatic Shiny input updates (e.g. loading a scenario).\n  $(document).on('change.ceacBounds', '#edist,#me1,#me2,#se1,#se2', syncBounds);\n  $(document).on('shiny:connected', syncBounds);\n  function syncSeed(e) {\n    var el = document.getElementById('seed');\n    if (!el || el.value.trim() === '') return;\n    var v = Number(el.value);\n    if (!Number.isFinite(v)) return;\n    var bounded = Math.max(0, Math.min(2147483647, v));\n    if (e.type === 'change') bounded = Math.floor(bounded);\n    if (bounded !== v) { el.value = String(bounded); $(el).trigger('change'); }\n  }\n  document.addEventListener('input', function(e) { if(e.target.id === 'seed') syncSeed(e); }, true);\n  document.addEventListener('change', function(e) { if(e.target.id === 'seed') syncSeed(e); }, true);\n  $(syncBounds);\n})();")),tags$style(HTML('
    body{background:#f7f8fa;color:#22313e;font-size:15px} h2,h3,h4{font-weight:600} .well{background:#fff;border:1px solid #dce2e7;border-radius:10px;padding:15px} .panelbox{background:#fff;border:1px solid #dce2e7;border-radius:10px;padding:16px;margin:12px 0} .intro{color:#465768;max-width:1000px} .btn-primary{background:#0072B2;border-color:#0072B2} details{border-top:1px solid #dce2e7;padding:9px 0} summary{font-weight:600;cursor:pointer;margin-bottom:8px} .metric{border-left:4px solid #0072B2;background:#eef5f9;padding:12px;margin:5px 0;min-height:96px} .metric strong{display:block;font-size:23px;margin-top:3px} .note{color:#4b5964;font-size:14px} .alert{margin-top:10px} table{font-variant-numeric:tabular-nums} .tab-content{padding-top:12px} .shiny-output-error-validation{color:#9e3b17} .form-group{margin-bottom:10px} .nav-tabs>li>a{padding:10px 12px}'))),
  titlePanel('Trial-based cost-effectiveness simulator'),
  p(class='intro','Explore sampling variability, bootstrap uncertainty and cost-effectiveness decisions in a two-arm hypothetical trial. All displays use the same simulation snapshot. Strategy 2 is compared with strategy 1.'),
  sidebarLayout(sidebarPanel(width=4,
    h4('1. Generate data'),
    radioButtons('mode','Simulation mode',c('Repeated trials (Monte Carlo)'='repeat','Bootstrap of one simulated trial'='bootstrap'),selected='repeat'),
    selectInput('edist','Individual effect distribution',c('Normal (unbounded QALYs)'='normal','Beta (QALYs restricted to 0–1)'='beta')),
    p(class='note','Costs follow a Gamma distribution (or are constant if SD=0). Correlation is a Gaussian copula parameter, not the Pearson correlation.'),
    arm_ui(1,'Strategy 1 — comparator'),arm_ui(2,'Strategy 2 — intervention'),
    numericInput('B','Replicates',10000,min=100,max=50000,step=1000),
    checkboxInput('fixed_seed','Use fixed random seed',FALSE),
    conditionalPanel('input.fixed_seed',numericInput('seed','Random seed',1234,min=0,max=2147483647,step=1)),
    p(class='note','Unchecked: each run generates a fresh sample. The actual seed is recorded below the results and in the settings CSV.'),
    actionButton('run','Run simulation',class='btn-primary',width='100%'),
    p(class='note','Progress reflects completed simulation work (not a time estimate). Plot rendering follows simulation.'),
    uiOutput('status'),
    tags$hr(),h4('2. Explore decisions'),
    checkboxInput('auto_wtp','Automatically choose WTP range',TRUE),
    conditionalPanel('!input.auto_wtp',numericInput('wmax','Curve upper WTP limit',100000,min=.01,max=1e8,step=100)),
    sliderInput('w','WTP (EUR per QALY)',min=0,max=100000,value=1000,step=10,sep=','),
    textOutput('range_note'),
    p(class='note','WTP and curve range never redraw patients or replicates. Automatic range highlights the main decision transitions; use manual range to inspect the tails.')),
    mainPanel(width=8,
      uiOutput('snapshot'),
      tabsetPanel(id='tabs',
        tabPanel('Overview',div(class='panelbox',h3('What do these results mean?'),uiOutput('interpretation'),uiOutput('metrics'),h4('Population truth and decision point'),tableOutput('central'),h4('Simulation diagnostics'),tableOutput('diagnostics'),p(class='note','In repeated trials the decision point is the known population truth. In bootstrap mode it is the observed trial estimate. Monte Carlo error is computational, not clinical or sampling uncertainty.'))),
        tabPanel('Costs & effects',div(class='panelbox',h3('Individual outcomes versus sample means'),p('Left: theoretical individual density (and observed trial histogram in bootstrap mode). Right: density histogram of simulated means. Density axes are independently scaled. By default the replicate means are zoomed to their own x-range for readability; select shared x-axis to compare absolute dispersion. Constant distributions are displayed as point masses.'),radioButtons('variable','Outcome',c('QALYs'='e','Costs'='c'),inline=TRUE),checkboxInput('shared_x','Use shared x-axis within each strategy',FALSE),plotOutput('distributions',height='650px'),tableOutput('moments'),p(class='note','Repeated trials: SD of the mean = population SD / sqrt(n). Bootstrap: conditional SD of the mean = observed sample SD * sqrt(n-1) / n.'))),
        tabPanel('CE plane',div(class='panelbox',h3('Cost-effectiveness plane and acceptability curve'),fluidRow(div(class='col-lg-6 col-xs-12',plotOutput('plane',height='440px')),div(class='col-lg-6 col-xs-12',plotOutput('ceac_plane',height='440px'))),uiOutput('selected_wtp'),tableOutput('quadrants'),p(class='note','Points below the WTP line have strictly positive incremental net monetary benefit. A subset of up to 3,000 points is plotted for legibility; all replicates are used in tables and curves. Axis cases are listed separately.'))),
        tabPanel('CEAC & net benefit',div(class='panelbox',h3('Cost-effectiveness acceptability curve (CEAC)'),plotOutput('ceac',height='350px'),tableOutput('at_wtp'),p(class='note','Strategy 1 and strategy 2 curves use strict positive net benefit relative to the other strategy. Ties (including floating-point roundoff at zero) are reported separately; the curves sum to 1 minus the tie fraction. These proportions describe uncertainty, not the preferred strategy. For a given WTP, the preferred strategy is the one with the higher expected net monetary benefit.'),h3('Incremental net monetary benefit'),plotOutput('inmb',height='300px'),tableOutput('intervals'),uiOutput('interval_note'))),
        tabPanel('Guided examples',div(class='panelbox',h3('Learn by changing one assumption at a time'),selectInput('example','Scenario',choices=setNames(names(scenarios),vapply(scenarios,function(x)x$label,character(1)))),textOutput('example_note'),actionButton('load_example','Load scenario into settings',class='btn-primary'),p('After loading, click Run simulation. Compare modes using the same parameters; then change one parameter and run again.'),h4('Suggested workflow'),tags$ol(tags$li('Begin with identical strategies and inspect both acceptability curves.'),tags$li('Load dominance and then dominated strategy; interpret negative ICERs without using the ratio as a decision rule.'),tags$li('Compare NE and SW trade-offs, move WTP, and compare the INMB distribution.'),tags$li('Change n by a factor of four and inspect the SD of sample means.'),tags$li('Explore correlation and skewness, then switch to bootstrap mode and run again with the fixed seed disabled to generate another trial.')))),
        tabPanel('Data & methods',div(class='panelbox',h3('Reproducible output'),numericInput('rows','Rows to preview',20,min=1,max=100,step=1),tableOutput('preview'),downloadButton('download','Download all replicate results (CSV)'),br(),br(),downloadButton('download_settings','Download simulation settings (CSV)'),br(),br(),uiOutput('trial_download'),tags$hr(),h4('Methods and interpretation'),p('Independent randomized arms; independent patients within each arm. Gamma costs are nonnegative; Normal effects are unbounded, whereas Beta effects are restricted to [0,1] and are appropriate only for a compatible time horizon and outcome definition. Constants are permitted. No missing data, censoring, covariate adjustment or clustering is modeled.'),p('For independent Normal effects and Gamma costs, the marginal sampling distributions of the means are exact. Otherwise, patient pairs are generated via a Gaussian copula and averaged. The latent correlation is not generally the Pearson correlation; the diagnostic table reports pooled patient Pearson correlation in repeated simulation or observed Pearson correlation in bootstrap mode.'),p('Bootstrap mode generates one trial and resamples paired cost–effect rows independently within each arm with replacement. Percentile intervals are descriptive bootstrap intervals, not a guarantee of nominal coverage. Repeated-trial quantiles describe the distribution of estimates across trials, not a confidence interval for the known truth.'),p('CEAC calculation: fraction of replicates with WTP × delta QALYs − delta costs > 0 (within a machine-precision tolerance around zero). In repeated trials this is the probability of choosing strategy 2 under the assumed data-generating process. In bootstrap mode this is a conventional bootstrap-based acceptability measure, not a posterior probability of true cost-effectiveness.'),p('No probabilistic sensitivity analysis of model parameter uncertainty is performed.'),p('Original concept: Tobias Niedermaier. Statistical redesign, version 1.3.'),p('Reference: Fenwick, O’Brien & Briggs (2004), Cost-effectiveness acceptability curves — facts, fallacies and frequently asked questions. ',a('DOI: 10.1002/hec.903',href='https://doi.org/10.1002/hec.903',target='_blank')),h4('Statistical self-tests'),p('Run Rscript app.R --test from a terminal; no additional packages required for the tests.')))
      )
    )
  )
)

# ---- Server ---------------------------------------------------------------
fmt <- function(x,d=3) formatC(x,format='f',digits=d,big.mark=',')
span_range <- function(x) {
  r <- range(x[is.finite(x)]); if(diff(r)==0) r <- r+c(-1,1)*max(abs(r[1])*.05,.01)
  r
}
safe_hist <- function(x) {
  width <- 2*IQR(x)/length(x)^(1/3)
  n <- if(is.finite(width) && width>0) min(100,max(5,ceiling(diff(range(x))/width))) else min(100,max(5,nclass.Sturges(x)))
  hist(x,breaks=n,plot=FALSE)
}
plot_hist <- function(x,xlim,main,xlab,col=blue,overlay=NULL) {
  if(length(unique(x))==1L) {
    plot(NA,xlim=xlim,ylim=c(0,1),xlab=xlab,ylab='Point mass',main=main)
    arrows(x[1],0,x[1],.9,length=.12,lwd=3,col=col); text(x[1],.96,'100%',cex=.85)
  } else {
    h <- safe_hist(x)
    top <- max(c(h$density,if(!is.null(overlay)) overlay$y),na.rm=TRUE)
    plot(h,freq=FALSE,xlim=xlim,ylim=c(0,top*1.08),main=main,xlab=xlab,col=col,border='white',ylab='Density')
    if(!is.null(overlay)) {lines(overlay$x,overlay$y,col='white',lwd=4,lty=2);lines(overlay$x,overlay$y,col='#20252A',lwd=2,lty=2)}
  }
}
# Stable theoretical curve over quantiles; avoid infinite endpoint densities.
individual_spec <- function(a,v,edist) {
  mu <- if(v=='e') a$me else a$mc; sd <- if(v=='e') a$se else a$sc
  if(sd==0) return(list(mu=mu,sd=sd,lim=rep(mu,2),density=NULL))
  if(v=='c') {q<-gamma_par(mu,sd); quant<-function(p) qgamma(p,q[1],rate=q[2]); den<-function(x) dgamma(x,q[1],rate=q[2])}
  else if(edist=='normal') {quant<-function(p) qnorm(p,mu,sd);den<-function(x) dnorm(x,mu,sd)}
  else {q<-beta_par(mu,sd);quant<-function(p) qbeta(p,q[1],q[2]);den<-function(x) dbeta(x,q[1],q[2])}
  x<-sort(unique(c(seq(quant(.001),quant(.999),length.out=500),quant(seq(.001,.999,length.out=500)))))
  y<-den(x); keep<-is.finite(x)&is.finite(y); list(mu=mu,sd=sd,lim=quant(c(.001,.999)),density=if(any(keep))data.frame(x=x[keep],y=y[keep]) else NULL)
}
server <- function(input,output,session) {
  read_arm <- function(i) arm(input[[paste0('n',i)]],input[[paste0('me',i)]],input[[paste0('se',i)]],input[[paste0('mc',i)]],input[[paste0('sc',i)]],input[[paste0('rho',i)]])
  current <- reactive({
    a<-read_arm(1); b<-read_arm(2)
    # Use the same values that the bounded UI will commit, even if a click
    # arrives before the browser/server input update round trip completes.
    if(identical(input$edist,'beta')) {a<-normalize_beta_arm(a); b<-normalize_beta_arm(b)}
    settings(a,b,input$B,if(isTRUE(input$fixed_seed)) normalize_seed(input$seed) else NULL,input$mode,input$edist)
  })
  observeEvent(list(input$seed,input$fixed_seed),{
    if(isTRUE(input$fixed_seed)) {
      value<-normalize_seed(input$seed)
      if(!is_num(input$seed) || input$seed!=value) updateNumericInput(session,'seed',value=value)
    }
  },ignoreNULL=FALSE)
  state <- reactiveVal(NULL); err <- reactiveVal(NULL)
  observeEvent(input$run,{
    p <- current(); err(NULL)
    tryCatch({
      validate_settings(p)
      result <- withProgress(message='Generating simulation snapshot',value=0,{
        last <- -1; last_time <- -Inf; last_stage <- ''
        simulate(p,function(value,detail){
          now <- proc.time()[['elapsed']]
          stage <- sub(':.*$','',detail)
          if(value>=1 || stage!=last_stage || value-last>=.02 || now-last_time>=.15) {
            setProgress(value=value,detail=detail)
            last <<- value; last_time <<- now; last_stage <<- stage
          }
        })
      })
      state(result)
    },error=function(e) err(conditionMessage(e)))
  },ignoreNULL=FALSE)
  for(i in 1:2) local({
    j <- i
    # Keep displayed values synchronized even without client-side JavaScript
    # constraints. Core statistical validation remains strict.
    observe({
      if(!identical(input$edist,'beta')) return(invisible(NULL))
      raw <- read_arm(j); a <- normalize_beta_arm(raw)
      for(k in c('me','se')) if(is_num(raw[[k]]) && !identical(raw[[k]],a[[k]]))
        updateNumericInput(session,paste0(k,j),value=a[[k]])
      if(is_num(raw$rho) && !identical(raw$rho,a$rho))
        updateSliderInput(session,paste0('rho',j),value=a$rho)
    })
    output[[paste0('beta_hint',j)]] <- renderUI({
      if(!identical(input$edist,'beta')) return(NULL)
      a<-normalize_beta_arm(read_arm(j))
      if(!is_num(a$me)) return(div(class='note','Enter a mean between 0 and 1.'))
      cap<-beta_sd_ui_max(a$me)
      div(class='note',
        if(cap==0) 'Allowed SD: 0 (constant outcome; correlation is reset to zero).' else sprintf('Allowed SD: 0 to %.2f (theoretical bound: strictly below %.5f).',cap,beta_sd_limit(a$me)),
        br(),'The mean is restricted to 0–1. Out-of-range entries are automatically adjusted when committed.')
    })
  })
  s <- reactive({req(state());state()})
  wmax <- reactive({
    if(isTRUE(input$auto_wtp)) {d<-s()$d;return(auto_wtp_max(d$de,d$dc))}
    validate(need(is_num(input$wmax) && input$wmax>=.01 && input$wmax<=1e8,'Curve limit must be between 0.01 and 100 million.'));input$wmax
  })
  w <- reactive(wtp_value(input$w,wmax()))
  observeEvent(wmax(),{
    mx<-wmax();value<-wtp_value(isolate(input$w),mx)
    updateSliderInput(session,'w',min=0,max=mx,value=value,step=wtp_step(mx))
  })
  output$range_note <- renderText({paste0(if(isTRUE(input$auto_wtp)) 'Automatic' else 'Manual',' range: EUR 0 to ',format(wmax(),scientific=FALSE,big.mark=',',trim=TRUE),' per QALY.')})
  output$status <- renderUI({
    if(!is.null(err())) return(div(class='alert alert-danger',strong('Simulation not updated. '),err(),if(!is.null(state())) ' Previous valid results remain visible.'))
    if(is.null(state())) return(p('Click Run simulation.'))
    if(!identical(current(),s()$p)) div(class='alert alert-warning','Settings changed. Click Run simulation to apply them; displayed results still use the previous settings.') else div(class='alert alert-success','Results match the applied settings.')
  })
  output$snapshot <- renderUI({x<-s();div(class='panelbox',strong(mode_label(x)),paste0(' | n1 = ',x$p$a$n,', n2 = ',x$p$b$n,' | ',fmt(x$p$B,0),' replicates | ',if(is.null(x$p$seed)) 'fresh seed ' else 'fixed seed ',x$used_seed,' | ',if(x$p$edist=='beta') 'Beta' else 'Normal',' effects; Gamma/constant costs'),br(),span(class='note',paste0('Applied means (QALYs, EUR): strategy 1 (',x$p$a$me,', ',x$p$a$mc,'); strategy 2 (',x$p$b$me,', ',x$p$b$mc,').')) )})
  output$example_note <- renderText(scenarios[[input$example]]$note)
  observeEvent(input$load_example,{
    ex<-scenarios[[input$example]];updateSelectInput(session,'edist',selected='normal');updateRadioButtons(session,'mode',selected='repeat')
    for(i in 1:2){a<-ex[[if(i==1)'a' else 'b']];for(k in c('n','me','se','mc','sc')) updateNumericInput(session,paste0(k,i),value=a[[k]]);updateSliderInput(session,paste0('rho',i),value=a$rho)}
    updateCheckboxInput(session,'auto_wtp',value=TRUE)
  })
  output$interpretation <- renderUI({x<-s();v<-nb(x$truth['de'],x$truth['dc'],w());q<-nb(x$point['de'],x$point['dc'],w());decision<-function(z) if(z>0)'strategy 2' else if(z<0)'strategy 1' else 'neither (tie)'
    tagList(p(paste0('At the selected WTP, the known population parameters favour ',decision(v),'.')),
      if(x$p$mode=='repeat') p('Every replicate is a new hypothetical trial. The proportion with positive INMB is a repeated-sampling decision frequency, not uncertainty about the fixed population truth.') else p(paste0('This particular observed trial favours ',decision(q),'. Its bootstrap replicates quantify conditional sampling uncertainty around that estimate; they do not give a Bayesian probability that the true INMB is positive.')),
      if(x$p$edist=='normal') p(class='note','Normal QALYs can be outside [0,1]; use Beta if a bounded one-year outcome is required.'))})
  output$metrics <- renderUI({x<-s();d<-x$d;v<-nb(d$de,d$dc,w());p<-mean(v>0);metric<-function(label,value) div(class='metric',label,strong(value))
    fluidRow(column(4,metric('Strategy 2 decision frequency',paste0(fmt(100*p,1),'%'))),column(4,metric('INMB at decision point',paste0('EUR ',fmt(nb(x$point['de'],x$point['dc'],w()),0)))),column(4,metric('Monte Carlo SE',paste0(fmt(100*sqrt(p*(1-p)/length(v)),2),' pp'))))})
  output$central <- renderTable({x<-s();pts<-rbind(x$truth,x$point,c(de=mean(x$d$de),dc=mean(x$d$dc)));data.frame(Quantity=c('True population difference',if(x$p$mode=='repeat')'Decision point (truth)' else 'Observed trial estimate','Mean of replicate differences'),`Delta QALYs`=fmt(pts[,'de'],5),`Delta cost (EUR)`=fmt(pts[,'dc'],0),`INMB (EUR)`=fmt(nb(pts[,'de'],pts[,'dc'],w()),2),`ICER / status`=icer_label(pts[,'de'],pts[,'dc']),check.names=FALSE)},striped=TRUE,spacing='xs')
  output$diagnostics <- renderTable({x<-s();data.frame(Strategy=c('1','2'),Method=c(x$a$method,x$b$method),`Latent correlation`=c(x$p$a$rho,x$p$b$rho),`Patient Pearson correlation`=c(x$a$pearson,x$b$pearson),`Correlation of replicate means`=vapply(list(x$a,x$b),function(a) if(sd(a$e)>0 && sd(a$c)>0) cor(a$e,a$c) else NA_real_,numeric(1)),check.names=FALSE)},digits=3,striped=TRUE)
  output$distributions <- renderPlot({x<-s();v<-input$variable;req(v);unit<-if(v=='e') 'QALYs' else 'Cost (EUR)';par(mfrow=c(2,2),mar=c(4.2,4.2,3,1),cex=.95)
    for(k in c('a','b')) {
      a<-x$p[[k]];sim<-x[[k]];spec<-individual_spec(a,v,x$p$edist);obs<-if(is.null(sim$trial)) NULL else sim$trial[[v]]; nm<-if(k=='a')'Strategy 1' else 'Strategy 2'
      reference <- if(is.null(obs)) spec$mu else mean(obs)
      # Include the complete histogram and reference value in the zoomed range.
      rep_breaks <- if(length(unique(sim[[v]]))>1) safe_hist(sim[[v]])$breaks else sim[[v]][1]
      obs_breaks <- if(!is.null(obs) && length(unique(obs))>1) safe_hist(obs)$breaks else obs
      overlay <- NULL
      if(x$p$mode=='repeat' && exact_arm(a,x$p$edist) && spec$sd>0) {
        if(v=='e') {q<-seq(qnorm(.001,a$me,a$se/sqrt(a$n)),qnorm(.999,a$me,a$se/sqrt(a$n)),length.out=500);overlay<-data.frame(x=q,y=dnorm(q,a$me,a$se/sqrt(a$n)))} else {gp<-gamma_par(a$mc,a$sc);q<-seq(qgamma(.001,a$n*gp[1],rate=a$n*gp[2]),qgamma(.999,a$n*gp[1],rate=a$n*gp[2]),length.out=500);overlay<-data.frame(x=q,y=dgamma(q,a$n*gp[1],rate=a$n*gp[2]))}
      }
      xr<-span_range(c(spec$lim,obs_breaks,spec$mu)); mr<-span_range(c(rep_breaks,reference,overlay$x))
      if(isTRUE(input$shared_x)) {xr<-span_range(c(xr,mr));mr<-xr}
      if(is.null(spec$density)) plot_hist(spec$mu,xr,paste(nm,'- individuals'),unit,orange) else {
        ds<-spec$density; yh<-max(ds$y[is.finite(ds$y)])
        if(!is.null(obs) && length(unique(obs))>1) {h<-safe_hist(obs);yh<-max(yh,h$density)}
        plot(NA,xlim=xr,ylim=c(0,yh*1.08),xlab=unit,ylab='Density',main=paste(nm,'- individuals'))
        if(!is.null(obs) && length(unique(obs))>1) plot(h,freq=FALSE,add=TRUE,col=adjustcolor(orange,.25),border='white')
        if(!is.null(obs) && length(unique(obs))==1) abline(v=obs[1],col=gray,lty=3,lwd=2)
        lines(ds$x,ds$y,col=orange,lwd=2);abline(v=spec$mu,col=gray,lty=2)
      }
      plot_hist(sim[[v]],mr,paste(nm,'- replicate means'),unit,blue,overlay=overlay)
      abline(v=reference,lty=3,col='white',lwd=4);abline(v=reference,lty=3,col='#20252A',lwd=2)
      if(!is.null(overlay)) legend('topright',legend='Exact density',lty=2,lwd=2,col='#20252A',bty='n',cex=.75)
    }
  },res=96)
  output$moments <- renderTable({x<-s();v<-input$variable;do.call(rbind,lapply(c('a','b'),function(k){a<-x$p[[k]];sim<-x[[k]];sp<-individual_spec(a,v,x$p$edist);obs<-if(is.null(sim$trial)) NULL else sim$trial[[v]];data.frame(Strategy=if(k=='a')'1' else '2',`Population mean`=sp$mu,`Population SD`=sp$sd,`Expected replicate mean`=if(is.null(obs))sp$mu else mean(obs),`Expected replicate SD`=if(is.null(obs))sp$sd/sqrt(a$n) else sd(obs)*sqrt(a$n-1)/a$n,`Simulated mean`=mean(sim[[v]]),`Simulated SD`=sd(sim[[v]]),check.names=FALSE)}))},digits=5,striped=TRUE,spacing='xs')
  output$plane <- renderPlot({x<-s();d<-x$d;wt<-w();idx<-unique(round(seq(1,nrow(d),length.out=min(3000,nrow(d)))));positive<-nb(d$de,d$dc,wt)>0;tie<-nb(d$de,d$dc,wt)==0
    xr<-span_range(c(d$de,0,x$truth['de'],x$point['de']));yr<-span_range(c(d$dc,0,x$truth['dc'],x$point['dc']))
    par(mar=c(4.5,4.4,2.8,.7),cex=.9);plot(NA,xlim=xr,ylim=yr,xlab='Incremental QALYs (2 - 1)',ylab='Incremental costs (EUR; 2 - 1)',main='Cost-effectiveness plane');abline(h=0,v=0,lty=3,col=gray);abline(a=0,b=wt,lty=2,lwd=2,col=gray)
    cols<-ifelse(tie,gray,ifelse(positive,blue,orange));pch<-ifelse(tie,1,ifelse(positive,16,4));points(d$de[idx],d$dc[idx],pch=pch[idx],col=adjustcolor(cols[idx],.45),cex=.7)
    points(x$truth['de'],x$truth['dc'],pch=23,bg='black',col='white',cex=1.8,lwd=1.5)
    if(x$p$mode=='bootstrap') points(x$point['de'],x$point['dc'],pch=24,bg='white',col='black',cex=1.8,lwd=2)
    legend('topright',legend=c('Strategy 2 favoured','Strategy 1 favoured','Tie','WTP line','Population truth',if(x$p$mode=='bootstrap')'Observed estimate'),pch=c(16,4,1,NA,23,if(x$p$mode=='bootstrap')24),lty=c(NA,NA,NA,2,NA,if(x$p$mode=='bootstrap')NA),col=c(blue,orange,gray,gray,'black',if(x$p$mode=='bootstrap')'black'),pt.bg=c(NA,NA,NA,NA,'black',if(x$p$mode=='bootstrap')'white'),bg='white',cex=.75)
  },res=96)
  output$quadrants <- renderTable({x<-s();lev<-c('NE: more effective, more costly','SE: dominant','NW: dominated','SW: less effective, less costly','On an axis');t<-table(factor(quadrant(x$d$de,x$d$dc),levels=lev));data.frame(Quadrant=lev,Replicates=as.integer(t),Percent=100*as.numeric(t)/nrow(x$d))},digits=2,striped=TRUE)
  # Cache the main curve by simulation and axis range, not by slider position.
  curve_data <- reactive({x<-s();make_curve(x$d$de,x$d$dc,wmax(),0)})
  draw_curve <- function() {
    g<-curve_data();x<-s();selected<-w();v<-nb(x$d$de,x$d$dc,selected)
    p2<-mean(v>0);p1<-mean(v<0);ties<-mean(v==0)
    # Insert exact selected point without recomputing the rest of the curve.
    g<-g[g$w!=selected,,drop=FALSE]
    g<-rbind(g,data.frame(w=selected,p2=p2,p1=p1,ties=ties));g<-g[order(g$w),]
    par(mar=c(4.5,4.4,2.8,.7),cex=.9)
    plot(g$w,100*g$p2,type='l',lwd=2.5,col=blue,ylim=c(0,100),xlab='Willingness-to-pay (EUR/QALY)',ylab='Replicates (%)',main=if(x$p$mode=='repeat')'Decision frequencies' else 'Bootstrap CEAC',xaxs='i')
    lines(g$w,100*g$p1,lwd=2,col=orange,lty=2)
    if(any(g$ties>0)) lines(g$w,100*g$ties,col=gray,lty=3,lwd=2)
    abline(h=50,lty=3,col='gray70');abline(v=selected,lty=3,col=gray)
    points(selected,100*p2,pch=19,col=blue,xpd=NA);points(selected,100*p1,pch=4,col=orange,xpd=NA)
    if(ties>0) points(selected,100*ties,pch=1,col=gray,xpd=NA)
    legend('topright',c('Strategy 2','Strategy 1',if(any(g$ties>0))'Ties'),col=c(blue,orange,if(any(g$ties>0))gray),lty=c(1,2,if(any(g$ties>0))3),lwd=2,bg='white',cex=.8)
  }
  output$ceac <- renderPlot(draw_curve(),res=96)
  output$ceac_plane <- renderPlot(draw_curve(),res=96)
  output$selected_wtp <- renderUI({x<-s();v<-nb(x$d$de,x$d$dc,w());p(class='note',strong(paste0('Selected WTP: EUR ',format(w(),scientific=FALSE,big.mark=',',trim=TRUE),'/QALY')),paste0(' | Strategy 2: ',fmt(100*mean(v>0),1),'% | Strategy 1: ',fmt(100*mean(v<0),1),'% | Ties: ',fmt(100*mean(v==0),1),'% (all replicates).'))})
  output$at_wtp <- renderTable({x<-s();v<-nb(x$d$de,x$d$dc,w());p<-c(mean(v>0),mean(v<0),mean(v==0));data.frame(Decision=c('Strategy 2','Strategy 1','Tie'),`Replicates (%)`=100*p,`Monte Carlo SE (pp)`=100*sqrt(p*(1-p)/length(v)),check.names=FALSE)},digits=2,striped=TRUE)
  output$inmb <- renderPlot({x<-s();v<-nb(x$d$de,x$d$dc,w());par(mar=c(4.5,4.5,3,1));plot_hist(v,span_range(c(v,0)), 'Distribution of incremental net monetary benefit','INMB (EUR)');abline(v=0,col=orange,lwd=2,lty=2);abline(v=nb(x$point['de'],x$point['dc'],w()),col=gray,lwd=2)},res=96)
  output$intervals <- renderTable({x<-s();d<-x$d;values<-list(d$de,d$dc,nb(d$de,d$dc,w()));z<-t(vapply(values,ci,numeric(2)));data.frame(Measure=c('Incremental QALYs','Incremental costs (EUR)','INMB (EUR)'),`Decision point`=c(fmt(x$point['de'],4),fmt(x$point['dc'],0),fmt(nb(x$point['de'],x$point['dc'],w()),2)),`2.5th percentile`=c(fmt(z[1,1],4),fmt(z[2,1],0),fmt(z[3,1],2)),`97.5th percentile`=c(fmt(z[1,2],4),fmt(z[2,2],0),fmt(z[3,2],2)),check.names=FALSE)},striped=TRUE)
  output$interval_note <- renderUI({x<-s();p(class='note',if(x$p$mode=='repeat') 'The central 95% of repeated-trial estimates is a sampling-distribution interval, not a confidence interval for the known population truth.' else 'These are 95% percentile bootstrap intervals for the observed trial; their actual coverage is not guaranteed, particularly in small samples or highly skewed distributions.')})
  export_results <- reactive({x<-s();d<-x$d;d$INMB<-nb(d$de,d$dc,w());d$decision<-ifelse(d$INMB>0,'Strategy 2',ifelse(d$INMB<0,'Strategy 1','Tie'));d$quadrant<-quadrant(d$de,d$dc);d$ICER_numeric<-ifelse(d$de==0,NA_real_,d$dc/d$de);d$ICER_interpretation<-icer_label(d$de,d$dc);d$WTP<-w();data.frame(replicate=seq_len(nrow(d)),d)})
  output$preview <- renderTable({d<-export_results();n<-input$rows;validate(need(is_num(n)&&n>=1&&n<=100&&n==floor(n),'Rows must be an integer between 1 and 100.'));head(d[,c('replicate','de','dc','INMB','decision','ICER_interpretation')],n)},digits=4,spacing='xs',striped=TRUE)
  output$download <- downloadHandler(filename=function() 'ceac_replicates.csv',content=function(file) write.csv(export_results(),file,row.names=FALSE))
  output$download_settings <- downloadHandler(filename=function() 'ceac_settings.csv',content=function(file){p<-s()$p;z<-unlist(p);z<-c(z,fixed_seed=!is.null(p$seed),actual_seed=s()$used_seed,auto_WTP=isTRUE(input$auto_wtp),WTP=w(),WTP_max=wmax());write.csv(data.frame(parameter=names(z),value=unname(z)),file,row.names=FALSE)})
  output$trial_download <- renderUI({if(s()$p$mode=='bootstrap') downloadButton('download_trial','Download observed patient data') else p(class='note','Individual trial data are available only in bootstrap mode.')})
  output$download_trial <- downloadHandler(filename=function() 'ceac_observed_trial.csv',content=function(file){x<-s();if(x$p$mode!='bootstrap') stop('Patient data are only available in bootstrap mode.');d<-do.call(rbind,lapply(c('a','b'),function(k){a<-x[[k]]$trial;data.frame(strategy=if(k=='a')1 else 2,patient=seq_along(a$e),QALYs=a$e,cost_EUR=a$c)}));write.csv(d,file,row.names=FALSE)})
}
shinyApp(ui,server)
