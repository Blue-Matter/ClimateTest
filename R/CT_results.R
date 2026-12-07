


#' Climate Test Metrics summary.
#'
#' Produces a matrix of performance outcomes (percentage change of each test given robustness threshold) at the end of a specified time horizon for each test
#'
#' @param Blist A list of biomass results output produced by CT_metrics.
#' @param RT Fraction. The robustness threshold (fraction of SSB after horizong years).
#' @param subset Vector of positive integers. The tests you wish to keep in the table.
#' @return A table of values of tests at which the robustness threshold was crossed.
#' @examples
#' OM_list = list(BET_1,BET_2)
#' Hist_list = CT_1_prep(OM_list)
#' MPs_tuned = CT_2_tune(Hist_list, c("Ir","It"))
#' CT_data = CT_3_test(Hist_list, MPs_tuned)
#' results = CT_metrics(CT_data)
#' CT_tabulate(results$SSB_relative)
#' @author T. Carruthers
#' @export
CT_tabulate = function(Blist, RT = 0.9, subset = NA){


  MPs = rownames(Blist[[1]])
  nMPs = length(MPs)
  tests = names(Blist)
  ntests = length(tests)
  if(is.na(subset[1]))subset= 1:ntests

  tab = array(NA,c(nMPs,ntests))

  for(tt in 1:ntests){ # use linear interpolation to fill table
    Bmat = Blist[[tt]]
    vals = as.numeric(colnames(Bmat))
    for(mm in 1:nMPs){
      tab[mm,tt] = floor(CT_approx(Bmat[mm,],vals,RT)$y)
    }
  }

  rownames(tab) = MPs
  colnames(tab) = tests
  tab[,subset]

}


#' Climate Test Metrics HTML summary.
#'
#' Produces an HMTM table of performance outcomes (percentage change of each test given robustness threshold) at the end of a specified time horizon for each test
#'
#' @param tab A table of results produced by the function CT_tabulate()
#' @return A table of values of tests at which the robustness threshold was crossed.
#' @examples
#' OM_list = list(BET_1,BET_2)
#' Hist_list = CT_1_prep(OM_list)
#' MPs_tuned = CT_2_tune(Hist_list, c("Ir","It"))
#' CT_data = CT_3_test(Hist_list, MPs_tuned)
#' results = CT_metrics(CT_data)
#' tab = CT_tabulate(results$SSB_relative)
#' makeCTtab(tab)
#' @author T. Carruthers
#' @export
makeCTtab = function(tab){
  labs = colnames(tab)[1:ncol(tab)]
  sketch = htmltools::withTags(table(
    class = 'display',
    thead(
      tr(
        th(rowspan = 2, 'Management Procedure'),
        th(colspan = ncol(tab), "Climate Test")
      ),
      tr(
        lapply(labs, th, colspan=1) #function(x)th(colspan=1,x))
      )
    )
  ))

  dt<-datatable(tab,caption=NULL,rownames = T,container=sketch, options = list(
    searching = FALSE,  # Disables the global search box
    lengthChange = FALSE # Disables the "Show X entries" menu
  ))
  nbk <- 1000
  clrs <- rainbow(nbk + 1, start=0.05,end=0.21)
  for(j in 1:ncol(tab)){
    brks <- seq(0,max(tab[,j],na.rm=T),length.out=nbk)
    dt <- formatStyle(dt, columns = j, backgroundColor = DT::styleInterval(brks, clrs))# ,'text-align' = 'center')
  }

  dt
}

get_bio=function(X, mm, rng){
  if(any('MSE' %in%class(X))){
    out = c(mean(X@SSB_hist[,X@nyears]), apply(X@SSB[,mm,rng],2,mean))
  }else if(any('mse' %in%class(X))){
    out = c(mean(X@Hist@SBiomass[,1,nYear(X)]), apply(X@SBiomass[,1,rng,mm],2,mean))
  }else{
    Femind = match("Female",names(X@multiHist))
    nyears = dim(X@multiHist[[Femind]][[1]]@TSdata$SBiomass)[2]
    SSBhist = mean(apply(X@multiHist[[Femind]][[1]]@TSdata$SBiomass[,nyears,],1,sum))
    SSB = apply(X@SSB[,Femind,mm,rng],2,mean)
    out = c(SSBhist,SSB)
  }
  out
}


#' Climate Test Metrics HTML summary.
#'
#' Produces a projection plot of climate test outcomes.
#'
#' @param CT_data The data object returned from the function CT_3_test.
#' @param horizon Positive integer. The time horizon (number of projected years) at which the outcome (e.g. SSB) is tuned to be the same as current levels.
#' @param test Character string. The name of the tests you wish to plot results for ("C","M","S","R","K"). Defaults to all tests.
#' @param MPs Vector of character strings. The names of the MPs you wish to plot results for. Defaults to all MPs.
#' @param RT Fraction. The robustness threshold (fraction of SSB after horizong years).
#' @param rnd Positive integer. The number of decimal places to plot test results.
#' @param denom Positive real number. A denominator for results (e.g. 1000 if you want to convert kg to tonnes)
#' @param unit Character string for units of biomass or yield (e.g. 'kt').
#' @param fracextra Positive real number. The amount of white space in which test levels are plotted.
#' @param CurYr Positive integer. The current calendar year (last historical year), delineates historical and projected time periods.
#' @param MPlab_adj Positive real number. Text adjustment for the plotting of results labels.
#' @return A figure of projected climate test outcomes.
#' @examples
#' OM_list = list(BET_1,BET_2)
#' Hist_list = CT_1_prep(OM_list)
#' MPs_tuned = CT_2_tune(Hist_list, c("Ir","It"))
#' CT_data = CT_3_test(Hist_list, MPs_tuned)
#' CT_proj(CT_data)
#' @author T. Carruthers
#' @export
CT_proj = function(CT_data, horizon = 30, test = NA, MPs = NA, RT=0.9,
                   rnd=1, denom = 1E3, unit = "kt", fracextra = 0.3,
                   CurYr = 2019, MPlab_adj = 1.2){

  tests = rownames(CT_data$levlist)
  if(is.na(test[1]))test = tests[1]

  classy = class(CT_data$MSEs[[1]][[1]])
  if(classy == "MSE"){
    allMPs = unlist(CT_data$MSEs[[1]][[1]]@MPs)
    if(is.na(MPs[1]))MPs = allMPs
  }else{
    allMPs = names(CT_data$MSEs[[1]][[1]]@MPs)
    if(is.na(MPs[1]))MPs = allMPs
  }

  MSEs = CT_data$MSEs[[match(test,tests)]]
  nM = length(MSEs)

  Blist = CT_metrics(CT_data)$SSB_relative
  Blisty = Blist[[match(test,tests)]]
  levs = round(as.numeric(colnames(Blisty)),rnd)

  MPnos = match(MPs, allMPs)
  nMP = length(MPnos)

  par(mfrow=c(nMP,2),mai = c(0.4,0.4,0.4,0.01),omi=c(0.25,0.25,0.01,0.01))
  nextra = ceiling(horizon * fracextra)

  for(mm in MPnos){
    cols = viridis(nM, begin=1, end=0)
    Bio = sapply(MSEs,get_bio,mm=mm,rng=1:horizon)
    Bio = Bio / denom
    CT_proj_plot(Bio,cols,levs, RT=RT, nextra=nextra, CurYr = CurYr, Horizon = horizon, nyplot = horizon, test)
    mtext(MPs[mm],3,adj=MPlab_adj,outer=F,line=0.5,font=2)
    CT_intplot(Blisty,mm,MPs,test,levs,Bio,cols,horizon = horizon,RT=RT)

  }
  ino = match(test,CT_Interp$Code)
  mtext(paste0("Mean Spawning Stock Biomass (",unit,")"),2,line=0.175,outer=T)
  mtext(c("Projection Year",paste0("% ", CT_Interp$Direction[ino]," in ",test," over ",horizon," Years")),1,adj=c(0.25,0.92),line=0.2,outer=T)

}

#' @export
CT_proj_plot = function(Bio, cols, levs, RT=0.7,nextra=5, CurYr = 2019, Horizon = 21,nyplot = 20, test){
  endB = Bio[nrow(Bio),]
  Bio2 = rbind(Bio,array(NA,c(nextra,ncol(Bio))))
  Bio2 = Bio2[,ncol(Bio2):1]
  Yrs = (CurYr-1) +(1:nrow(Bio2))
  labx = horizon * 0.3
  matplot(Yrs, Bio2, ylim=c(0,max(Bio,na.rm=T)*1.025),col="white"); grid()
  abline(h=c(1,RT) * Bio[nrow(Bio),1],col=c("black","red"),lwd=1,lty=c(2,1))
  abline(v=c(CurYr+Horizon),lty=2,lwd=1)
  matplot(Yrs,Bio2,type="l",col=cols,add=T,lwd=2,lty=1)
  projx = CurYr+nrow(Bio2)-0.5-nextra/2
  text(projx,endB,paste0(levs,"%",test),col=rev(cols))
  text(CurYr+labx,Bio2[1,1]*0.93,"MP tuning",font=3)
  text(CurYr+labx,(Bio2[1,1]*RT)-Bio2[1,1]*0.07,"Robustness threshold",font=3,col="red")
}

#' @export
CT_intplot = function(Blisty,mm,MPs,test,levs,Bio,cols,RT=0.7,horizon = 22){
  Bref = Bio[horizon+1,]
  plot(as.numeric(levs),Bref,ylim=c(0,max(Bio,na.rm=T)*1.025),pch=19,col="white")
  grid()
  abline(h=Bref,col=rev(cols),lty=2)
  abline(h=RT*Bref[1],col="red",lty=1)
  out = CT_approx(Bref,as.numeric(levs),Bref[1]*RT)$y
  abline(v=out,col="red")
  text(out-3,Bref[1]*0.05,paste0(round(out,2),"%"),col='red')
  legend('topright',legend=paste0("MP ",MPs[mm]," is '",test,floor(out),"' robust"),text.col='red',bg="#ffffff99",box.col=NA)
  points(as.numeric(levs),Bref,pch=19,col=rev(cols))
}#

#' @export
glam_proj = function(Bio, cols, levs,RT=0.7,nextra=5, CurYr = 2019, Horizon = 21,nyplot = 20,miny=0.2){
  endB = Bio[nrow(Bio),]
  Bio = rbind(Bio,array(NA,c(nextra,ncol(Bio))))
  Bio = Bio[,ncol(Bio):1]
  Bio = Bio/mean(Bio,na.rm=T)
  Yrs = (CurYr-1) +(1:nrow(Bio))
  matplot(Yrs,Bio,ylim=c(miny,max(Bio,na.rm=T)*1.025),col="black"); grid()
  axis(1,col="white");  axis(1,c(-1000,10000), col="white")
  axis(2, col="white"); axis(2,c(-1000,10000), col="white")
  abline(h=c(1,RT) * Bio[Horizon,ncol(Bio)],col=c("black","red"),lwd=1,lty=c(2,1))
  abline(v=c(CurYr+Horizon-1),lty=2,lwd=1)
  matplot(Yrs,Bio,type="l",col=cols,add=T,lwd=2,lty=1)
  projx = CurYr+nrow(Bio)-0.5-nextra/2
  text(projx,endB,paste0("-",levs,"% K"),col=rev(cols))
  text(CurYr+5,Bio[1,1]*0.93,"MP tuning",font=3)
  text(CurYr+5,(Bio[1,1]*RT)-Bio[1,1]*0.07,"Robustness threshold",font=3,col="red")
}


summary_blank = function(x, y, yall, TT, RT, cols,grid){

  ngrad=length(cols)
  xs = range(x); ys = range(yall)
  plot(xs,ys, ylim = range(yall), col="white",axes=F,xlab="",ylab="")
  rx = xs[2] - xs[1]
  ry = ys[2] - ys[1]
  xp = c(xs[1]-rx, seq(xs[1],xs[2],length.out = ngrad-1), xs[2] + rx)
  yp = c(ys[1]-ry, ys[2]+ry)
  for(i in 1:ngrad) polygon(xp[c(i,i+1,i+1,i)], yp[c(1,1,2,2)],border=NA,col=cols[i])
  if(grid)grid()
  abline(h = c(TT,RT),col=c("black","red"),lty = c(2,2),lwd=2)
}

do_leg = function(cols, mplabcol,MPs){
  nMP = length(mplabcol)
  plot(1,1,col="white",axes=F,xlab="",ylab="")# polygon(c(-1E10,1E10,1E10,-1E10),c(-1E10,-1E10,1E10,1E10),col=cols[floor(length(cols)/1.5)],border=NA)
  lcol = c("black","red",mplabcol)
  legend('center',legend=c("MP tuning","Robustness threshold",MPs),
         text.col=lcol,
         lty=c(2,2,rep(1,nMP)),
         lwd=2,
         pch=c(NA,NA,rep(19,nMP)),
         col=lcol,
         cex=1.2,text.font=2,
         bg= cols[floor(length(cols)/1.01)],
         box.col="grey20")
}

plotedges =function(){
  rng=c(-1E10,1E10)
  for(ax in 1:4) axis(ax,rng,rng)
}

CT_approx = function(x,y,xout){
  ind0 = (1:length(x))[x > xout]
  ind = c(ind0,ind0[length(ind0)]+1)
  approx(x[ind],y[ind],xout)
}




