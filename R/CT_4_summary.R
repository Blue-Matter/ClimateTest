
#' Climate Test Step 4: Summarize the results of the marginal climate tests.
#'
#' Produces a figure showing the robustness of the various MPs with increasingly stringent climate tests
#'
#' @param CT_data A hierarchical list produced in the third step by CT_3_test()
#' @param tests A named list of the tests to plot (e.g. c('M', 'K', 'S', 'R', 'C'). Optional, defaults to all tests.
#' @param MPs A named list of the MPs to plot (e.g. c('Ir_CT', 'It_CT'). Optional, defaults to all MPs
#' @param RT Positive real fraction. Robustness threshold - the fraction of the current SSB.  Used for interpolating to obtain the corresponding percentage level for each MP.
#' @param horizon Positive integer. The time horizon (number of projected years) at which the outcome (e.g. SSB) is tuned to be the same as current levels.
#' @param digits Positive integer. The number of significant digits for the robustness percentages for each MP on the plot.
#' @param grid Boolean. Should gridlines be superimposed on the plot?
#' @return A multipanel figure.
#' @examples
#' OM_list = list(BET_1,BET_2)
#' Hist_list = CT_1_prep(OM_list)
#' MPs_tuned = CT_2_tune(Hist_list, c("Ir","It"))
#' CT_data = CT_3_test(Hist_list, MPs_tuned)
#' CT_4_summary(CT_data)
#' @author T. Carruthers
#' @export
CT_4_summary = function(CT_data, tests = NA, MPs = NA, RT = 0.9, horizon = 30, digits = 1, grid=F){

  allTests = rownames(CT_data$levlist)
  if(is.na(tests[1]))tests = allTests
  nT = length(tests)

  classy = class(CT_data$MSEs[[1]][[1]])
  if(classy=="MSE")  allMPs = unlist(CT_data$MSEs[[1]][[1]]@MPs)
  if(classy =="mse")allMPs = names(CT_data$MSEs[[1]][[1]]@MPs)

  if(is.na(MPs[1]))MPs = allMPs
  nMP = length(MPs)

  if(length(RT) == 1) RT = rep(RT, nT)

  mpcol = gray.colors(nMP,0,1,alpha=0.8)
  mplabcol = gray.colors(nMP,0,1)

  ncol = max(floor((nT+1)^0.5),2)
  nrow = ceiling((nT+1)/ncol)

  cols = rev(viridis(200, begin=1, end=0.1))
  par(mfrow = c(nrow,ncol),mai = c(0.45,0.4,0.18,0.01),omi=c(0.25,0.25,0.01,0.01))
  Blist = CT_metrics(CT_data, horizon=horizon , 5)$SSB_relative
  yrng = range(unlist(Blist))
  yinc = (yrng[2]-yrng[1])/15
  for(tt in 1:nT){

    Blisty = Blist[[match(tests[tt],allTests)]]
    levs = as.numeric(colnames(Blisty))
    MPnos = match(MPs, allMPs)
    pdat = Blisty[MPnos,]
    summary_blank(x = levs, y=pdat, yall = unlist(Blist), TT = pdat[1,1],RT=RT[tt], cols=cols, grid=grid)
    matplot(levs, t(pdat), pch=19, cex=1.2, type="p",   col=mpcol, add=T)
    matplot(levs, t(pdat), pch=19, lwd=2,   type = "l", lty=1, col=mpcol, add=T)
    plotedges()
    axis(1)
    if(tt %in% ((0:20)*ncol+1)) axis(2)
    ino = match(tests[tt],CT_Interp$Code)
    mtext(paste0("% ",CT_Interp$Direction[ino], " in ", CT_Interp$Label[ino]),1,line=2.2,cex=0.9)
    mtext(paste0("(",tests[tt],")"),3,adj=0.01,line=0.18,font=2,cex=0.8)
    rob=rep(NA,nMP)
    for(mm in 1:nMP)  rob[mm] = CT_approx(x=pdat[mm,], y=levs, xout=RT[tt])$y
    abline(v=rob,col=mpcol,lty=1,lwd=1)
    xrng = range(levs); xinc = (xrng[2]-xrng[1])/10
    for(mm in 1:nMP)text(rob[mm]+xinc, yrng[1]+yinc*mm, paste0(round(rob[mm],digits),"%"), col=mplabcol[mm])

    #legend('bottom',legend=paste0(round(rob,digits),"%"),text.col=mplabcol,bty='n')

  }

  do_leg(cols, mplabcol, MPs)

  mtext(paste0("Relative SSB over ",horizon, " Proj. Yrs."),2,line=0.13,outer=T,font=2)
  mtext("Strength of Climate Test (% change)",1,line=0.2,outer=T,font = 2)

}

