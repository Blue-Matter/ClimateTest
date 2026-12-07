
#' Climate Test Step 1: Spool up historical period of operating models and prepare projections to have zero climate impacts.
#'
#' Prior to tuning MPs, it is necessary to take the set of operating models and remove any existing climate impacts.
#'
#' @param OM_list A list of objects of class OM (e.g., BET_1, BET_2, BSH_1, BSH_2)
#' @return A list of the same length of historically reconstructed operating models of class Hist
#' @examples
#' OM_list = list(BET_1, BET_2)       # Create a list of operating models of class 'OM'
#' Hist_list = CT_1_prep(OM_list)    # Step 1 prep operating models
#' @author T. Carruthers
#' @export
CT_1_prep = function(OM_list){
  Hist_list = snowfall::sfLapply(OM_list, Simulate)
  if(any("multiHist" %in% class(Hist_list[[1]]))){
    for(om in 1:length(Hist_list)){
      for(ss in 1:length(Hist_list[[om]])){
        for(ff in 1:length(Hist_list[[om]][[ss]])){
          Hist_list[[om]][[ss]][[ff]]@Misc$MOM@cpars$control$TAC = "removals"
        }
      }
    }
  }
  if(class(Hist_list[[1]])=="hist"){
    return(lapply(Hist_list, do_all_v2)) # openMSE v2
  }else{
    return(lapply(Hist_list, do_all))    # openMSE v1
  }
}

