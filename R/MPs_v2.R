#' @export
Ir2 = function(Data, tunepar=1) MSEtool::IndexRate(Data, tunepar = tunepar)
class(Ir2) = "mp"

#' @export
It2 = function(Data, tunepar=1) MSEtool::IndexTarget(Data, tunepar = tunepar)
class(It2) = "mp"

