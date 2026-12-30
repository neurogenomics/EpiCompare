#' Create a precision-recall matrix
#' 
#' Converts a list of peak files to a symmetric matrix where 
#' the y-axis indicates precision and the x-axis indicates recall.
#' 
#' @param fill_diag Fill the diagonal of the overlap matrix.
#' @param verbose Print messages.
#' @returns matrix
#' 
#' @keywords internal
#' @importMethodsFrom IRanges subsetByOverlaps
precision_recall_matrix <- function(peaklist,
                                    fill_diag=NA,
                                    verbose=TRUE){
  
    messager("Genreating precision-recall matrix.",v=verbose)
    n <- length(peaklist)
    nms <- names(peaklist)
    lens <- lengths(peaklist)
    overlap_matrix <- matrix(NA_real_,
                             nrow = n,
                             ncol = n,
                             dimnames = list(nms, nms))
    if (n > 0L) {
        for (i in seq_len(n)) {
            if (is.null(fill_diag)) {
                hits_ii <- IRanges::findOverlaps(peaklist[[i]], peaklist[[i]])
                overlap_matrix[i, i] <-
                    length(unique(IRanges::from(hits_ii))) / lens[i] * 100
            }
            if (i < n) {
                for (j in seq.int(i + 1L, n)) {
                    hits <- IRanges::findOverlaps(peaklist[[i]], peaklist[[j]])
                    overlap_matrix[i, j] <-
                        length(unique(IRanges::from(hits))) / lens[i] * 100
                    overlap_matrix[j, i] <-
                        length(unique(IRanges::to(hits))) / lens[j] * 100
                }
            }
        }
    }
    #### Fill diagonal ####
    if(!is.null(fill_diag)){
        diag(overlap_matrix) <- fill_diag
    }
    return(overlap_matrix)
}
