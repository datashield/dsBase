#-------------------------------------------------------------------------------
# This program and the accompanying materials
# are made available under the terms of the GNU Public License v3.0.
#
# You should have received a copy of the GNU General Public License
# along with this program.  If not, see <http://www.gnu.org/licenses/>.
#-------------------------------------------------------------------------------

#
# Set up
#

# context("miceDS::arg::setup")

load(file = 'data_files/CNSIM/CNSIM1.rda')
D <- study1[, c("LAB_TSC", "LAB_TRIG", "LAB_HDL")]

# the encoding that ds.mice applies to the post rules, here with a rule for LAB_TSC only
encode.post <- function(rule) {
    post <- c(rule, "", "")
    post <- gsub("[", "left_square_bracket", post, fixed = TRUE)
    post <- gsub("]", "right_square_bracket", post, fixed = TRUE)
    post <- gsub("<-", "equalR_symbol", post, fixed = TRUE)
    post <- gsub("=", "equal_symbol", post, fixed = TRUE)
    post <- gsub("(", "left_parenthesis", post, fixed = TRUE)
    post <- gsub(")", "right_parenthesis", post, fixed = TRUE)
    post <- gsub(",", "comma_symbol", post, fixed = TRUE)
    post <- gsub(" ", "", post, fixed = TRUE)
    paste0(as.character(post), collapse = "separ_comma")
}

call.miceDS <- function(rule) {
    res <- miceDS(data = 'D', m = 1, maxit = 2, method = NULL, post = encode.post(rule),
                  predictorMatrix = NULL, seed = NA, ncol.pred.mat = NULL,
                  newobj_mids = 'mids_object', newobj_df = 'impSet')
    list(post = res$post, imputed = mids_object$imp$LAB_TSC[[1]])
}

#
# Tests
#

# context("miceDS::arg::post function not permitted")
test_that("miceDS post function not permitted", {
    expect_error(call.miceDS("imp[[j]][,i] <- nchar(imp[[j]][,i])"),
                 "The 'post' argument calls a function that is not permitted: nchar")
    expect_error(call.miceDS("imp[[j]][,i] <- base::nchar(imp[[j]][,i])"),
                 "The 'post' argument calls a function that is not permitted: base::nchar")
    expect_error(call.miceDS("nchar(imp)"),
                 "The 'post' argument calls a function that is not permitted: nchar")
})

# context("miceDS::arg::post object not permitted")
test_that("miceDS post object not permitted", {
    expect_error(call.miceDS("imp[[j]][,i] <- D$LAB_TSC"),
                 "The 'post' argument refers to an object that is not permitted: D")
    expect_error(call.miceDS("x <- 1"),
                 "The 'post' argument refers to an object that is not permitted: x")
    expect_error(call.miceDS('"x" <- 1'),
                 "The 'post' argument refers to an object that is not permitted: x")
})

# context("miceDS::arg::post not a single expression")
test_that("miceDS post not a single expression", {
    expect_error(call.miceDS("imp[[j]][,i] <- 5; imp[[j]][,i] <- 6"),
                 "The 'post' argument must be a single valid R expression")
    expect_error(call.miceDS("imp[[j]][,i] <- squeeze(imp[[j]][,i], c(5,6)"),
                 "The 'post' argument must be a single valid R expression")
})

# context("miceDS::arg::post permitted")
test_that("miceDS post permitted", {
    res <- suppressWarnings(call.miceDS("imp[[j]][,i] <- squeeze(imp[[j]][,i], c(5,6))"))

    expect_equal(as.character(res$post), c("imp[[j]][,i]<-squeeze(imp[[j]][,i],c(5,6))", "", ""))
    expect_gt(length(res$imputed), 0)
    expect_true(all(res$imputed >= 5 & res$imputed <= 6))

    res <- suppressWarnings(call.miceDS("imp[[j]][,i] <- abs(imp[[j]][,i]) %/% 1"))

    expect_gt(length(res$imputed), 0)
    expect_true(all(res$imputed == floor(res$imputed)))

    res <- suppressWarnings(call.miceDS("imp[[j]][,i] = floor(pmax(imp[[j]][,i], 5))"))

    expect_gt(length(res$imputed), 0)
    expect_true(all(res$imputed >= 5 & res$imputed == floor(res$imputed)))
})

#
# Done
#

# context("miceDS::arg::shutdown")

# context("miceDS::arg::done")
