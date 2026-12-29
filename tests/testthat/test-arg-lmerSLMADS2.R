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

# context("lmerSLMADS2::arg::setup")

set.standard.disclosure.settings()

load(file = 'data_files/CNSIM/CNSIM1.rda')
D <- study1
D$group <- rep(1:10, length.out = nrow(D))

# the encoding that ds.lmerSLMA applies to the formula
encode.formula <- function(formula) {
    formula <- gsub("|", "xxx", formula, fixed = TRUE)
    formula <- gsub("(", "yyy", formula, fixed = TRUE)
    formula <- gsub(")", "zzz", formula, fixed = TRUE)
    formula <- gsub("/", "ppp", formula, fixed = TRUE)
    formula <- gsub(":", "qqq", formula, fixed = TRUE)
    formula <- gsub(" ", "", formula, fixed = TRUE)
    stats::as.formula(formula)
}

call.lmerSLMADS2 <- function(formula) {
    suppressWarnings(suppressMessages(lmerSLMADS2(encode.formula(formula), NULL, NULL, "D", TRUE, NULL, NULL, NULL, 0)))
}

#
# Tests
#

# context("lmerSLMADS2::arg::formula function not permitted")
test_that("lmerSLMADS2 formula function not permitted", {
    expect_error(call.lmerSLMADS2("LAB_TSC ~ nchar(LAB_HDL) + (1 | group)"),
                 "The 'formula' argument calls a function that is not permitted: nchar")
    expect_error(call.lmerSLMADS2("LAB_TSC ~ LAB_HDL + (1 | nchar(group))"),
                 "The 'formula' argument calls a function that is not permitted: nchar")
})

# context("lmerSLMADS2::arg::formula not a formula")
test_that("lmerSLMADS2 formula not a formula", {
    expect_error(call.lmerSLMADS2("(LAB_TSC ~ LAB_HDL)"), "The 'formula' argument must be a formula")
})

# context("lmerSLMADS2::arg::formula permitted")
test_that("lmerSLMADS2 formula permitted", {
    res <- call.lmerSLMADS2("LAB_TSC ~ LAB_HDL + (1 | group)")

    expect_true("summary.merMod" %in% class(res))

    res <- call.lmerSLMADS2("LAB_TSC ~ log(LAB_HDL) + (1 | group)")

    expect_true("summary.merMod" %in% class(res))

    res <- call.lmerSLMADS2("LAB_TSC ~ log10(LAB_HDL) + (1 | group)")

    expect_true("summary.merMod" %in% class(res))
})

#
# Done
#

# context("lmerSLMADS2::arg::shutdown")

# context("lmerSLMADS2::arg::done")
