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

# context("lmerSLMADS.assign::arg::setup")

set.standard.disclosure.settings()

load(file = 'data_files/CNSIM/CNSIM1.rda')
D <- study1
D$group <- rep(1:10, length.out = nrow(D))
D$weight <- rep(c(1, 2), length.out = nrow(D))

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

call.lmerSLMADS.assign <- function(formula) {
    suppressWarnings(suppressMessages(lmerSLMADS.assign(encode.formula(formula), NULL, NULL, "D", TRUE, NULL, NULL, NULL, 0)))
}

#
# Tests
#

# context("lmerSLMADS.assign::arg::formula function not permitted")
test_that("lmerSLMADS.assign formula function not permitted", {
    expect_error(call.lmerSLMADS.assign("LAB_TSC ~ nchar(LAB_HDL) + (1 | group)"),
                 "The 'formula' argument calls a function that is not permitted: nchar")
    expect_error(call.lmerSLMADS.assign("LAB_TSC ~ LAB_HDL + (1 | nchar(group))"),
                 "The 'formula' argument calls a function that is not permitted: nchar")
})

# context("lmerSLMADS.assign::arg::formula not a formula")
test_that("lmerSLMADS.assign formula not a formula", {
    expect_error(call.lmerSLMADS.assign("(LAB_TSC ~ LAB_HDL)"), "The 'formula' argument must be a formula")
})

# context("lmerSLMADS.assign::arg::formula permitted")
test_that("lmerSLMADS.assign formula permitted", {
    res <- call.lmerSLMADS.assign("LAB_TSC ~ LAB_HDL + (1 | group)")

    expect_true("lmerMod" %in% class(res))

    res <- call.lmerSLMADS.assign("LAB_TSC ~ log(LAB_HDL) + (1 | group)")

    expect_true("lmerMod" %in% class(res))
})

# context("lmerSLMADS.assign::arg::weights")
test_that("lmerSLMADS.assign weights", {
    res <- suppressWarnings(suppressMessages(
        lmerSLMADS.assign(encode.formula("LAB_TSC ~ LAB_HDL + (1 | group)"), NULL, "D$weight", "D", TRUE, NULL, NULL, NULL, 0)))

    expect_true("lmerMod" %in% class(res))

    direct <- suppressWarnings(suppressMessages(
        lme4::lmer(LAB_TSC ~ LAB_HDL + (1 | group), data = D, weights = D$weight)))

    expect_equal(lme4::fixef(res), lme4::fixef(direct))
})

#
# Done
#

# context("lmerSLMADS.assign::arg::shutdown")

# context("lmerSLMADS.assign::arg::done")
