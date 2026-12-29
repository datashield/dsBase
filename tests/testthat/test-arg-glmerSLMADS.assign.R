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

# context("glmerSLMADS.assign::arg::setup")

set.standard.disclosure.settings()

load(file = 'data_files/CNSIM/CNSIM1.rda')
D <- study1
D$group <- rep(1:10, length.out = nrow(D))
D$BIN <- as.numeric(D$LAB_TSC > 5.8)
D$COUNT <- round(D$LAB_TSC)

# the encoding that ds.glmerSLMA applies to the formula
encode.formula <- function(formula) {
    formula <- gsub("|", "xxx", formula, fixed = TRUE)
    formula <- gsub("(", "yyy", formula, fixed = TRUE)
    formula <- gsub(")", "zzz", formula, fixed = TRUE)
    formula <- gsub("/", "ppp", formula, fixed = TRUE)
    formula <- gsub(":", "qqq", formula, fixed = TRUE)
    formula <- gsub(" ", "", formula, fixed = TRUE)
    stats::as.formula(formula)
}

call.glmerSLMADS.assign <- function(formula, family = "binomial") {
    suppressWarnings(suppressMessages(glmerSLMADS.assign(encode.formula(formula), NULL, NULL, "D", family)))
}

#
# Tests
#

# context("glmerSLMADS.assign::arg::formula function not permitted")
test_that("glmerSLMADS.assign formula function not permitted", {
    expect_error(call.glmerSLMADS.assign("BIN ~ nchar(LAB_HDL) + (1 | group)"),
                 "The 'formula' argument calls a function that is not permitted: nchar")
    expect_error(call.glmerSLMADS.assign("BIN ~ LAB_HDL + (1 | nchar(group))"),
                 "The 'formula' argument calls a function that is not permitted: nchar")
})

# context("glmerSLMADS.assign::arg::family not permitted")
test_that("glmerSLMADS.assign family not permitted", {
    expect_error(call.glmerSLMADS.assign("BIN ~ LAB_HDL + (1 | group)", family = "list"),
                 "The 'family' argument must be 'binomial' or 'poisson'")
    expect_error(call.glmerSLMADS.assign("BIN ~ LAB_HDL + (1 | group)", family = c("binomial", "poisson")),
                 "The 'family' argument must be 'binomial' or 'poisson'")
})

# context("glmerSLMADS.assign::arg::formula not a formula")
test_that("glmerSLMADS.assign formula not a formula", {
    expect_error(call.glmerSLMADS.assign("(BIN ~ LAB_HDL)"), "The 'formula' argument must be a formula")
})

# context("glmerSLMADS.assign::arg::formula permitted")
test_that("glmerSLMADS.assign formula permitted", {
    res <- call.glmerSLMADS.assign("BIN ~ LAB_HDL + (1 | group)")

    expect_true("glmerMod" %in% class(res))

    res <- call.glmerSLMADS.assign("BIN ~ log(LAB_HDL) + (1 | group)")

    expect_true("glmerMod" %in% class(res))

    res <- call.glmerSLMADS.assign("COUNT ~ LAB_HDL + (1 | group)", family = "poisson")

    expect_true("glmerMod" %in% class(res))
})

#
# Done
#

# context("glmerSLMADS.assign::arg::shutdown")

# context("glmerSLMADS.assign::arg::done")
