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

# context("glmSLMADS.assign::arg::setup")

set.standard.disclosure.settings()

load(file = 'data_files/CNSIM/CNSIM1.rda')
D <- study1

call.glmSLMADS.assign <- function(family) {
    suppressWarnings(suppressMessages(glmSLMADS.assign(LAB_TSC ~ LAB_HDL, family, "NULL", "NULL", "D")))
}

#
# Tests
#

# context("glmSLMADS.assign::arg::family not permitted")
test_that("glmSLMADS.assign family not permitted", {
    expect_error(call.glmSLMADS.assign("list"), "The 'family' argument is not one of the families of ds.glmSLMA")
    expect_error(call.glmSLMADS.assign(c("gaussian", "poisson")), "The 'family' argument is not one of the families of ds.glmSLMA")
    expect_error(call.glmSLMADS.assign(NULL), "The 'family' argument is not one of the families of ds.glmSLMA")
})

#
# Done
#

# context("glmSLMADS.assign::arg::shutdown")

# context("glmSLMADS.assign::arg::done")
