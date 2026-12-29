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

# context("glmSLMADS2::arg::setup")

set.standard.disclosure.settings()

load(file = 'data_files/CNSIM/CNSIM1.rda')
D <- study1

call.glmSLMADS2 <- function(family) {
    suppressWarnings(suppressMessages(glmSLMADS2(LAB_TSC ~ LAB_HDL, family, NULL, NULL, "newobj", "D")))
}

#
# Tests
#

# context("glmSLMADS2::arg::family not permitted")
test_that("glmSLMADS2 family not permitted", {
    expect_error(call.glmSLMADS2("list"), "The 'family' argument is not one of the families of ds.glmSLMA")
    expect_error(call.glmSLMADS2(c("gaussian", "poisson")), "The 'family' argument is not one of the families of ds.glmSLMA")
    expect_error(call.glmSLMADS2(NULL), "The 'family' argument is not one of the families of ds.glmSLMA")
})

#
# Done
#

# context("glmSLMADS2::arg::shutdown")

# context("glmSLMADS2::arg::done")
