# Event tables: the EVID/AMT/RATE/CMT columns reach DataModel, the default path
# does not change, and the dosed ODE model reproduces the closed-form fixture.

NLDS_TEST_MODEL_EV <- '
@fixedEffects begin
    cl    = RealNumber(1.0)
    v     = RealNumber(10.0)
    omega = RealNumber(0.3, scale=:log)
    sigma = RealNumber(0.5, scale=:log)
end

@covariates begin
    t = Covariate()
end

@randomEffects begin
    eta_cl = RandomEffect(LogNormal(0.0, omega); column=:ID)
end

@preDifferentialEquation begin
    cli = cl * eta_cl
end

@DifferentialEquation begin
    D(central) ~ -(cli / v) * central
end

@initialDE begin
    central = 0.0
end

@formulas begin
    conc ~ Normal(central(t) / v, sigma)
end
'

# The fixture with its Dose covariate turned into one bolus row per subject at t = 0.
nlds_events <- function(d) {
  dose <- d[!duplicated(d$ID), ]
  dose$t <- 0
  dose$conc <- NA_real_
  out <- rbind(cbind(dose, EVID = 1L, AMT = dose$Dose, RATE = 0, CMT = 1L),
               cbind(d, EVID = 0L, AMT = 0, RATE = 0, CMT = 1L))
  out[order(out$ID, out$t, -out$EVID), names(out) != "Dose"]
}

test_that("nolimitsPrepStringDS passes event columns to DataModel", {
  withr::local_options(nlds_fit_options())
  D <- nlds_events(nlds_test_data())
  b64 <- .ds_encode(NLDS_TEST_MODEL_EV)

  expect_error(nolimitsPrepStringDS("D", b64, "ID", "t", "EVID$x"), "not a plain name")
  expect_error(nolimitsPrepStringDS("D", b64, "ID", "t", "EVID", "DOSE"),
               "event columns must be columns")

  nlds_skip_no_julia()
  prep <- nolimitsPrepStringDS("D", b64, "ID", "t", "EVID", "AMT", "RATE", "CMT")
  ref <- nlds_get_prep()
  expect_equal(prep$names, ref$names)
  expect_equal(prep$n.subjects, ref$n.subjects)
  og <- function(p) {
    as.numeric(.nlds_fun("nlds_objgrad")(p$dm, p$theta0,
                                         .nlds_fun("nlds_method")("laplace", 1L)))[1L]
  }
  expect_equal(og(prep), og(ref), tolerance = 1e-5)
})
