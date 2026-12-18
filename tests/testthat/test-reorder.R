test_that("data settings stay with their fleets", {
  OM  <- AddFleet(TwoFleetOM, "New")
  Fl  <- FleetNames(OM)
  Yrs <- Years(OM, "H")
  Nms <- c(Fl, "Other")
  Value <- array(rep(seq_along(Nms), each = length(Yrs)), c(length(Yrs), length(Nms)),
                 list(Year = Yrs, Index = Nms))
  Index <- IndicesData(Name = Nms, Value = Value, CV = Value / 10, Timing = c(0.1, 0.2, 0.3, 0.4),
                       Units = c("Biomass", "Number", NA, "Recruitment"))
  Catch <- CatchData(Name = Fl, Value = Value[, 1:3], Units = setNames(c("Biomass", "Number", "Biomass"), Fl))
  Comp  <- CompData(Name = Fl, Value = array(1:3, c(1, 3, 2), list(Year = Yrs[1], Fleet = Fl, Age = 0:1)),
                    Classes = setNames(list(0:1, 1:2, 2:3), Fl))
  OM@Data <- list(Data(Years = Yrs, CPUE = Index, Landings = Catch, LandingsAtSize = Comp))

  D   <- Reorder(OM, Fleets = rev(Fl))@Data[[1]]
  New <- c(rev(Fl), "Other")
  ind <- match(New, Nms)
  expect_equal(D@CPUE@Name, New)
  expect_equal(D@CPUE@Value, Value[, New])
  expect_equal(D@CPUE@CV, Value[, New] / 10)
  expect_equal(D@CPUE@Units, Index@Units[ind])
  expect_equal(D@CPUE@Timing, Index@Timing[ind])
  expect_equal(D@Landings@Value, Catch@Value[, rev(Fl)])
  expect_equal(D@Landings@Units, Catch@Units[rev(Fl)])
  expect_equal(D@LandingsAtSize@Value, Comp@Value[, rev(Fl), , drop = FALSE])
  expect_equal(D@LandingsAtSize@Classes, Comp@Classes[rev(Fl)])
})
