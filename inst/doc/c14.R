## ----include = FALSE----------------------------------------------------------
knitr::opts_chunk$set(
  collapse = TRUE,
  comment = "#>"
)

## ----setup, message = FALSE---------------------------------------------------
library("c14")
library("dplyr", warn.conflicts = FALSE)
library("tidyr")
library("ggplot2")

## ----calibrate-single---------------------------------------------------------
c14_calibrate(5000, 30)

## ----calibrate-vector---------------------------------------------------------
ages <- c(5000, 6000, 7000)
errors <- c(30, 40, 50)

c14_calibrate(ages, errors)

## ----calibrate-pipe-----------------------------------------------------------
shub1_c14 |>
  mutate(cal = c14_calibrate(c14_age, c14_error))

## ----cal_hdi------------------------------------------------------------------
shub1_c14 |>
  mutate(
    cal = c14_calibrate(c14_age, c14_error),
    cal_hdi_1sigma = cal_hdi(cal, interval = 0.683)
  ) |>
  select(lab_id, c14_age, c14_error, cal, cal_hdi_1sigma)

## ----cal_hdr------------------------------------------------------------------
c14_calibrate(8800, 30) |>
  cal_hdr()

## ----cal_probability----------------------------------------------------------
x <- c14_calibrate(1116, 30)
cal_probability(x, 970, 1060) # cal BP

## ----cal_mode-----------------------------------------------------------------
shub1_c14 |>
  mutate(
    cal = c14_calibrate(c14_age, c14_error),
    cal_mode = cal_mode(cal)
  ) |>
  select(lab_id, c14_age, c14_error, cal, cal_mode)

## ----plot---------------------------------------------------------------------
shub1_cal <- c14_calibrate(shub1_c14$c14_age, shub1_c14$c14_error)
plot(shub1_cal[1])

## ----plot-multi---------------------------------------------------------------
plot(shub1_cal[1:2])

## ----ggplot-single------------------------------------------------------------
shub1_c14 |>
  slice(1) |>
  mutate(cal = c14_calibrate(c14_age, c14_error)) |>
  mutate(dist = cal_dist(cal)) |>
  unnest(dist) |>
  ggplot(aes(x = age, y = pdens)) +
  geom_ribbon(aes(ymin = 0, ymax = pdens)) +
  labs(x = "Calendar age (cal BP)", y = "Probability density") +
  scale_x_reverse()

## ----ggplot-facet, fig.height = 8---------------------------------------------
shub1_c14 |>
  slice(1:6) |>
  mutate(cal = c14_calibrate(c14_age, c14_error)) |>
  mutate(dist = cal_dist(cal)) |>
  unnest(dist) |>
  ggplot(aes(x = age, y = pdens)) +
  geom_ribbon(aes(ymin = 0, ymax = pdens)) +
  facet_wrap(vars(lab_id), ncol = 1, scales = "free_y") +
  labs(x = "Calendar age (cal BP)", y = "Probability density") +
  scale_x_reverse()

## ----cal-sum------------------------------------------------------------------
shub1_cal <- c14_calibrate(shub1_c14$c14_age, shub1_c14$c14_error)

summed <- cal_sum(shub1_cal)

## ----cal-sum-plot, fig.width = 7, fig.height = 4------------------------------
sum_df <- vctrs::vec_data(summed)[[1]]

ggplot(sum_df, aes(x = age, y = pdens)) +
  geom_ribbon(aes(ymin = 0, ymax = pdens), fill = "darkred", alpha = 0.3) +
  geom_line(colour = "darkred") +
  labs(x = "Calendar age (cal BP)", y = "Summed probability") +
  scale_x_reverse() +
  theme_minimal()

## ----cal-sum-method-----------------------------------------------------------
sum(shub1_cal)

## ----cal-density--------------------------------------------------------------
density_est <- cal_density(shub1_cal, bw = 30, times = 10)
density_est

## ----cal-density-plot, fig.width = 7, fig.height = 4--------------------------
ggplot(density_est, aes(x = age, y = .estimate)) +
  geom_ribbon(aes(ymin = .estimate - .error, ymax = .estimate + .error),
              fill = "darkred", alpha = 0.3) +
  geom_line(colour = "darkred") +
  labs(x = "Calendar age (cal BP)", y = "Density") +
  scale_x_reverse() +
  theme_minimal()

## ----cal-density-strata, fig.width = 7, fig.height = 5------------------------
phases <- unique(shub1_c14$phase)

phase_densities <- purrr::map(phases, function(p) {
  idx <- shub1_c14$phase == p
  cal_density(shub1_cal[idx], bw = 30, times = 10) |>
    mutate(phase = p)
}) |> bind_rows()

ggplot(phase_densities, aes(x = age, y = .estimate)) +
  geom_ribbon(aes(ymin = .estimate - .error, ymax = .estimate + .error),
              fill = "steelblue", alpha = 0.3) +
  geom_line(colour = "steelblue") +
  facet_wrap(~phase, ncol = 1) +
  labs(x = "Calendar age (cal BP)", y = "Density") +
  scale_x_reverse() +
  theme_minimal()

