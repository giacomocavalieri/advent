import advent/internal/timer
import gleam/list
import gleeunit

pub fn main() {
  gleeunit.main()
}

pub fn outlier_detection_test() {
  let samples = [21, 21, 23, 23, 24, 25, 26, 26, 82, 83]

  assert list.map(samples, fn(sample) { timer.is_outlier(sample, samples) })
    == [False, False, False, False, False, False, False, False, True, True]
}

pub fn middle_test() {
  assert timer.sample_median([1.0, 2.0, 3.0]) == Ok(2.0)
  assert timer.sample_median([1.0, 2.0, 3.0, 4.0]) == Ok(2.5)
}

pub fn timer_conversion_test() {
  assert timer.from_us_with_unit(1000, timer.Us)
    == timer.DisplayTime(unit: timer.Us, units: 1000, decimals: 0)

  assert timer.from_us_with_unit(100, timer.Us)
    == timer.DisplayTime(unit: timer.Us, units: 100, decimals: 0)

  assert timer.from_us_with_unit(1000, timer.Ms)
    == timer.DisplayTime(unit: timer.Ms, units: 1, decimals: 0)

  assert timer.from_us_with_unit(1200, timer.Ms)
    == timer.DisplayTime(unit: timer.Ms, units: 1, decimals: 200)
}
