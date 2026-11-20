context('Visual tests')

## levels ordered best to worst, PD and NE last
lv <- c('sCR', 'CR', 'VGPR', 'PR', 'MR', 'SD', 'PD', 'NE')
rs <- function(...) factor(c(...), levels = lv)
dts <- function(n) as.Date('2024-01-01') + 30 * (seq_len(n) - 1L)

test_that('PD at first assessment: never progression-free', {
  r <- response(dts(3), rs('PD', 'PD', 'PD'))
  expect_true(is.na(r$unconfirmed$dt_lastprogfree))
})

test_that('first_best_any is NA when there is no response', {
  r <- response(dts(3), rs('PD', 'PD', 'NE'))
  expect_true(is.na(r$unconfirmed$first_best_any))
  expect_true(is.na(r$unconfirmed$dt_first_best_any))
})

test_that('unconfirmed best response ignores responses after first PD', {
  ## PR, PD, CR, CR - unconfirmed best should be PR (CR came after progression)
  r <- response(dts(4), rs('PR', 'PD', 'CR', 'CR'))
  expect_equal(as.character(r$unconfirmed$response_best_first), 'PR')
  expect_equal(r$unconfirmed$dt_last, dts(4)[1])
})

test_that('an unconfirmed PD at first visit does not wipe out confirmed response', {
  ## single PD is not confirmed PD, so confirmed CR afterwards should count
  r <- response(dts(4), rs('PD', 'PR', 'CR', 'CR'))
  expect_equal(as.character(r$confirmed$response_best_first), 'CR')
})

test_that('confirmed dt_lastprogfree uses confirmed progression when nothing is confirmed', {
  ## PR, PD, PR: nothing confirmed, and the single PD is not confirmed PD
  r <- response(dts(3), rs('PR', 'PD', 'PR'))
  expect_true(is.na(r$confirmed$dt_prog))
  expect_equal(r$confirmed$dt_lastprogfree, dts(3)[3])
})

test_that('works when no level matches no_confirm', {
  lv2 <- c('CR', 'PR', 'PD')
  expect_no_error(
    response(dts(3), factor(c('PR', 'PR', 'CR'), levels = lv2))
  )
})

test_that('bsf_confirmed has the same columns as bsf_unconfirmed', {
  r <- response(dts(3), rs('PR', 'PR', 'CR'))
  expect_setequal(names(r$bsf_confirmed), names(r$bsf_unconfirmed))
})

test_that('output columns are the same whether or not anything is confirmed', {
  a <- response(dts(3), rs('PR', 'PR', 'CR'))  # confirmed rows exist
  b <- response(dts(3), rs('PR', 'SD', 'PR'))  # nothing confirmed besides SD
  c <- response(dts(2), rs('PR', 'PD'))        # nothing confirmed at all
  expect_identical(names(a$bsf_confirmed), names(c$bsf_confirmed))
  expect_identical(names(a$confirmed), names(c$confirmed))
})

test_that('n_prog = 0 means a single PD counts as confirmed progression', {
  r <- response(dts(2), rs('PR', 'PD'), n_prog = 0L)
  expect_equal(r$confirmed$dt_prog, dts(2)[2])
})

test_that('n_confirm = 2: response confirmed when both later visits are as good or better', {
  ## PR, CR, PR - both follow-ups are >= PR, so the first PR is confirmed
  r <- response(dts(3), rs('PR', 'CR', 'PR'), n_confirm = 2L)
  expect_equal(as.character(r$confirmed$response_first), 'PR')
})

test_that('missing response at end is not reported as the last response', {
  r <- response(dts(3), rs('PR', 'PR', NA))
  expect_equal(as.character(r$unconfirmed$response_last), 'PR')
})

test_that('NE between two CRs does not block confirmation', {
  ## Criteria-dependent: many criteria (e.g. IMWG) let NE/missing visits be
  ## skipped when confirming. Keep only if that matches your criteria.
  r <- response(dts(3), rs('CR', 'NE', 'CR'))
  expect_equal(as.character(r$confirmed$response_first), 'CR')
})
