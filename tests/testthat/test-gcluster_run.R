test_that("gcluster.run2 passes the set variables by name, never the whole environment", {
    withr::local_envvar(GCLUSTER_TEST_A = "1", GCLUSTER_TEST_B = NA, GCLUSTER_TEST_C = "x,y")
    expect_equal(gcluster_env_flag(c("GCLUSTER_TEST_A", "GCLUSTER_TEST_B", "GCLUSTER_TEST_C")), "-v GCLUSTER_TEST_A,GCLUSTER_TEST_C")
    expect_equal(gcluster_env_flag("GCLUSTER_TEST_B"), "")
    expect_false(any(grepl(" -V ", deparse(gcluster.run2), fixed = TRUE)))
})
