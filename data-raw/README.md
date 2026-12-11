# Raw deployment data (not shipped with the package)

Full Wildlife Computers portal downloads used during development. These are
excluded from the package build (`.Rbuildignore`). Plan: migrate to a GCS
bucket (gs://<bucket>/wcUtils/deployments/) and remove from git; trimmed
fixtures for tests live in tests/testthat/fixtures/.
