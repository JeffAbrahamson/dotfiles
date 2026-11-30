# Bin Tests

This directory contains tests and fixtures for scripts under [`../bin/`](../bin/README.md). The mix of shell and Python tests reflects the mix of implementation styles in the executable directory.

## Contents

* [`Makefile`](Makefile) is the main entry point for the bin-specific test run.
* [`bandwidth-history-test/`](bandwidth-history-test) provides fixture files for bandwidth history processing.
* [`compare-sum-lists`](compare-sum-lists) and related golden files cover the checksum comparison tool.
* [`git-branch-properties`](git-branch-properties) covers `git-branch-properties --set-main` with a fake `gh` that serves JSON fixtures by API endpoint, so no real repository is touched.
