# Bash RC Post Hooks

This directory contains hook snippets sourced after the main interactive-shell setup. It is where most day-to-day shell ergonomics live.

## Contents

* [`.present`](.present) is a marker file used by the surrounding bash configuration layout.
* [`aliases`](aliases) defines shell aliases.  Its research helpers
  (`resfind`, `rescd`, `resgrep`, `resmake`) work on directories under
  `~/work` that contain a `.research` marker file; `resmake` creates the
  marker, and each helper's `--help` lists the others.
  `rse VARIABLE_NAME` prompts for a value without echoing it and exports
  it, keeping secrets out of shell history.
* [`aws`](aws) defines AWS profile and S3 inventory/audit helpers.
* [`docker`](docker) defines `docker-cleanup`, which prunes build cache by age
  first, then size, reporting cache size before each step and on exit.
  Defaults are 50GB and two weeks (336h). For example,
  `docker-cleanup --size 20GB --age 7d`; bare numbers mean GB and weeks.
* [`git-prompt`](git-prompt) and [`git-worktrees`](git-worktrees) add git-aware shell behavior.
* [`glt`](glt) provides tab completion for `glt` and `glw` (see
  [`../../../bin/bin/glt`](../../../bin/bin/glt)).
* [`prompt`](prompt) configures the command prompt.
* [`rsync`](rsync) defines rsync-related helpers.

## AWS helper dependencies

The helpers in [`aws`](aws) require an AWS CLI release whose `s3api
list-buckets` output includes `BucketRegion` (as current AWS CLI v2 releases
do), authenticated AWS credentials, and network access to AWS.  The caller
needs permission for the operations it invokes:

* `sts:GetCallerIdentity`
* `s3:ListAllMyBuckets`
* `s3:GetAccountPublicAccessBlock`
* `s3:GetBucketPublicAccessBlock`
* `s3:GetBucketPolicyStatus`

`aws-s3-list` and `aws-s3-audit` also use `column`, normally supplied by the
Linux `util-linux` package.  The audit requires Bash 4.3 or newer for `wait -n`.
It makes two AWS requests per bucket and queries up to eight buckets in
parallel by default; set `AWS_S3_AUDIT_JOBS` to a positive integer to change
that limit.

`aws-s3-account-block` must address an S3 Control regional endpoint even
though account-level Block Public Access applies globally.  It selects a
region in this order: its optional positional argument, `AWS_REGION`,
`AWS_DEFAULT_REGION`, the active AWS profile's configured region, and finally
`us-east-1`.
