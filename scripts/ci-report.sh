#!/bin/sh
set -eu

label=$1
result=$2
title=$3
run="$GITHUB_SERVER_URL/$GITHUB_REPOSITORY/actions/runs/$GITHUB_RUN_ID"
issue=$(gh issue list --label "$label" --state open --json number --jq '.[0].number // empty')

if [ "$result" = success ]; then
	[ -z "$issue" ] || gh issue close "$issue" --comment "Passing again: $run"
elif [ -n "$issue" ]; then
	gh issue comment "$issue" --body "Still failing: $run"
else
	gh label create "$label" --color B60205 --force >/dev/null
	gh issue create --label "$label" --title "$title" --body "Failing since $run"
fi
