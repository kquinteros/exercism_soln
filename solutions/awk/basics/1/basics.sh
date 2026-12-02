#!/bin/sh

# You will implement this exercise with a shell script that contains some awk commands.
# In subsequent exercises, the solution file will contains only awk code.
#
# You have 4 tasks to solve.
# Replace the `{exit}` action with awk code to solve the task.

## task 1
awk '
    BEGIN { FS = ":" }
    { print $1 }
' passwd

## task 2
awk '
    BEGIN { FS = ":" }{print NR}' passwd



## task 3
## use awk -F: it is equal to BEGIN {FS = ':'}
awk '
    BEGIN { FS = ":" }
    # returns true if the text starts with the prefix
    function isValidHome(path) {
        return path ~ /^\/(home|root)(\/|$)/
    }
    !isValidHome($6) { print }
' passwd

## task 4
awk '
    BEGIN { FS = ":" }
    # returns true if the text starts with the prefix
    function isValidHome(path) {
        return path ~ /^\/(home|root)(\/|$)/
    }
    function isBash(text){
        return text ~ /\/bash$/
    }
    isValidHome($6) && isBash($NF) { print }
' passwd