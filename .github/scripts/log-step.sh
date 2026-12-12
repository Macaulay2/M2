# Source at the start of a build step in a GitHub Actions workflow.
# Copies the step's output to $RUNNER_TEMP/build.log and, if the step
# fails, runs summarize-failures.py so that the annotations appear at
# the end of the failing step's log.

# use a fifo rather than >(tee ...) so we can wait for tee in bash 3.2
log_fifo="$RUNNER_TEMP/log-step.fifo"
rm -f "$log_fifo"
mkfifo "$log_fifo"
tee -a "$RUNNER_TEMP/build.log" < "$log_fifo" &
log_tee=$!
exec 3>&1 4>&2 > "$log_fifo" 2>&1

summarize_on_failure() {
    status=$?
    # close the fifo and wait for tee to finish writing the log
    exec 1>&3 2>&4
    wait $log_tee
    rm -f "$log_fifo"
    if [ $status -ne 0 ]; then
	python3 "$GITHUB_WORKSPACE/.github/scripts/summarize-failures.py" \
		--log "$RUNNER_TEMP/build.log"
    fi
    exit $status
}
trap summarize_on_failure EXIT
