#!/bin/sh
# Restarts a service that is running but no longer answers GET /health.
#
#   sh tools/watchdog.sh <service> [failures] [grace_seconds]    (defaults 3 and 180)
#
# Run once a minute by the akilimo-health@<service> timer. systemd restarts a service that exits, but not one that
# hangs: the process is alive, so Restart= never applies. This covers that case.
#
# - A failed check is counted in /run/akilimo-health-<service>.count; a good check resets it to 0.
# - After <failures> checks in a row the service is restarted, a line is written to the journal at priority err
#   (tag akilimo-health) and the script exits 1, so the unit shows as failed.
# - Nothing is done while the service is stopped or still starting (systemd and Restart= handle those), or during
#   <grace_seconds> after it started, because the API takes a while to load its data.
# - The port comes from the same lookup as the deploy's check (tools/check_health.sh).
#
# Exits 0 when healthy or when nothing needed doing, 1 after a restart, 2 on a usage error.

service="$1"
max_failures="${2:-3}"
grace_s="${3:-180}"

if [ -z "$service" ]; then
  echo "Usage: sh tools/watchdog.sh <service> [failures] [grace_seconds]" >&2
  exit 2
fi

# The service's own app directory, as the unit sets it, for the port lookup
app_dir="$(systemctl show -p WorkingDirectory --value "$service" 2>/dev/null)"

# Load configured_port() without running the deploy check
CHECK_HEALTH_LIB=1
. "$(dirname "$0")/check_health.sh"
port="$(configured_port)"

state="/run/akilimo-health-${service}.count"
count="$(cat "$state" 2>/dev/null || echo 0)"

active="$(systemctl show -p ActiveState --value "$service" 2>/dev/null)"
if [ "$active" != "active" ]; then
  # Stopped, failed or restarting: systemd is handling it
  echo 0 > "$state"
  exit 0
fi

# Seconds since the main process started
main_pid="$(systemctl show -p MainPID --value "$service" 2>/dev/null)"
age="$(ps -o etimes= -p "$main_pid" 2>/dev/null | tr -d ' ')"
if [ -n "$age" ] && [ "$age" -lt "$grace_s" ]; then
  exit 0
fi

if curl -fsS --connect-timeout 3 --max-time 10 "http://127.0.0.1:$port/health" >/dev/null 2>&1; then
  echo 0 > "$state"
  exit 0
fi

count=$((count + 1))
echo "$count" > "$state"

if [ "$count" -lt "$max_failures" ]; then
  logger -t akilimo-health -p user.warning "$service did not answer /health on port $port ($count of $max_failures)"
  exit 0
fi

logger -t akilimo-health -p user.err "$service did not answer /health on port $port $count times in a row: restarting it"
echo 0 > "$state"
systemctl restart "$service"
exit 1
