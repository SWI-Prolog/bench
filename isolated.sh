#!/bin/bash
#
# Run compare.pl on an isolated CPU core (Linux, systemd, cgroup v2)
#
# Usage: ./isolated.sh [compare.pl option ...] [system ...]
#        ./isolated.sh --restore
#
# Environment:
#   CPU=N       CPU to run the benchmarks on (default 7).  Its SMT
#               sibling(s) are reserved as well.
#   NOTURBO=1   Also disable CPU boost/turbo during the run
#
# The script re-executes itself as root using sudo, so the password is
# asked once at the start and restoring needs no sudo.  As root it
#
#   - Restricts system.slice, user.slice and init.scope to the other CPUs
#   - Sets the cpufreq governor of all CPUs to `performance`
#   - Optionally disables boost
#
# It then runs `swipl compare.pl --cpu=$CPU "$@"` as the calling user in
# a scope that may only use the reserved core and restores all settings
# when done, also on errors and Ctrl-C.
#
# The original settings are saved in $STATE before anything is changed
# and the file is removed after a successful restore.  If the script was
# killed or restoring failed, the next run uses the saved settings
# rather than the current ones, and `--restore` only restores them.
# As /run is cleared at boot, the file never outlives the settings.

set -eu

# Become root, passing the calling user's identity and environment
if [ "$(id -u)" != 0 ]; then
  exec sudo -- env \
       CPU="${CPU:-}" NOTURBO="${NOTURBO:-}" \
       BENCH_UID="$(id -u)" BENCH_GID="$(id -g)" \
       BENCH_USER="$USER" BENCH_HOME="$HOME" BENCH_PATH="$PATH" \
       BENCH_LANG="${LANG:-C.UTF-8}" BENCH_TERM="${TERM:-dumb}" \
       "$(readlink -f "$0")" "$@"
fi
MODE=run
if [ "${1:-}" = --restore ]; then
  MODE=restore
elif [ -z "${BENCH_UID:-}" ]; then	# started as `sudo ./isolated.sh`
  if [ -z "${SUDO_UID:-}" ] || [ "$SUDO_UID" = 0 ]; then
    echo "Run as a normal user; the benchmarks must not run as root" >&2
    exit 1
  fi
  BENCH_UID=$SUDO_UID
  BENCH_GID=$SUDO_GID
  BENCH_USER=$SUDO_USER
  BENCH_HOME=$(getent passwd "$SUDO_USER" | cut -d: -f6)
  BENCH_PATH=$PATH
  BENCH_LANG=${LANG:-C.UTF-8}
  BENCH_TERM=${TERM:-dumb}
fi

CPU=${CPU:-7}
NOTURBO=${NOTURBO:-0}

SYSCPU=/sys/devices/system/cpu
UNITS="system.slice user.slice init.scope"
SLICE=bench.slice
STATE=/run/isolated-bench.state

cd "$(dirname "$0")"

if [ $MODE = run ] && [ ! -d "$SYSCPU/cpu$CPU/topology" ]; then
  echo "CPU $CPU does not exist" >&2
  exit 1
fi

# Expand a CPU list such as 0-3,8 into one CPU per line
expand_cpus()
{ local part
  for part in ${1//,/ }; do
    case $part in
      *-*) seq "${part%-*}" "${part#*-}" ;;
      *)   echo "$part" ;;
    esac
  done
}


if [ -e "$SYSCPU/cpufreq/boost" ]; then
  BOOSTFILE=$SYSCPU/cpufreq/boost; BOOSTOFF=0
elif [ -e "$SYSCPU/intel_pstate/no_turbo" ]; then
  BOOSTFILE=$SYSCPU/intel_pstate/no_turbo; BOOSTOFF=1
else
  BOOSTFILE=
fi

declare -A allowed governor epp
boost=

# Save the current settings to $STATE
save_state()
{ local u f
  for u in $UNITS; do
    allowed[$u]=$(systemctl show -p AllowedCPUs --value "$u")
  done
  for f in $SYSCPU/cpu[0-9]*/cpufreq; do
    [ -r "$f/scaling_governor" ] && governor[$f]=$(cat "$f/scaling_governor")
    [ -r "$f/energy_performance_preference" ] &&
      epp[$f]=$(cat "$f/energy_performance_preference")
  done
  [ -n "$BOOSTFILE" ] && boost=$(cat "$BOOSTFILE")
  { declare -p allowed governor epp boost; } > "$STATE.tmp"
  mv "$STATE.tmp" "$STATE"
}

# Restore the settings from $STATE and delete it if all went well
restore()
{ local u f ok=true
  echo "Restoring system settings" >&2
  for u in "${!allowed[@]}"; do
    systemctl set-property --runtime "$u" "AllowedCPUs=${allowed[$u]}" ||
      ok=false
  done
  for f in "${!governor[@]}"; do
    echo "${governor[$f]}" > "$f/scaling_governor" || ok=false
  done
  for f in "${!epp[@]}"; do	# after the governor, which may reset EPP
    echo "${epp[$f]}" > "$f/energy_performance_preference" || ok=false
  done
  if [ -n "$BOOSTFILE" ] && [ -n "$boost" ]; then
    echo "$boost" > "$BOOSTFILE" || ok=false
  fi
  if $ok; then
    rm -f "$STATE"
  else
    echo "Restoring failed; kept $STATE.  Retry using $0 --restore" >&2
  fi
}

if [ -e "$STATE" ]; then
  echo "Found $STATE from an unfinished run; using its saved settings" >&2
  source "$STATE"
  if [ $MODE = restore ]; then
    restore
    exit 0
  fi
elif [ $MODE = restore ]; then
  echo "Nothing to restore: $STATE does not exist" >&2
  exit 0
else
  for u in $UNITS; do
    if [ -n "$(systemctl show -p AllowedCPUs --value "$u")" ]; then
      echo "$u is restricted to some CPUs, but there is no $STATE." >&2
      echo "Possibly left over from an older version of this script." >&2
      echo "Reset the units and governors by hand or reboot." >&2
      exit 1
    fi
  done
  save_state
fi

restored=false
on_exit()
{ $restored && return
  restored=true
  restore
}
trap on_exit EXIT
trap 'exit 130' INT TERM

RESERVED=$(cat "$SYSCPU/cpu$CPU/topology/thread_siblings_list")
OTHERS=$(expand_cpus "$(cat $SYSCPU/online)" |
	 grep -vxF -f <(expand_cpus "$RESERVED") |
	 paste -sd, -)

echo "Benchmarking on CPU $CPU; reserved $RESERVED; others on $OTHERS" >&2

for u in $UNITS; do
  systemctl set-property --runtime "$u" "AllowedCPUs=$OTHERS"
done
for f in "${!governor[@]}"; do
  echo performance > "$f/scaling_governor"
done
if [ "$NOTURBO" = 1 ] && [ -n "$BOOSTFILE" ]; then
  echo $BOOSTOFF > "$BOOSTFILE"
fi

# Run as the calling user in our own top-level slice.  A scope in
# system.slice cannot use the reserved CPUs.
status=0
systemd-run --quiet --scope --slice="$SLICE" \
     -p AllowedCPUs="$RESERVED" \
     --uid="$BENCH_UID" --gid="$BENCH_GID" -- \
     env -i HOME="$BENCH_HOME" USER="$BENCH_USER" LOGNAME="$BENCH_USER" \
	    PATH="$BENCH_PATH" LANG="$BENCH_LANG" TERM="$BENCH_TERM" \
	    swipl compare.pl "$@" --cpu="$CPU" || status=$?
exit $status
