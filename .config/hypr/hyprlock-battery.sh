#!/usr/bin/env bash
# Outputs battery percentage and time remaining from sysfs for hyprlock.
# Prints nothing on machines without a system battery.

set -euo pipefail

format_minutes() {
    local total_mins=$1
    if (( total_mins < 1 )); then
        echo "<1m"
        return
    fi
    local hours=$(( total_mins / 60 ))
    local mins=$(( total_mins % 60 ))
    if (( hours > 0 && mins > 0 )); then
        echo "${hours}h ${mins}m"
    elif (( hours > 0 )); then
        echo "${hours}h"
    else
        echo "${mins}m"
    fi
}

found=0
total_now=0
total_full=0
total_rate=0
cap_sum=0
cap_count=0
state=""

shopt -s nullglob
for bat in /sys/class/power_supply/*; do
    [[ -r "$bat/type" ]] || continue
    [[ "$(<"$bat/type")" == "Battery" ]] || continue

    # Skip peripheral batteries (wireless mice, keyboards, etc.)
    if [[ -r "$bat/scope" ]] && [[ "$(<"$bat/scope")" == "Device" ]]; then
        continue
    fi
    if [[ -r "$bat/present" ]] && [[ "$(<"$bat/present")" != "1" ]]; then
        continue
    fi

    found=1

    if [[ -r "$bat/status" ]]; then
        s=$(tr '[:upper:]' '[:lower:]' < "$bat/status")
        if [[ "$s" == "charging" ]]; then
            state="charging"
        elif [[ "$s" == "discharging" && "$state" != "charging" ]]; then
            state="discharging"
        elif [[ -z "$state" ]]; then
            state="$s"
        fi
    fi

    if [[ -r "$bat/energy_now" && -r "$bat/energy_full" ]]; then
        total_now=$(( total_now + $(<"$bat/energy_now") ))
        total_full=$(( total_full + $(<"$bat/energy_full") ))
        if [[ -r "$bat/power_now" ]]; then
            p=$(<"$bat/power_now")
            total_rate=$(( total_rate + ${p#-} ))
        fi
    elif [[ -r "$bat/charge_now" && -r "$bat/charge_full" ]]; then
        total_now=$(( total_now + $(<"$bat/charge_now") ))
        total_full=$(( total_full + $(<"$bat/charge_full") ))
        if [[ -r "$bat/current_now" ]]; then
            c=$(<"$bat/current_now")
            total_rate=$(( total_rate + ${c#-} ))
        fi
    elif [[ -r "$bat/capacity" ]]; then
        cap_sum=$(( cap_sum + $(<"$bat/capacity") ))
        cap_count=$(( cap_count + 1 ))
    fi
done

(( found == 1 )) || exit 0

if (( total_full > 0 )); then
    pct=$(awk -v n="$total_now" -v f="$total_full" 'BEGIN {p = n * 100 / f; if (p > 100) p = 100; printf "%.0f", p}')
elif (( cap_count > 0 )); then
    pct=$(( cap_sum / cap_count ))
else
    exit 0
fi

time_str=""
if (( total_rate > 0 )); then
    rem=0
    if [[ "$state" == "discharging" ]]; then
        rem=$total_now
    elif [[ "$state" == "charging" ]] && (( total_full > total_now )); then
        rem=$(( total_full - total_now ))
    fi
    if (( rem > 0 )); then
        calc_mins=$(awk -v rem="$rem" -v rate="$total_rate" 'BEGIN {printf "%.0f", (rem / rate) * 60}')
        # Ignore bogus spikes (> 100h)
        if (( calc_mins > 0 && calc_mins <= 6000 )); then
            time_str=$(format_minutes "$calc_mins")
        fi
    fi
fi

case "${state:-unknown}" in
    discharging)
        if [[ -n "$time_str" ]]; then
            echo "${pct}% (${time_str} left)"
        else
            echo "${pct}%"
        fi
        ;;
    charging)
        if [[ -n "$time_str" ]]; then
            echo "${pct}% (charging, ${time_str})"
        else
            echo "${pct}% (charging)"
        fi
        ;;
    full)
        echo "${pct}% (full)"
        ;;
    "not charging")
        echo "${pct}% (not charging)"
        ;;
    *)
        echo "${pct}%"
        ;;
esac
