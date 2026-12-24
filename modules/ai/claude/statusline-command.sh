#!/usr/bin/env bash

input=$(cat)

model=$(echo "$input" | jq -r '.model.display_name')
effort=$(echo "$input" | jq -r '.effort.level // empty')
percent=$(echo "$input" | jq -r '.context_window.used_percentage // empty | round')
window_size=$(echo "$input" | jq -r '.context_window.context_window_size // 0')
input_tokens=$(echo "$input" | jq -r '.context_window.total_input_tokens // 0')
output_tokens=$(echo "$input" | jq -r '.context_window.total_output_tokens // 0')

reset=$'\033[0m'
dim=$'\033[2m'

format_tokens() {
  local tokens=$1
  if [ "$tokens" -ge 1000000 ]; then
    printf "%d.%dM" $((tokens / 1000000)) $((tokens % 1000000 / 100000))
  elif [ "$tokens" -ge 1000 ]; then
    printf "%d.%dk" $((tokens / 1000)) $((tokens % 1000 / 100))
  else
    printf "%d" "$tokens"
  fi
}

heat_color() {
  if [ "$1" -lt 50 ]; then
    echo 32
  elif [ "$1" -lt 80 ]; then
    echo 33
  else
    echo 31
  fi
}

model_color() {
  case "$1" in
    *Fable*) echo 35 ;;
    *Opus*) echo 33 ;;
    *Sonnet*) echo 34 ;;
    *Haiku*) echo 32 ;;
    *) echo 35 ;;
  esac
}

effort_meter() {
  local level color label=$1 bars=(▁ ▃ ▅ ▆ █) lit="" unlit="" i
  case "$1" in
    low) level=1 color=36 ;;
    medium) level=2 color=32 ;;
    high) level=3 color=33 ;;
    xhigh) level=4 color=31 ;;
    max) level=5 color=31 label=$'\033[1;7m MAX ' ;;
    *)
      printf '%s' "$label"
      return
      ;;
  esac
  for i in 0 1 2 3 4; do
    if [ "$i" -lt "$level" ]; then
      lit+="${bars[$i]}"
    else
      unlit+="${bars[$i]}"
    fi
  done
  printf '\033[%sm%s%s%s%s%s ' "$color" "$lit" "$reset" "$dim" "$unlit" "$reset"
  printf '\033[%sm%s%s' "$color" "$label" "$reset"
}

gauge() {
  local percent=$1 width=$2 partials=("" ▏ ▎ ▍ ▌ ▋ ▊ ▉) eighths full partial color i
  eighths=$(((percent * width * 8 + 50) / 100))
  if [ "$percent" -gt 0 ] && [ "$eighths" -eq 0 ]; then
    eighths=1
  fi
  full=$((eighths / 8))
  partial=$((eighths % 8))
  for ((i = 0; i < width; i++)); do
    color=$(heat_color $(((2 * i + 1) * 50 / width)))
    if [ "$i" -lt "$full" ]; then
      printf '\033[%sm█%s' "$color" "$reset"
    elif [ "$i" -eq "$full" ] && [ "$partial" -gt 0 ]; then
      printf '\033[%sm%s%s' "$color" "${partials[$partial]}" "$reset"
    else
      printf '%s░%s' "$dim" "$reset"
    fi
  done
}

config_dir="${CLAUDE_CONFIG_DIR%/}"
config_dir="${config_dir:-$HOME/.claude}"
case "$config_dir" in
  "$HOME/.claude") profile="PERSONAL" profile_color="34" ;;
  "$HOME/.claude-work") profile="WORK" profile_color="33" ;;
  *)
    profile=$(basename "$config_dir" | sed 's/^\.//' | tr '[:lower:]' '[:upper:]')
    profile_color="35"
    ;;
esac

output=$(printf '\033[1;%sm▌%s%s  \033[1;%sm%s%s' "$profile_color" "$profile" "$reset" "$(model_color "$model")" "$model" "$reset")
length=$((1 + ${#profile} + 2 + ${#model}))

if [ -n "$effort" ]; then
  output+="  $(effort_meter "$effort")"
  length=$((length + 8 + ${#effort}))
  if [ "$effort" = "max" ]; then
    length=$((length + 2))
  fi
fi

total_tokens=$((input_tokens + output_tokens))
tokens="" limit=""
if [ "$total_tokens" -gt 0 ]; then
  tokens=$(format_tokens "$total_tokens")
  if [ "$window_size" -gt 0 ]; then
    limit="/$(format_tokens "$window_size" | sed 's/\.0//')"
  fi
  length=$((length + 2 + ${#tokens} + ${#limit}))
fi

warning=""
if [ -n "$percent" ]; then
  length=$((length + 4 + ${#percent}))
  if [ "$percent" -ge 85 ]; then
    warning="compact soon"
    length=$((length + 4 + ${#warning}))
  fi

  gauge_width=$((${COLUMNS:-120} - length - 4))
  if [ "$gauge_width" -gt 16 ]; then
    gauge_width=16
  elif [ "$gauge_width" -lt 6 ]; then
    gauge_width=6
  fi

  output+="  $(gauge "$percent" "$gauge_width")"
  output+=$(printf ' \033[1;%sm%s%%%s' "$(heat_color "$percent")" "$percent" "$reset")
fi

if [ -n "$tokens" ]; then
  output+=$(printf '  \033[36m%s%s%s%s%s' "$tokens" "$reset" "$dim" "$limit" "$reset")
fi

if [ -n "$warning" ]; then
  output+=$(printf '  \033[1;31m\xef\x81\xb1 %s%s' "$warning" "$reset")
fi

printf '%s' "$output"
