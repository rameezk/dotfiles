if [ -n "$HC_TERMINAL_ID" ]; then
  fuel_dir="$HOME/.local/state/herdr-fuel"
  fuel_file="$fuel_dir/$HC_TERMINAL_ID.json"
  mkdir -p "$fuel_dir"
  if echo "$input" | jq -c '{
      harness: "claude",
      model: .model.display_name,
      tokens: ((.context_window.current_usage // {}) | ((.input_tokens // 0) + (.cache_creation_input_tokens // 0) + (.cache_read_input_tokens // 0))),
      window: .context_window.context_window_size,
      at: (now | floor)
    }' > "$fuel_file.tmp" 2>/dev/null; then
    mv "$fuel_file.tmp" "$fuel_file"
  else
    rm -f "$fuel_file.tmp"
  fi
fi
