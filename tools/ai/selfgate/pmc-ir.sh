# Sourced inside ir_once/ir_window, including copies extracted by intake.
# All paths resolve from the measured tree and the caller's private work dir.
selfgate_pmc_prepare() {
  local source_dir=${ir_tools:-tools/ai/selfgate}
  if [ ! -x "$work/pmcrun" ] || [ "$source_dir/pmcrun.c" -nt "$work/pmcrun" ]; then
    local compiler_cpu=${cpus:-${cpu:-${SELFGATE_CPUS:-0}}}
    taskset -c "${compiler_cpu%%[,-]*}" gcc -O2 -Wall -Wextra \
      -o "$work/pmcrun" "$source_dir/pmcrun.c" || return
  fi
}
selfgate_pmc_refs() {
  awk '/^instr=[0-9]+ rc=0$/ { sub(/^instr=/, "", $1); refs=$1; count++ }
       END { if (count == 1) print refs; else exit 1 }' "$1"
}
