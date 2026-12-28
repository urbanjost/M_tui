#!/usr/bin/env bash
# ==============================================================================
# full_stack_demo.sh - End-to-End Showcase for M_CLI2 + M_TUI2 + M_boxes
#
# Demonstrates:
#   1. Unified CLI + TUI option parsing via getargs(1) (pass -? or --post)
#   2. Automatic Bash tab-completion generation via bashc(1)
#   3. Interactive multi-column selection via tui_choose(1)
#   4. Scrollable multi-line confirmation dialog via tui_confirm(1)
#   5. Paged & searchable report viewing via tui_log(1)
#
# Try running:
#   ./full_stack_demo.sh -?                  # Open interactive TUI form
#   ./full_stack_demo.sh --help              # Standard Unix man-style help
#   ./full_stack_demo.sh --completion        # Emit bash tab-completion script
#   ./full_stack_demo.sh --wizard            # Guided step-by-step TUI workflow
# ==============================================================================

PROG="$(basename "$0")"

# Single source of truth: prototype line 1 + .help metadata + manual text
read -r -d '' SPEC <<'EOF'
-v F --wizard:w F --completion:C F --project:p "solver_run" --mode:m "balanced" --tol:t 1.0e-6 --dir:d "." --date "2026-12-28"
.help
NAME
   full_stack_demo.sh - End-to-end showcase of getargs, bashc, and tui_* tools

SYNOPSIS
   full_stack_demo.sh [OPTIONS] [FILES...] [-? | --post]

DESCRIPTION
   Demonstrates how a single M_CLI2/M_TUI2 prototype powers command-line flags,
   a full-screen TUI form (-?), bash tab-completion (--completion), and
   standalone interactive TUI applets (tui_choose, tui_confirm, tui_log).

OPTIONS
.help arg="project" label="Project Name" order=10 &
  description="Identifier used in the generated summary report"
   -p, --project NAME    Project identifier (default: solver_run).

.help arg="mode" label="Execution Profile" order=20 &
  choices="fast,balanced,accurate" &
  description="Selects solver speed vs. accuracy preset"
   -m, --mode MODE       Execution profile: fast, balanced, or accurate.

.help arg="tol" label="Convergence Tolerance" order=30 &
  description="Stopping residual threshold (press [ Pad ] for calculator)"
   -t, --tol VAL         Convergence tolerance (default: 1.0e-6).

.help arg="dir" label="Working Directory" type="dir" order=40 &
  description="Target directory to scan (press [ Pad ] for directory browser)"
   -d, --dir DIR         Target directory (default: current directory).

.help arg="date" label="Run Date" type="date" order=50 &
  description="Scheduled run date (press [ Pad ] for calendar picker)"
   --date YYYY-MM-DD     ISO date stamp (default: 2026-12-28).

.help arg="v" label="Verbose Output" order=60 &
  description="Include per-file line counts in the summary report"
   -v                    Enable verbose diagnostic output.

.help arg="wizard" label="Interactive File Wizard" order=70 &
  description="Interactively pick files with tui_choose if none were passed"
   -w, --wizard          Launch tui_choose file selector before running.

.help arg="completion" label="Emit Bash Completion" order=80 &
  description="Generate bash-completion script via bashc(1) and exit"
   -C, --completion      Output bash completion function to stdout.

.help arg="unnamed" label="Input Files" type="file" order=90 &
  description="Files to inspect (press [ Pad ] for prefix/glob file picker)"
   FILES...              Optional list of files to analyze.
EOF

# 1. Parse command line (or launch full-screen TUI if -? / --post was given)
_opts=$(printf '%s\n' "$SPEC" | getargs "$@")
_rc=$?
if (( _rc != 0 )); then
   [[ -n "$_opts" ]] && printf '%s\n' "$_opts"
   exit $(( _rc == 2 ? 0 : _rc ))
fi
eval "$_opts"
unset _opts _rc

# 2. On-demand Bash tab-completion generation via bashc(1)
if [[ "$completion" == "true" ]]; then
   printf '%s\n' "$SPEC" | bashc --name "$PROG"
   exit 0
fi

# 3. Verify target directory
if [[ ! -d "$dir" ]]; then
   printf '<ERROR>*%s* directory not found: %s\n' "$PROG" "$dir" >&2
   exit 1
fi

# 4. If --wizard was set (or no files were specified in interactive mode),
#    let the user multi-select files using tui_choose(1)
if [[ "$wizard" == "true" || ${#unnamed[@]} -eq 0 ]]; then
   mapfile -t _candidates < <(cd "$dir" && ls -1p | grep -v '/$')
   if (( ${#_candidates[@]} > 0 )); then
      mapfile -t _picked < <(
         printf '%s\n' "${_candidates[@]}" | \
            tui_choose --multi --prompt "Select files in $dir (Space=Toggle, Enter=Done):"
      ) || exit 1
      unnamed=()
      for f in "${_picked[@]}"; do
         unnamed+=("$dir/$f")
      done
   fi
fi

# 5. Build a multi-line execution plan and confirm with tui_confirm(1)
PLAN=$(cat <<EOF
Project   : $project
Mode      : $mode
Tolerance : $tol
Directory : $dir
Run Date  : $date
Verbose   : $v
Files (${#unnamed[@]}):
$(for f in "${unnamed[@]}"; do printf '  - %s\n' "$f"; done)
EOF
)

if ! printf '%s\n' "$PLAN" | tui_confirm --stdin --title "Review Execution Plan" "Generate report for '$project'?"; then
   echo "Cancelled by user."
   exit 1
fi

# 6. Generate the report and display it in tui_log(1) with vi/less search
{
   printf '========================================================================\n'
   printf ' REPORT: %s   |   MODE: %s   |   TOL: %s   |   DATE: %s\n' "$project" "$mode" "$tol" "$date"
   printf '========================================================================\n\n'
   printf 'Directory : %s\n' "$dir"
   printf 'File Count: %d\n\n' "${#unnamed[@]}"

   if (( ${#unnamed[@]} == 0 )); then
      printf '(No files selected.)\n'
   else
      for f in "${unnamed[@]}"; do
         if [[ -f "$f" ]]; then
            lines=$(wc -l < "$f" 2>/dev/null || echo 0)
            bytes=$(wc -c < "$f" 2>/dev/null || echo 0)
            printf '  %-36s  %6d lines   %8d bytes\n' "$(basename "$f")" "$lines" "$bytes"
            if [[ "$v" == "true" ]]; then
               head -n 3 "$f" | sed 's/^/      | /'
               printf '\n'
            fi
         else
            printf '  %-36s  [missing]\n' "$f"
         fi
      done
   fi
   printf '\nPress / to search, j/k or PgUp/PgDn to scroll, q to exit.\n'
} | tui_log --title "Report: $project"
