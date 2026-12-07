#!/usr/bin/env bash
# Run the matrix operand configuration and its matching project reference.
# Usage: bash check_native_arithmetic_emu.sh EMU NEMU_SO OUTPUT
set -euo pipefail
if [[ $# != 3 ]]; then
  echo "Usage: $0 EMU NEMU_SO OUTPUT" >&2
  exit 2
fi
: "${AM_HOME:?Set AM_HOME to the nexus-am checkout}"
emu=$(realpath "$1")
ref=$(realpath "$2")
mkdir -p "$3"
out=$(realpath "$3")
software=$(cd "$(dirname "$0")/.." && pwd)
test -x "$emu" && test -s "$ref"
sha256sum "$emu" "$ref" > "$out/engine.sha256"

check_guest() {
  local name=$1 expected=$2 case_dir="$out/$1"
  shift 2
  mkdir -p "$case_dir"
  ln -sfn "$software/Makefile" "$case_dir/Makefile"
  ln -sfn "$software/include" "$case_dir/include"
  ln -sfn "$software/$name.c" "$case_dir/$name.c"
  ln -sfn "$software/evu_sync.c" "$case_dir/evu_sync.c"
  make -C "$case_dir" -W "$name.c" ARCH=riscv64-xs TOOLCHAIN=LLVM NAME="$name" "$@" > "$case_dir/build.log" 2>&1
  local image="$case_dir/build/$name-riscv64-xs.bin" log="$case_dir/soc.log"
  sha256sum "$image" > "$case_dir/guest.sha256"
  (cd "$case_dir" && "$emu" --diff "$ref" -s 1 -C 100000000 -i "$image") > "$log" 2>&1
  grep -Fq "$expected" "$log"
  grep -Fq 'HIT GOOD TRAP' "$log"
  grep -Eq 'checked_stores=[1-9][0-9]* checked_completions=[1-9][0-9]* pending=0([[:space:]]|$)' "$log"
  echo "PASS $name"
}

check_guest matrix_operand_evu_test '[OPERAND] PASS modes=13 register-bytes=512 errors=0'
check_guest matrix_operand_trap_evu_test '[OPERAND-TRAP] PASS cap36=1 '
check_guest bf16_arithmetic_evu_test '[BF16] PASS edge_cases=30 register_bytes=512 qwen_outputs=96'
check_guest native_attention_evu_test '[ATTN] PASS'
check_guest native_lm_head_evu_test '[LM-HEAD] PASS vocab=151936 token=279 terms=1024 errors=0'
