#!/usr/bin/env bash
# run.sh <action> <file> [text]: what the <leader>r keys do in VS Code.
# Same letters, flags and project detection as the Neovim config
# (nvim/lua/config/{python,cc,rust}.lua). Works with macOS's bash 3.2.
#   RELEASE=1   optimised build (<leader>ro)
#   SANITIZE=1  address + undefined behaviour sanitizers, C/C++ (<leader>rz)
set -eo pipefail

# A GUI-launched editor may not have the shell's PATH.
export PATH="$HOME/.local/bin:$HOME/.cargo/bin:/opt/homebrew/bin:/usr/local/bin:$PATH"

action=$1 file=$2 text=${3:-}
dir=$(cd "$(dirname "$file")" && pwd -P)
name=$(basename "$file")
stem=${name%.*}
cache=${XDG_CACHE_HOME:-$HOME/.cache}/vscode-run

show() { printf '\033[2m$ %s\033[0m\n' "$*"; "$@"; }
die() { printf '✿ %s\n' "$*" >&2; exit 1; }

# Nearest directory at or above $dir holding one of the given names.
up() {
  local d=$dir n
  while :; do
    for n in "$@"; do [[ -e $d/$n ]] && { echo "$d"; return; }; done
    [[ $d == / ]] && return 1
    d=$(dirname "$d")
  done
}

# Per-source-directory cache, so binaries never land in the source tree.
bin_for() {
  local key
  key=$(printf %s "$dir" | cksum | cut -d' ' -f1)
  mkdir -p "$cache/$key"
  echo "$cache/$key/$stem"
}

# Run a program with the prompted arguments ($text is split like a shell would).
launch() {
  local exe=$1 argv=()
  case $action in
    rR) eval "argv=($text)"; show "$exe" "${argv[@]}" ;;
    ri) printf '\033[2m$ %s < %s\033[0m\n' "$exe" "$text"; "$exe" <"$text" ;;
    *) show "$exe" ;;
  esac
}

pick_file() { echo "$cache/pick-$(pwd -P | cksum | cut -d' ' -f1)"; }
choose() { # one of the given lines; remembered per directory until <leader>rp
  local a f saved
  saved=$(pick_file)
  mkdir -p "$cache"
  if [[ $action != rp && -e $saved ]]; then
    f=$(<"$saved")
    for a in "$@"; do [[ $a == "$f" ]] && { echo "$f"; return; }; done
  fi
  f=$(ask "$@")
  [[ $f ]] || return 1
  echo "$f" | tee "$saved"
}
ask() {
  local f
  if command -v fzf >/dev/null; then printf '%s\n' "$@" | fzf --height=40% --prompt='run ▶ '
  else select f in "$@"; do echo "$f"; break; done; fi
}

# ── Python (uv) ───────────────────────────────────────────────────────
python_() {
  cd "$(up .venv pyproject.toml uv.lock .git || echo "$dir")"
  case $action in
    rr) show uv run "$file" ;;
    ri) if uv run python -c 'import IPython' 2>/dev/null; then show uv run ipython; else show uv run python; fi ;;
    rs) show uv sync ;;
    # shellcheck disable=SC2086  # several package names
    ra) show uv add $text ;;
  esac
}

# ── Rust ──────────────────────────────────────────────────────────────
rust_single() {
  local out edition=2021 minor opt=-g
  out=$(bin_for)
  minor=$(rustc --version | sed -E 's/^rustc 1\.([0-9]+).*/\1/')
  ((minor >= 85)) && edition=2024
  [[ $RELEASE ]] && opt=-O
  show rustc --edition "$edition" "$opt" "$file" -o "$out"
  [[ $action == rb ]] || launch "$out"
}

# `cargo run` refuses to choose between several binaries: src/main.rs means the
# package's own one, anywhere else asks.
rust_bin() {
  local bins=() b pkg
  grep -q '^default-run' Cargo.toml && return
  while IFS= read -r b; do bins+=("$b"); done < <(cargo run --bin 2>&1 | sed -n 's/^    //p')
  ((${#bins[@]} > 1)) || return 0
  pkg=$(sed -n 's/^name *= *"\(.*\)".*/\1/p' Cargo.toml | head -1)
  if [[ $action != rp && ! -e $(pick_file) && $file == */src/main.rs && " ${bins[*]} " == *" $pkg "* ]]; then echo "$pkg"; else choose "${bins[@]}"; fi
}

rust_() {
  local root bin argv=() target=() rel=()
  if [[ $action == rs ]] || ! root=$(up Cargo.toml); then
    case $action in
      rr | rs | rb | rR | ri) rust_single; return ;;
      *) die "no Cargo.toml above $name" ;;
    esac
  fi
  cd "$root"
  [[ $RELEASE ]] && rel=(--release)
  # In src/bin/x.rs or examples/x.rs, run that one.
  case $dir/ in
    "$root/src/bin/") target=(--bin "$stem") ;;
    "$root/examples/") target=(--example "$stem") ;;
    *)
      if [[ $action == rr || $action == rR || $action == ri ]]; then
        bin=$(rust_bin)
        [[ $bin ]] && target=(--bin "$bin")
      fi ;;
  esac
  case $action in
    rp) bin=$(rust_bin); echo "✿ ${bin:-this package has one program}" ;;
    rr) show cargo run "${rel[@]}" "${target[@]}" ;;
    rR) eval "argv=($text)"; show cargo run "${rel[@]}" "${target[@]}" -- "${argv[@]}" ;;
    ri) printf '\033[2m$ cargo run < %s\033[0m\n' "$text"; cargo run "${rel[@]}" "${target[@]}" <"$text" ;;
    rb) show cargo build "${rel[@]}" ;;
    rk) show cargo check --all-targets ;;
    rx) show cargo clippy --all-targets ;;
    rc) show cargo clean ;;
    # shellcheck disable=SC2086  # several crate names
    ra) show cargo add $text ;;
    ru) show cargo update ;;
    rF) show cargo fmt --all ;;
    rd) show cargo doc --open ;;
    tA) show cargo test --workspace ;;
  esac
}

# ── C / C++ ───────────────────────────────────────────────────────────
SAN="-fsanitize=address,undefined -fno-sanitize-recover=undefined -fno-omit-frame-pointer -g"

finish() { # built $1: run it, or hand it to the debugger
  case $action in
    rb) ;;
    debug) mkdir -p "$cache"; printf '%s\n' "$1" >"$cache/debug-target" ;;
    *)
      [[ $SANITIZE ]] && export UBSAN_OPTIONS=print_stacktrace=1:halt_on_error=1 ASAN_OPTIONS=abort_on_error=1
      launch "$1" ;;
  esac
}

cc_single() {
  local out cc=c++ std=${STD_CPP:-c++23} opt=(-O0 -g) san=()
  case $name in
    *.c) cc=cc std=${STD_C:-c17} ;;
    *.h | *.hpp | *.hh) die "$name is a header; nothing to run" ;;
  esac
  command -v clang >/dev/null && { [[ $cc == cc ]] && cc=clang || cc=clang++; }
  [[ $RELEASE && $action != debug ]] && opt=(-O2 -DNDEBUG)
  # shellcheck disable=SC2206
  [[ $SANITIZE ]] && san=($SAN)
  out=$(bin_for)
  show "$cc" "-std=$std" -Wall -Wextra -Wpedantic "${opt[@]}" "${san[@]}" "$file" -o "$out"
  finish "$out"
}

# Outermost CMakeLists.txt, not looking above the git repository.
cmake_root() {
  local d=$dir found=
  while [[ $d != / ]]; do
    [[ -e $d/CMakeLists.txt ]] && found=$d
    [[ -e $d/.git ]] && break
    d=$(dirname "$d")
  done
  [[ $found ]] && echo "$found"
}

configure() {
  local type=Debug gen=() san=
  [[ $RELEASE && $action != debug ]] && type=Release
  [[ $SANITIZE ]] && san=$SAN
  # A build directory keeps the generator it was made with.
  [[ ! -e $1/build/CMakeCache.txt ]] && command -v ninja >/dev/null && gen=(-G Ninja)
  show cmake -S "$1" -B "$1/build" "${gen[@]}" "-DCMAKE_BUILD_TYPE=$type" \
    -DCMAKE_EXPORT_COMPILE_COMMANDS=ON "-DCMAKE_CXX_FLAGS=$san" "-DCMAKE_C_FLAGS=$san"
}

pick_program() { # the only program under $1, or ask
  local list=() f
  while IFS= read -r f; do list+=("$f"); done < <(
    find "$1" \( -name CMakeFiles -o -name _deps \) -prune -o -type f -perm -u+x \
      ! -name '*.so*' ! -name '*.dylib' ! -name '*.sh' ! -name '*.py' -print | sort)
  case ${#list[@]} in
    0) die "built, but there is no program to run (a library?)" ;;
    1) echo "${list[0]}" ;;
    *) choose "${list[@]}" ;;
  esac
}

cc_() {
  local root exe
  if [[ $action != rs ]] && root=$(cmake_root); then
    case $action in
      rg) configure "$root"; return ;;
      rc) show cmake --build "$root/build" --target clean; return ;;
    esac
    configure "$root" >/dev/null
    show cmake --build "$root/build" -j
    case $action in
      rb) return ;;
      tA) show ctest --test-dir "$root/build" --output-on-failure; return ;;
    esac
    cd "$root"
    exe=$(pick_program "$root/build")
    [[ $action == rp ]] && { echo "✿ $exe"; return; }
    finish "$exe"
  elif [[ $action == rb || $action == rc ]] && root=$(up Makefile makefile GNUmakefile); then
    if [[ $action == rc ]]; then show make -C "$root" clean; else show make -C "$root" -j; fi
  else
    case $action in
      rg | rp | tA) die "no CMakeLists.txt above $name" ;;
      rc) rm -f "$(bin_for)"; echo "✿ removed the cached binary of $name" ;;
      *) cc_single ;;
    esac
  fi
}

info() {
  local tool
  printf 'build       %s\nsanitizers  %s\n' "${RELEASE:+Release}${RELEASE:-Debug}" "${SANITIZE:+on}${SANITIZE:-off}" | sed 's/Release1/Release/; s/on1/on/'
  case $name in
    *.rs | Cargo.toml) set -- rustc cargo rust-analyzer; printf 'project     %s\n' "$(up Cargo.toml || echo "(lone file)")" ;;
    *) set -- clang++ clangd cmake ninja cpplint; printf 'standard    %s / %s\nproject     %s\n' "${STD_CPP:-c++23}" "${STD_C:-c17}" "$(cmake_root || echo "(lone file)")" ;;
  esac
  for tool; do printf '%-14s%s\n' "$tool" "$(command -v "$tool" || echo "not found")"; done
}

case $action in
  rf) info; exit ;;
  explain) export PAGER=cat; show rustc --explain "$text"; exit ;;
esac
case $name in
  *.py) python_ ;;
  *.rs | Cargo.toml) rust_ ;;
  *.c | *.cc | *.cpp | *.cxx | *.h | *.hh | *.hpp | *.hxx | CMakeLists.txt) cc_ ;;
  *) die "don't know how to run $name" ;;
esac
