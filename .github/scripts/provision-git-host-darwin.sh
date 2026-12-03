#!/bin/bash
set -euo pipefail
umask 077
export LC_ALL=C

# Same source pin as provision-git-host.sh. Keep Ubuntu setup independent.
readonly version=2.56.0
readonly archive_sha256=26c56c296b38c0695b26fa95f475f1d01704d2d38e73465ca30b0b2f5dc789d3
readonly source_url="https://www.kernel.org/pub/software/scm/git/git-${version}.tar.xz"
readonly deployment_target=14.0

fail() {
  printf '%s\n' "$1" >&2
  exit 1
}

[[ $# == 2 || $# == 3 ]] || fail 'Usage: provision-git-host-darwin.sh /absolute/work-root /absolute/developer-dir [/absolute/git-2.56.0.tar.xz]'
[[ $(/usr/bin/uname -s) == Darwin && $(/usr/bin/uname -m) == arm64 ]] \
  || fail 'Git qualification provisioning requires native Darwin arm64.'
[[ $1 == /* && -d $1 ]] || fail 'An existing absolute work root is required.'
[[ $2 == /* && -d $2 ]] || fail 'An existing absolute developer directory is required.'
if [[ $# == 3 ]]; then
  [[ $3 == /* && -f $3 ]] || fail 'The supplied source archive must be an absolute regular file.'
fi

work_root=$(cd -P -- "$1" && pwd -P)
developer_dir=$(cd -P -- "$2" && pwd -P)
# Git 2.56's Makefile emits the source directory as an unquoted shell command.
[[ $work_root =~ ^[A-Za-z0-9_@%+=:,./-]+$ ]] \
  || fail 'Git 2.56.0 needs a work root without whitespace or shell metacharacters.'
attempt=$(/usr/bin/mktemp -d "$work_root/ochat-git-darwin.XXXXXXXX")
readonly attempt
readonly archive="$attempt/git-${version}.tar.xz"
readonly source="$attempt/git-${version}"
readonly helpers="$attempt/helpers"
readonly default_exec="$attempt/default-exec"
/bin/mkdir "$attempt/home" "$attempt/tmp" "$helpers" "$default_exec"
printf 'Darwin Git fixture attempt: %s\n' "$attempt" >&2

# Keep the receipt, build log and final helper outputs. The attempt owns all
# of these temporary build inputs, including the snapshot of any reused archive.
trap '/bin/rm -rf "$archive" "$source" "$attempt/home" "$attempt/tmp"' EXIT

isolated() {
  /usr/bin/env -i PATH=/usr/bin:/bin LC_ALL=C "HOME=$attempt/home" "TMPDIR=$attempt/tmp" \
    "DEVELOPER_DIR=$developer_dir" "$@"
}

sdk=$(isolated /usr/bin/xcrun --sdk macosx --show-sdk-path)
[[ $sdk == "$developer_dir/"* && -d $sdk ]] || fail 'Could not select a macOS SDK in the supplied developer directory.'
sdk_version=$(isolated /usr/bin/xcrun --sdk macosx --show-sdk-version)
sdk_build=$(isolated /usr/bin/xcrun --sdk macosx --show-sdk-build-version)
clang=$(isolated /usr/bin/xcrun --sdk macosx --find clang)
ld=$(isolated /usr/bin/xcrun --sdk macosx --find ld)
[[ $clang == "$developer_dir/"* && $ld == "$developer_dir/"* ]] \
  || fail 'Compiler or linker is outside the supplied developer directory.'

if [[ $# == 3 ]]; then
  /bin/cp "$3" "$archive"
else
  isolated /usr/bin/curl -q --fail --location --proto '=https' --proto-redir '=https' \
    --tlsv1.2 --connect-timeout 15 --max-time 180 --retry 2 \
    --max-filesize 33554432 --output "$archive" "$source_url"
fi
# Check from the private snapshot so the original archive can be reused safely.
(cd "$attempt" && printf '%s  %s\n' "$archive_sha256" "${archive##*/}" | /usr/bin/shasum -a 256 -c) >&2
/usr/bin/tar -xf "$archive" -C "$attempt" --no-same-owner

# Git's Darwin defaults can discover Homebrew gettext/libiconv even with a
# narrow PATH. NO_HOMEBREW leaves all links within the selected system SDK.
# C-only Git supports the admitted commands, including both object formats.
readonly build_arguments=(
  -j2 -C "$source" git git-remote-https
  CC=/usr/bin/clang LD=/usr/bin/ld AR=/usr/bin/ar CURL_CONFIG=/usr/bin/curl-config
  NO_HOMEBREW=YesPlease NO_GETTEXT=YesPlease NO_TCLTK=YesPlease NO_PERL=YesPlease
  NO_EXPAT=YesPlease NO_OPENSSL=YesPlease NO_RUST=YesPlease
  "CFLAGS=-g -O2 -Wall -arch arm64 -mmacosx-version-min=$deployment_target"
  "prefix=$attempt/uninstalled" "gitexecdir=$default_exec"
)
if ! isolated /usr/bin/env "SDKROOT=$sdk" "MACOSX_DEPLOYMENT_TARGET=$deployment_target" \
    /usr/bin/make "${build_arguments[@]}" > "$attempt/build.log" 2>&1; then
  /usr/bin/tail -n 30 "$attempt/build.log" >&2
  fail "Git compilation failed. See $attempt/build.log"
fi

/usr/bin/install -m 0555 "$source/git" "$helpers/git"
/usr/bin/install -m 0555 "$source/git-remote-https" "$helpers/git-remote-https"
/bin/ln -s git "$helpers/git-upload-pack"
/bin/chmod 0555 "$helpers" "$default_exec"
inventory=$(cd "$helpers" && /usr/bin/find . -mindepth 1 -maxdepth 1 -print | /usr/bin/sort)
[[ $inventory == $'./git\n./git-remote-https\n./git-upload-pack' ]] \
  || fail 'Unexpected Git helper inventory.'
upload_pack_target=$(/usr/bin/readlink "$helpers/git-upload-pack")
[[ $upload_pack_target == git && -z $(/usr/bin/find "$default_exec" -mindepth 1 -maxdepth 1 -print) ]] \
  || fail 'Unexpected upload-pack target or compiled helper inventory.'

# Check the installed copies and their load commands before handing out a path.
for binary in git git-remote-https; do
  executable="$helpers/$binary"
  [[ $(isolated /usr/bin/lipo -archs "$executable") == arm64 ]] || fail "Expected thin arm64 $binary."
  isolated /usr/bin/vtool -show-build "$executable" > "$attempt/$binary-build-version.txt"
  /usr/bin/awk -v target="$deployment_target" -v sdk="$sdk_version" '
    $1 == "platform" && $2 == "MACOS" { macos = 1 }
    $1 == "minos" && $2 == target { minimum = 1 }
    $1 == "sdk" && $2 == sdk { selected = 1 }
    END { exit !(macos && minimum && selected) }
  ' "$attempt/$binary-build-version.txt" || fail "Unexpected macOS deployment or SDK version for $binary."
  isolated /usr/bin/otool -L "$executable" > "$attempt/$binary-links.txt"
  /usr/bin/awk 'NR > 1 && $1 !~ /^\/(usr\/lib|System\/Library\/Frameworks)\// { exit 1 }' \
    "$attempt/$binary-links.txt" || fail "Non-system link in $binary."
  isolated /usr/bin/otool -l "$executable" > "$attempt/$binary-load-commands.txt"
  if /usr/bin/grep -q 'cmd LC_RPATH$' "$attempt/$binary-load-commands.txt"; then
    fail "Unexpected runtime search path in $binary."
  fi
done
/usr/bin/grep -Eq '^[[:space:]]+/usr/lib/libcurl\.[0-9]+\.dylib ' "$attempt/git-remote-https-links.txt" \
  || fail 'The HTTPS helper must link macOS system libcurl.'

fixture_git() {
  /usr/bin/env -i PATH="$default_exec" LC_ALL=C "HOME=$attempt/home" \
    GIT_CONFIG_NOSYSTEM=1 GIT_CONFIG_GLOBAL=/dev/null "$helpers/git" "$@"
}
[[ $(fixture_git --version) == "git version $version" ]] || fail 'Incorrect Git version.'
[[ $(fixture_git --exec-path) == "$default_exec" ]] || fail 'Incorrect compiled Git helper path.'

# Record actual compiler/linker selection, flags, Mach-O dependencies and exact
# fixture bytes. The upload-pack link target is hashed as text, without a newline.
{
  printf 'source=%s\nsource_sha256=%s\n' "$source_url" "$archive_sha256"
  printf 'architecture=arm64\ndeveloper_dir=%s\nsdk=%s\nsdk_version=%s\nsdk_build=%s\n' \
    "$developer_dir" "$sdk" "$sdk_version" "$sdk_build"
  printf 'deployment_target=%s\nimage=%s\nimage_version=%s\n' \
    "$deployment_target" "${ImageOS:-local}" "${ImageVersion:-local}"
  printf 'gitexecdir=%s\n' "$default_exec"
  printf 'build_arguments:'
  printf ' %q' "${build_arguments[@]}"
  printf '\n'
  /usr/bin/sw_vers
  isolated "$clang" --version
  isolated "$ld" -version_details
  isolated /usr/bin/curl-config --version
  isolated /usr/bin/curl-config --features
  isolated /usr/bin/curl-config --libs
  fixture_git --version --build-options
  /usr/bin/stat -f 'mode=%Lp name=%N' "$helpers" "$helpers/git" "$helpers/git-remote-https" "$default_exec"
  printf 'upload_pack_target=%s\nupload_pack_target_sha256=' "$upload_pack_target"
  printf '%s' "$upload_pack_target" | /usr/bin/shasum -a 256 | /usr/bin/awk '{print $1}'
} > "$attempt/profile.txt"
/bin/cp "$source/GIT-CFLAGS" "$attempt/git-cflags.txt"
/bin/cp "$source/GIT-LDFLAGS" "$attempt/git-ldflags.txt"
(cd "$attempt" && /usr/bin/shasum -a 256 profile.txt git-cflags.txt git-ldflags.txt \
  git{,-remote-https}-{links,load-commands,build-version}.txt helpers/git helpers/git-remote-https > SHA256SUMS)
printf '%s\n' "$helpers"
