open Stdcompat

type infos = {
    utils_ml_hash: string;
    configure_ml_hash: string;
  }

let utils_ml = "utils.ml"

let configure_ml = "configure.ml"

let get_infos () : infos = {
    utils_ml_hash = Utils.hash_file utils_ml;
    configure_ml_hash = Utils.hash_file configure_ml;
  }

let mkdir_noerr path =
  try
    Sys.mkdir path 0x755
  with Sys_error _ ->
    ()

let add_ubuntu_depext buffer opam_file_version depext_version ubuntu_version =
  if opam_file_version >= depext_version then
    begin
      let op = if opam_file_version = depext_version then ">=" else "=" in
      Buffer.add_string buffer (Printf.sprintf {|    ["libclang-%d-dev" "libclang-cpp%d-dev" "llvm-%d-dev"]
    {(os-distribution = "ubuntu" & os-version %s "%s")}
|} depext_version depext_version depext_version op ubuntu_version);
    end

let generate_opam_file infos opam_file version =
  let buffer = Buffer.create 1024 in
  Buffer.add_string buffer (Printf.sprintf {|opam-version: "2.0"
maintainer: "Thierry Martinez <martinez@nsup.org>"
authors: "The LLVM team"
homepage: "http://llvm.org"
bug-reports: "https://github.com/thierry-martinez/conf-libclang"
license: "MIT"
build-env: [
  [HOMEBREW_NO_AUTO_UPDATE = "1"]
]
build: [
  ["ocamlfind" "ocamlopt" "-package" "unix,stdcompat" "-linkpkg" "-o" "configure" "-I" "files/" "files/utils.ml" "files/configure.ml"]
  ["./configure" "%d"]
]
depends: [
  "ocamlfind" {build}
  "stdcompat" {build}
]
depexts: [
|} version);
  Buffer.add_string buffer (Printf.sprintf {|  ["llvm@%d"] {os = "macos"}
  ["llvm%d" "clang%d"] {os-distribution = "arch"}
|} version version version);
  add_ubuntu_depext buffer version 18 "24.04";
  add_ubuntu_depext buffer version 17 "23.10";
  add_ubuntu_depext buffer version 16 "23.04";
  add_ubuntu_depext buffer version 15 "22.10";
  add_ubuntu_depext buffer version 14 "22.04";
  if version < 14 then
    begin
      Buffer.add_string buffer {|  ["libclang-dev" "llvm-dev"] {
     (os-family = "debian" | os-family = "ubuntu") &
     !(os-distribution = "debian" & os-version >= "11")}
|}
    end
  else
    begin
      Buffer.add_string buffer {|  ["libclang-dev" "llvm-dev"] {
     (os-family = "debian" | os-family = "ubuntu") &
     !(os-distribution = "debian" & os-version >= "11") &
     !(os-distribution = "ubuntu" & os-version >= "22.04")}
|}
    end;
  Buffer.add_string buffer {|  ["libclang-dev" "libclang-cpp-dev" "llvm-dev"] {
     os-distribution = "debian" & os-version >= "11"}
  ["clang-dev" "llvm-dev" "clang-static"] {os-distribution = "alpine"}
  ["clang-devel" "llvm-devel" "llvm-static" "zlib-devel"]
    {os-distribution = "centos"}
  ["clang-devel" "llvm-devel" "zlib-devel" "redhat-rpm-config"]
    {os-distribution = "fedora"}
  ["clang-devel" "llvm-devel" "llvm-static" "zlib-devel"]
    {os-distribution = "ol" & os-version >= "8"}
  ["llvm-clang-devel"] {os-family = "suse" | os-family = "opensuse"}
  ["sys-devel/clang"] {os-distribution = "gentoo"}
|};
  Buffer.add_string buffer (Printf.sprintf {|  ["devel/llvm%d"] {os = "freebsd"}
|} version);
  Buffer.add_string buffer {|]
x-ci-accept-failures: [
  "oraclelinux-7" # clang-devel is not available
  "alpine-3.13" # unavailable system package 'llvm-dev'
  "alpine-3.14" # unavailable system package 'llvm-dev'
  "alpine-3.15" # unavailable system package 'llvm-dev'
  "alpine-3.16" # unavailable system package 'llvm-dev'
  "opensuse-15.3" # unavailable system package 'llvm-clang-devel'
]
extra-files: [
|};
  let add_extra_file filename hash =
    Buffer.add_string buffer (Printf.sprintf {|  ["%s" "%s"]
|} filename hash) in
  add_extra_file utils_ml infos.utils_ml_hash;
  add_extra_file configure_ml infos.configure_ml_hash;
  Buffer.add_string buffer (Printf.sprintf {|]
synopsis: "Virtual package relying on the installation of llvm and clang libraries (<= %d.0.x)"
flags: conf
|} version);
  Out_channel.with_open_text opam_file (fun oc ->
    Buffer.output_buffer oc buffer)

let generate infos version =
  let package_dir = Printf.sprintf "conf-libclang.%d" version in
  let opam_file = Filename.concat package_dir "opam" in
  let files_dir = Filename.concat package_dir "files" in
  let pkg_utils_ml = Filename.concat files_dir utils_ml in
  let pkg_configure_ml = Filename.concat files_dir configure_ml in
  mkdir_noerr package_dir;
  mkdir_noerr files_dir;
  Utils.with_open_process_in (Filename.quote_command "cp" [utils_ml; pkg_utils_ml]) ignore;
  Utils.with_open_process_in (Filename.quote_command "cp" [configure_ml; pkg_configure_ml]) ignore;
  generate_opam_file infos opam_file version
  
let () =
  let infos = get_infos () in
  for version = 10 to 18 do
    generate infos version
  done
