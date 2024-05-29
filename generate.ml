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
      Buffer.add_string buffer (Printf.sprintf {|  ["libclang-%d-dev" "libclang-cpp%d-dev" "llvm-%d-dev"]
    {os-distribution = "ubuntu" & os-version %s "%s"}
|} depext_version depext_version depext_version op ubuntu_version);
    end

type version_info = {
  clang : int;
  packages : string list;
}

let find_last_version_available upperbound list =
  match List.filter (fun info -> info.clang <= upperbound) list with
  | [] -> None
  | hd :: tl ->
    let max_version =
      List.fold_left (fun info info' -> if info.clang > info'.clang then info else info') hd tl in
    Some max_version.packages

type debian_version_info = {
  debian : int;
  version_info : version_info list;
}

let debian_packages version =
  { clang = version;
    packages = List.map (fun pattern -> Printf.sprintf pattern version)
        ["libclang-%d-dev"; "libclang-cpp%d-dev"; "llvm-%d-dev"] }

let debian_version_table = [
  { debian = 10; version_info = [
    { clang = 7; packages = ["libclang-7-dev"; "llvm-7-dev"] };
    debian_packages 11;
    debian_packages 13]};
  { debian = 11; version_info = List.map debian_packages [11; 13; 16] };
  { debian = 12; version_info = List.map debian_packages [14; 15; 16] };
  { debian = 13; version_info = List.map debian_packages [15; 16; 17] };
  { debian = 14; version_info = List.map debian_packages [14; 15; 16; 17; 18] };
]

let quote_packages packages =
  String.concat " " (List.map (fun package -> Printf.sprintf {|"%s"|} package) packages)

let add_debian_depext buffer version : unit =
  let versions =
    List.map (fun info -> info.debian, find_last_version_available version info.version_info)
      (List.sort (fun v v' -> compare v'.debian v.debian) debian_version_table) in
  match versions with
  | [] -> assert false
  | (max_version, packages) :: tl ->
    packages |> Option.iter (fun packages ->
      Printf.bprintf buffer {|  [%s] { os-distribution = "debian" & os-version >= "%d" }
|}
        (quote_packages packages) max_version);
    tl |> List.iter (fun (version, packages) ->
      packages |> Option.iter (fun packages ->
        Printf.bprintf buffer {|  [%s] { os-distribution = "debian" & os-version = "%d" }
|}
          (quote_packages packages) version))

let add_oraclelinux_depext buffer clang_version ol_version =
  Buffer.add_string buffer (Printf.sprintf {|  ["clang-devel-%s" "llvm-devel-%s" "llvm-static-%s" "zlib-devel"]
    {os-distribution = "ol" & %s}
|} clang_version clang_version clang_version ol_version)

let add_fedora_depext buffer clang_version =
  Buffer.add_string buffer (Printf.sprintf {|  ["clang%d-devel" "llvm%d-devel" "llvm%d-static" "zlib-devel" "redhat-rpm-config"]
    {os-distribution = "fedora"}
|} clang_version clang_version clang_version)

let add_fedora_depext_cstr buffer clang_version fedora_version =
  Buffer.add_string buffer (Printf.sprintf {|  ["clang%d-devel" "llvm%d-devel" "llvm%d-static" "zlib-devel" "redhat-rpm-config"]
    {os-distribution = "fedora" & os-version = "%d"}
|} clang_version clang_version clang_version fedora_version)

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
  ["ocamlfind" "ocamlopt" "-package" "unix,stdcompat" "-linkpkg" "-o" "configure" "utils.ml" "configure.ml"]
  ["./configure" "%d"]
]
depends: [
  "ocamlfind" {build}
  "stdcompat" {build & >= "19"}
]
depexts: [
|} version);
  if version >= 12 then
    (* brew: llvm@9 and llvm@11 are disabled and llvm@10 does not exist *)
    Buffer.add_string buffer (Printf.sprintf {|  ["llvm@%d"] {os = "macos"}
|} version);
  Buffer.add_string buffer (Printf.sprintf {|  ["llvm%d" "clang%d"] {os-distribution = "arch"}
|} version version);
  add_ubuntu_depext buffer version 18 "24.04";
  add_ubuntu_depext buffer version 17 "23.10";
  add_ubuntu_depext buffer version 16 "23.04";
  add_ubuntu_depext buffer version 15 "22.10";
  add_ubuntu_depext buffer version 14 "22.04";
  add_ubuntu_depext buffer version 13 "21.10";
  add_ubuntu_depext buffer version 13 "21.04";
  add_ubuntu_depext buffer version 12 "20.10";
  add_ubuntu_depext buffer version 12 "20.04";
  if version = 11 then
    add_ubuntu_depext buffer 11 11 "20.04";
  if version = 10 then
    add_ubuntu_depext buffer 10 10 "20.04";
  add_debian_depext buffer version;
  if version = 10 then
    add_oraclelinux_depext buffer "10.0.1" "os-version >= 8 & os-version < 9";
  if version = 11 then
    add_oraclelinux_depext buffer "11.0.1" "os-version >= 8 & os-version < 9";
  if version = 12 then
    add_oraclelinux_depext buffer "12.0.1" "os-version >= 8 & os-version < 9";
  if version = 13 then
    add_oraclelinux_depext buffer "13.0.1" "os-version >= 8";
  if version = 14 then
    add_oraclelinux_depext buffer "14.0.6" "os-version >= 8";
  if version = 15 then
    add_oraclelinux_depext buffer "15.0.7" "os-version >= 8";
  if version = 16 then
    add_oraclelinux_depext buffer "16.0.6" "os-version >= 8";
  if version = 17 then
    add_oraclelinux_depext buffer "17.0.6" "os-version >= 8";
  if version >= 18 then
    Buffer.add_string buffer {|  ["clang-devel" "llvm-devel" "llvm-static" "zlib-devel"]
    {os-distribution = "ol" & os-version >= "8"}
|};
  if version >= 11 && version <= 14 then
    add_fedora_depext buffer version;
  if version >= 15 then
    begin
      add_fedora_depext_cstr buffer 15 38;
      if version = 15 then
        begin
          add_fedora_depext_cstr buffer 15 39;
          add_fedora_depext_cstr buffer 15 40;
        end;
    end;
  if version >= 16 then
    begin
      add_fedora_depext_cstr buffer 16 39;
      if version = 16 then
        add_fedora_depext_cstr buffer 16 40;
    end;
  if version >= 17 then
    add_fedora_depext_cstr buffer 17 40;
  Buffer.add_string buffer {|  ["clang-dev" "llvm-dev" "clang-static"] {os-distribution = "alpine"}
  ["clang-devel" "llvm-devel" "llvm-static" "zlib-devel"]
    {os-distribution = "centos"}
  ["llvm-clang-devel"] {os-family = "suse" | os-family = "opensuse"}
  ["sys-devel/clang"] {os-distribution = "gentoo"}
|};
  if version >= 11 then
    begin
      (* no devel/llvm10 on FreeBSD *)
      Buffer.add_string buffer (Printf.sprintf {|  ["devel/llvm%d"] {os = "freebsd"}
|} version);
    end;
  Buffer.add_string buffer {|]
x-ci-accept-failures: [
  "oraclelinux-7" # clang-devel is not available
  "alpine-3.13" # unavailable system package 'llvm-dev'
  "alpine-3.14" # unavailable system package 'llvm-dev'
  "alpine-3.15" # unavailable system package 'llvm-dev'
  "alpine-3.16" # unavailable system package 'llvm-dev'
  "opensuse-15.3" # unavailable system package 'llvm-clang-devel'
|};
  if version < 11 then
    Buffer.add_string buffer {|  "freebsd" # no devel/llvm10
|};
  if version < 12 then
    Buffer.add_string buffer {|  "macos-homebrew" # llvm@n is not available
|};
  if version < 14 then
    Buffer.add_string buffer {|  "ubuntu-22.04" "ubuntu-22.10" "ubuntu-23.04" "ubuntu-23.10" "ubuntu-24.04" # libclang-n-dev is not available
|};
  if version < 11 then
    Buffer.add_string buffer {|  "debian-11" # libclang-n-dev is not available
|};
  if version < 14 then
    Buffer.add_string buffer {|  "debian-12" "debian-unstable" # libclang-n-dev is not available
|};
  if version < 15 then
    Buffer.add_string buffer {|  "debian-13" "debian-testing" # libclang-n-dev is not available
|};
  if version < 11 then
    Buffer.add_string buffer {|  "fedora-38" "fedora-39" "fedora-40" # clang-devel is not available
|};
  if version = 11 || version = 14 then
    Buffer.add_string buffer {|  "fedora-40" # clang-devel is not available
|};
  if version = 12 then
    Buffer.add_string buffer {|  "fedora-39" "fedora-40" # clang-devel is not available
|};
  if version < 13 then
    Buffer.add_string buffer {|  "oraclelinux-9" # clang-devel is not available
|};
  Buffer.add_string buffer {|]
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
