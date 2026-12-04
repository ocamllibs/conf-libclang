(* Generates conf-libclang.N/opam for N in [min_version, max_version].

   conf-libclang.N must install the development packages of the newest
   LLVM/Clang release <= N that the system provides. For each distribution,
   we describe which LLVM major versions are packaged in each release
   (surveyed in the official images, see README.md), and each release gets
   the newest available version <= N. *)

open Stdcompat

let min_version = 10

let max_version = 23

(* Tag of this repository where configure.ml and utils.ml are fetched by
   extra-source: it should be pushed before submitting the opam files. *)
let source_tag = "opam.2026-12-04"

let source_url filename =
  Printf.sprintf
    "https://raw.githubusercontent.com/thierry-martinez/conf-libclang/%s/%s"
    source_tag filename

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
    Sys.mkdir path 0o755
  with Sys_error _ ->
    ()

(* A release of a distribution: [os_version] is the lower bound of the
   os-version values it covers (it covers every os-version up to the next
   release; the last release covers every newer os-version). [os_version] is
   [None] for rolling distributions. *)
type release = {
  os_version : string option;
  ci : string list; (* names of the opam-repository CI platforms *)
  available : int list; (* LLVM major versions with all needed packages *)
  default : int option; (* version of the unversioned packages, if needed *)
}

type distribution = {
  filter : string; (* opam filter selecting the distribution *)
  releases : release list; (* oldest first *)
  packages : release -> int -> string list;
}

let release ?os_version ?(ci = []) ?default available =
  { os_version; ci; available; default }

let range first last = List.init (last - first + 1) (fun i -> first + i)

let best_available upperbound (release : release) : int option =
  List.fold_left (fun best version ->
    if version <= upperbound then
      match best with
      | Some best when best >= version -> Some best
      | _ -> Some version
    else best) None release.available

let quote_packages packages =
  String.concat " " (List.map (Printf.sprintf {|"%s"|}) packages)

(* Debian and Ubuntu: clang-N is needed by clang's CMake config files
   (ClangTargets.cmake checks that the executables exist), and libclang-cppN-dev
   exists since LLVM 10. *)
let deb_packages _release version =
  [Printf.sprintf "libclang-%d-dev" version] @
  (if version >= 10 then [Printf.sprintf "libclang-cpp%d-dev" version]
   else []) @
  [Printf.sprintf "llvm-%d-dev" version; Printf.sprintf "clang-%d" version]

let ubuntu = {
  filter = {|os-distribution = "ubuntu"|};
  packages = deb_packages;
  releases = [
    release ~os_version:"20.04" ~ci:["ubuntu-20.04"] (range 7 12 @ [18]);
    release ~os_version:"20.10" (range 8 11);
    release ~os_version:"21.04" [9; 11; 12];
    release ~os_version:"21.10" [9; 11; 12; 13];
    release ~os_version:"22.04" ~ci:["ubuntu-22.04"] (range 11 15);
    release ~os_version:"22.10" [11; 13; 14; 15];
    release ~os_version:"23.04" (range 13 16);
    release ~os_version:"23.10" (range 13 17);
    release ~os_version:"24.04" ~ci:["ubuntu-24.04"] (range 14 20);
    release ~os_version:"24.10" (range 14 19);
    release ~os_version:"25.04" ([14; 15] @ range 17 20);
    release ~os_version:"25.10" ~ci:["ubuntu-25.10"] (14 :: range 17 21);
    release ~os_version:"26.04" ~ci:["ubuntu-26.04"] (range 17 22);
  ]
}

(* debian-testing and debian-unstable have no VERSION_ID: their os-version
   (e.g. "forky/sid") is greater than any number. *)
let debian = {
  filter = {|os-distribution = "debian"|};
  packages = (fun release version ->
    if version = 7 then ["libclang-7-dev"; "llvm-7-dev"; "clang-7"]
    else deb_packages release version);
  releases = [
    release ~os_version:"10" [7; 11; 13];
    release ~os_version:"11" ~ci:["debian-11"] [9; 11; 13; 16; 19; 22];
    release ~os_version:"12" ~ci:["debian-12"] [13; 14; 15; 16; 19; 22];
    release ~os_version:"13" ~ci:["debian-13"] [17; 18; 19; 22];
    release ~os_version:"14" ~ci:["debian-testing"; "debian-unstable"]
      [21; 22; 23];
  ]
}

(* Fedora ships the current version as clang-devel and older ones as
   clangN-devel (compat packages). The CMake config files of clang15-devel
   are broken (ClangTargets.cmake references the missing diagtool), but
   configure does not use them. *)
let fedora = {
  filter = {|os-distribution = "fedora"|};
  packages = (fun release version ->
    (if Some version = release.default then
       ["clang-devel"; "llvm-devel"; "llvm-static"]
     else
       [Printf.sprintf "clang%d-devel" version;
        Printf.sprintf "llvm%d-devel" version;
        Printf.sprintf "llvm%d-static" version]) @
    ["zlib-devel"; "redhat-rpm-config"]);
  releases = [
    release ~os_version:"41" ~ci:["fedora-41"] ~default:19
      [13; 15; 17; 18; 19];
    release ~os_version:"42" ~ci:["fedora-42"] ~default:20
      [13; 15; 17; 18; 19; 20];
    release ~os_version:"43" ~ci:["fedora-43"] ~default:21
      ([13; 15] @ range 17 21);
    release ~os_version:"44" ~ci:["fedora-44"] ~default:22
      ([13; 15] @ range 17 22);
    release ~os_version:"45" ~ci:["fedora-45"] ~default:23
      (15 :: range 18 23);
  ]
}

(* Oracle Linux and CentOS Stream ship every LLVM version under the same
   package names (clang-devel, llvm-devel, llvm-static). dnf can install a
   given major version (e.g. "clang-devel(major) = 18"), but opam checks that
   depexts are installed with "rpm -q --whatprovides", which rejects such
   names: only the newest version, installed by default, is reachable. *)
let rhel_packages _release _version =
  ["clang-devel"; "llvm-devel"; "llvm-static"; "zlib-devel"]

let oraclelinux = {
  filter = {|os-distribution = "ol"|};
  packages = rhel_packages;
  releases = [
    release ~os_version:"8"
      ~ci:["oraclelinux-8"; "oraclelinux-9"; "oraclelinux-10"] [22];
  ]
}

let centos = {
  filter = {|os-distribution = "centos"|};
  packages = rhel_packages;
  releases = [release ~os_version:"9" ~ci:["centos-9"; "centos-10"] [23]];
}

(* clang's CMake config files need llvmN-static, llvmN-gtest (since 17) and
   clangN-extra-tools. *)
let alpine = {
  filter = {|os-distribution = "alpine"|};
  packages = (fun _release version ->
    List.map (fun f -> f version)
      [Printf.sprintf "clang%d-dev"; Printf.sprintf "clang%d-static";
       Printf.sprintf "clang%d-extra-tools"; Printf.sprintf "llvm%d-dev";
       Printf.sprintf "llvm%d-static"] @
    (if version >= 17 then [Printf.sprintf "llvm%d-gtest" version] else []));
  releases = [
    release ~os_version:"3.20" ~ci:["alpine-3.20"] (range 15 18);
    release ~os_version:"3.21" ~ci:["alpine-3.21"] (range 15 19);
    release ~os_version:"3.22" ~ci:["alpine-3.22"] (range 15 20);
    release ~os_version:"3.23" ~ci:["alpine-3.23"] (16 :: range 18 21);
    release ~os_version:"3.24" ~ci:["alpine-3.24"] [16; 18; 20; 21; 22];
  ]
}

let opensuse_packages zlib _release version =
  [Printf.sprintf "clang%d-devel" version; Printf.sprintf "llvm%d-devel" version;
   zlib]

let opensuse_leap = {
  filter = {|os-distribution = "opensuse-leap"|};
  packages = (fun release version ->
    let zlib =
      if release.os_version = Some "15.6" then "zlib-devel"
      else "zlib-ng-compat-devel" in
    opensuse_packages zlib release version);
  releases = [
    (* clang11-devel is not installable (needs clang-tools = 11.0.1) *)
    release ~os_version:"15.6" ~ci:["opensuse-15.6"] [13; 14; 15; 17; 19];
    release ~os_version:"16.0" ~ci:["opensuse-16.0"] [15; 17; 19; 21];
  ]
}

let opensuse_tumbleweed = {
  filter = {|os-distribution = "opensuse-tumbleweed"|};
  packages = opensuse_packages "zlib-ng-compat-devel";
  releases = [release ~ci:["opensuse-tumbleweed"] (range 18 23)];
}

(* llvm and clang are the current version (23), older ones are llvmN and
   clangN. *)
let arch = {
  filter = {|os-distribution = "arch"|};
  packages = (fun release version ->
    if Some version = release.default then ["llvm"; "clang"]
    else [Printf.sprintf "llvm%d" version; Printf.sprintf "clang%d" version]);
  releases = [release ~ci:["archlinux"] ~default:23 (range 20 23)];
}

(* llvm@N formulae for N < 14 have been removed. llvm@23 is an alias of the
   current llvm formula. *)
let homebrew = {
  filter = {|os-distribution = "homebrew" & os = "macos"|};
  packages = (fun _release version -> [Printf.sprintf "llvm@%d" version]);
  releases = [release ~ci:["macos-homebrew"] (range 14 23)];
}

(* libclang is in the clang-N port. *)
let macports = {
  filter = {|os-distribution = "macports" & os = "macos"|};
  packages = (fun _release version ->
    [Printf.sprintf "llvm-%d" version; Printf.sprintf "clang-%d" version]);
  releases = [release (range 11 23)];
}

(* devel/llvm11 has expired and devel/llvm13 expires on 2026-12-25. *)
let freebsd = {
  filter = {|os = "freebsd"|};
  packages = (fun _release version -> [Printf.sprintf "devel/llvm%d" version]);
  releases = [release ~ci:["freebsd"] (12 :: range 14 23)];
}

let distributions = [
  homebrew; macports; arch; ubuntu; debian; fedora; oraclelinux; centos;
  alpine; opensuse_leap; opensuse_tumbleweed; freebsd;
]

let version_filter releases first last_index =
  let lower =
    Option.map (Printf.sprintf {|os-version >= "%s"|}) first.os_version in
  let upper =
    match List.nth_opt releases (last_index + 1) with
    | None -> None
    | Some next ->
        Option.map (Printf.sprintf {|os-version < "%s"|}) next.os_version in
  List.filter_map Fun.id [lower; upper]

(* Consecutive releases that select the same packages are grouped in a
   single depext. *)
let add_distribution_depexts buffer version distribution =
  let choices =
    List.mapi (fun index release ->
      index, release,
      Option.map (distribution.packages release)
        (best_available version release))
      distribution.releases in
  let rec group accu choices =
    match choices with
    | [] -> List.rev accu
    | (index, release, packages) :: tl ->
        match accu with
        | (first, _, packages') :: accu' when packages = packages' ->
            group ((first, index, packages) :: accu') tl
        | _ -> group ((release, index, packages) :: accu) tl in
  group [] choices |> List.iter (fun (first, last_index, packages) ->
    packages |> Option.iter (fun packages ->
      let filter =
        String.concat " & "
          (distribution.filter ::
           version_filter distribution.releases first last_index) in
      Printf.bprintf buffer "  [%s]\n    {%s}\n" (quote_packages packages)
        filter))

let accept_failures version =
  List.concat_map (fun distribution ->
    List.concat_map (fun release ->
      match best_available version release with
      | None -> release.ci
      | Some _ -> []) distribution.releases) distributions

let generate_opam_file infos opam_file version =
  let buffer = Buffer.create 1024 in
  Printf.bprintf buffer {|opam-version: "2.0"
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
|} version;
  List.iter (add_distribution_depexts buffer version) distributions;
  Buffer.add_string buffer {|  ["libclang-dev" "llvm-dev" "clang"] {
    (os-family = "debian" | os-family = "ubuntu") &
    os-distribution != "debian" & os-distribution != "ubuntu"}
  ["llvm-core/clang"] {os-distribution = "gentoo"}
]
x-ci-accept-failures: [
  "oraclelinux-7" # clang-devel is not available
|};
  accept_failures version |> List.iter (fun ci ->
    Printf.bprintf buffer {|  "%s" # no LLVM <= %d available
|} ci version);
  Printf.bprintf buffer {|]
extra-source "configure.ml" {
  src:
    "%s"
  checksum:
    "%s"
}
extra-source "utils.ml" {
  src:
    "%s"
  checksum:
    "%s"
}
synopsis: "Virtual package relying on the installation of llvm and clang libraries (<= %d.x)"
flags: conf
|} (source_url configure_ml) infos.configure_ml_hash (source_url utils_ml)
    infos.utils_ml_hash version;
  Out_channel.with_open_text opam_file (fun oc ->
    Buffer.output_buffer oc buffer)

let generate infos version =
  let package_dir = Printf.sprintf "conf-libclang.%d" version in
  let opam_file = Filename.concat package_dir "opam" in
  mkdir_noerr package_dir;
  generate_opam_file infos opam_file version

let () =
  let infos = get_infos () in
  for version = min_version to max_version do
    generate infos version
  done
