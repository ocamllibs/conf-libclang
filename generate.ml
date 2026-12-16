(* Generates conf-libclang.N/opam for N in [min_version, max_version].

   conf-libclang.N must install the development packages of the newest
   LLVM/Clang release <= N that the system provides. For each distribution,
   we describe which LLVM major versions are packaged in each release
   (surveyed in the official images, see README.md), and each release gets
   the newest available version <= N.

   With --ci, also writes in _ci/:
   - repo/: an opam repository with the conf-libclang.N packages reduced to
     their depexts, to test them with opam install --depext-only;
   - jobs.yml: the child pipeline with the jobs that check the tables
     against the package repositories (survey) and that install and use
     the depexts (test), see .gitlab-ci.yml;
   - jobs.tsv: the same jobs, for ci/local.sh. *)

open Stdcompat

let min_version = 10

let max_version = 23

(* The packages build configure.ml and utils.ml from the GitHub archive of
   this tag (the url section). The packages are not flagged "conf": opam lint
   error 46 forbids sources in conf packages, and opam-repository's CI
   refuses packages without an url archive. When configure.ml or utils.ml
   change, push a new tag and update both values: the checksum is the
   sha512 of the archive, as GitHub serves it (see README.md). *)
let source_tag = "opam.2026-12-04"

let source_archive_checksum =
  "sha512=fb96a9d7a65c25410ebbac2802c283c05150db0dc10cbdc4815ad1956d6e5394\
   ccfe81f8e2823c0c8366585ad6bc02f38586137e46f23bf65866bc874adbccfa"

let source_archive_url =
  Printf.sprintf
    "https://github.com/ocamllibs/conf-libclang/archive/refs/tags/%s.tar.gz"
    source_tag

let rec mkdir_p path =
  if not (Sys.file_exists path) then
    begin
      mkdir_p (Filename.dirname path);
      Sys.mkdir path 0o755
    end

let write_file path contents =
  mkdir_p (Filename.dirname path);
  Out_channel.with_open_text path (fun oc ->
    Out_channel.output_string oc contents)

(* A release of a distribution: [os_version] is the lower bound of the
   os-version values it covers (it covers every os-version up to the next
   release; the last release covers every newer os-version). [os_version] is
   [None] for rolling distributions. *)
type release = {
  os_version : string option;
  ci : string list; (* names of the opam-repository CI platforms *)
  images : string list; (* Docker images where the release is tested *)
  available : int list; (* LLVM major versions with all needed packages *)
  default : int option; (* version of the unversioned packages, if needed *)
  broken : (int * string) list;
    (* versions that are packaged but not usable, with the reason: the
       previous available version is installed instead, with a warning *)
}

type distribution = {
  filter : string; (* opam filter selecting the distribution *)
  releases : release list; (* oldest first *)
  packages : release -> int -> string list;
  survey : string option; (* method of ci/survey.sh *)
  test : bool; (* depexts can be tested in [images] *)
}

let release ?os_version ?(ci = []) ?(images = []) ?default ?(broken = [])
    available =
  { os_version; ci; images; available; default; broken }

let distribution ?survey ?(test = true) ~filter ~packages releases =
  { filter; releases; packages; survey; test }

let range first last = List.init (last - first + 1) (fun i -> first + i)

let best_available upperbound (release : release) : int option =
  List.fold_left (fun best version ->
    if version <= upperbound && not (List.mem_assoc version release.broken)
    then
      match best with
      | Some best when best >= version -> Some best
      | _ -> Some version
    else best) None release.available

(* Broken versions skipped by conf-libclang.[upperbound] *)
let skipped upperbound (release : release) : (int * string) list =
  let best = best_available upperbound release in
  List.filter (fun (version, _) ->
    version <= upperbound &&
    match best with None -> true | Some best -> version > best)
    release.broken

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

(* Releases without images are end-of-life: they are kept for completeness
   but cannot be checked anymore. *)
let ubuntu = distribution ~survey:"deb" ~filter:{|os-distribution = "ubuntu"|}
  ~packages:deb_packages [
    release ~os_version:"20.04" ~ci:["ubuntu-20.04"] ~images:["ubuntu:20.04"]
      (range 7 12 @ [18]);
    release ~os_version:"20.10" (range 8 11);
    release ~os_version:"21.04" [9; 11; 12];
    release ~os_version:"21.10" [9; 11; 12; 13];
    release ~os_version:"22.04" ~ci:["ubuntu-22.04"] ~images:["ubuntu:22.04"]
      (range 11 15);
    release ~os_version:"22.10" [11; 13; 14; 15];
    release ~os_version:"23.04" (range 13 16);
    release ~os_version:"23.10" (range 13 17);
    release ~os_version:"24.04" ~ci:["ubuntu-24.04"] ~images:["ubuntu:24.04"]
      (range 14 20);
    release ~os_version:"24.10" (range 14 19);
    release ~os_version:"25.04" ([14; 15] @ range 17 20);
    release ~os_version:"25.10" ~ci:["ubuntu-25.10"] ~images:["ubuntu:25.10"]
      (14 :: range 17 21);
    release ~os_version:"26.04" ~ci:["ubuntu-26.04"] ~images:["ubuntu:26.04"]
      (range 17 22);
  ]

(* debian-testing and debian-unstable have no VERSION_ID: their os-version
   (e.g. "forky/sid") is greater than any number. Debian 11 is archived
   (ci/prepare.sh uses archive.debian.org). *)
let debian = distribution ~survey:"deb" ~filter:{|os-distribution = "debian"|}
  ~packages:(fun release version ->
    if version = 7 then ["libclang-7-dev"; "llvm-7-dev"; "clang-7"]
    else deb_packages release version) [
    release ~os_version:"10" [7; 11; 13];
    release ~os_version:"11" ~ci:["debian-11"] ~images:["debian:11"]
      [9; 11; 13; 16; 19; 22];
    release ~os_version:"12" ~ci:["debian-12"] ~images:["debian:12"]
      [13; 14; 15; 16; 19; 22];
    release ~os_version:"13" ~ci:["debian-13"] ~images:["debian:13"]
      [17; 18; 19; 22];
    release ~os_version:"14" ~ci:["debian-testing"; "debian-unstable"]
      ~images:["debian:testing"; "debian:unstable"] [21; 22; 23];
  ]

(* Fedora ships the current version as clang-devel and older ones as
   clangN-devel (compat packages): the current version of the last known
   release is expected to become a compat package in the next releases, so
   newer releases get only versioned names. *)
let fedora_broken = [
  15, "the CMake files of clang15-devel are broken \
       (ClangTargets.cmake references diagtool, which is not packaged)"]

let fedora = distribution ~survey:"fedora" ~filter:{|os-distribution = "fedora"|}
  ~packages:(fun release version ->
    (if Some version = release.default then
       ["clang-devel"; "llvm-devel"; "llvm-static"]
     else
       [Printf.sprintf "clang%d-devel" version;
        Printf.sprintf "llvm%d-devel" version;
        Printf.sprintf "llvm%d-static" version]) @
    ["zlib-devel"; "redhat-rpm-config"]) [
    release ~os_version:"41" ~ci:["fedora-41"] ~images:["fedora:41"]
      ~default:19 ~broken:fedora_broken [13; 15; 17; 18; 19];
    release ~os_version:"42" ~ci:["fedora-42"] ~images:["fedora:42"]
      ~default:20 ~broken:fedora_broken [13; 15; 17; 18; 19; 20];
    release ~os_version:"43" ~ci:["fedora-43"] ~images:["fedora:43"]
      ~default:21 ~broken:fedora_broken ([13; 15] @ range 17 21);
    release ~os_version:"44" ~ci:["fedora-44"] ~images:["fedora:44"]
      ~default:22 ~broken:fedora_broken ([13; 15] @ range 17 22);
    release ~os_version:"45" ~ci:["fedora-45"] ~images:["fedora:45"]
      ~default:23 ~broken:fedora_broken (15 :: range 18 23);
    release ~os_version:"46" ~broken:fedora_broken (15 :: range 18 23);
  ]

(* Oracle Linux and CentOS Stream ship every LLVM version under the same
   package names (clang-devel, llvm-devel, llvm-static). dnf can install a
   given major version (e.g. "clang-devel(major) = 18"), but opam checks that
   depexts are installed with "rpm -q --whatprovides", which rejects such
   names: only the newest version, installed by default, is reachable. *)
let rhel_packages _release _version =
  ["clang-devel"; "llvm-devel"; "llvm-static"; "zlib-devel"]

let oraclelinux = distribution ~survey:"rhel" ~filter:{|os-distribution = "ol"|}
  ~packages:rhel_packages [
    release ~os_version:"8"
      ~ci:["oraclelinux-8"; "oraclelinux-9"; "oraclelinux-10"]
      ~images:["oraclelinux:8"; "oraclelinux:9"; "oraclelinux:10"] [22];
  ]

let centos = distribution ~survey:"rhel" ~filter:{|os-distribution = "centos"|}
  ~packages:rhel_packages [
    release ~os_version:"9" ~ci:["centos-9"; "centos-10"]
      ~images:["quay.io/centos/centos:stream9";
               "quay.io/centos/centos:stream10"] [23];
  ]

(* clang's CMake config files need llvmN-static, llvmN-gtest (since 17) and
   clangN-extra-tools. *)
let alpine = distribution ~survey:"alpine"
  ~filter:{|os-distribution = "alpine"|}
  ~packages:(fun _release version ->
    List.map (fun f -> f version)
      [Printf.sprintf "clang%d-dev"; Printf.sprintf "clang%d-static";
       Printf.sprintf "clang%d-extra-tools"; Printf.sprintf "llvm%d-dev";
       Printf.sprintf "llvm%d-static"] @
    (if version >= 17 then [Printf.sprintf "llvm%d-gtest" version] else [])) [
    release ~os_version:"3.20" ~ci:["alpine-3.20"] ~images:["alpine:3.20"]
      ~broken:[18, "clang18 18.1.6 and llvm18 18.1.8 are inconsistent \
                    (ClangConfig.cmake requires LLVM 18.1.6 exactly)"]
      (range 15 18);
    release ~os_version:"3.21" ~ci:["alpine-3.21"] ~images:["alpine:3.21"]
      (range 15 19);
    release ~os_version:"3.22" ~ci:["alpine-3.22"] ~images:["alpine:3.22"]
      (range 15 20);
    release ~os_version:"3.23" ~ci:["alpine-3.23"] ~images:["alpine:3.23"]
      (16 :: range 18 21);
    release ~os_version:"3.24" ~ci:["alpine-3.24"] ~images:["alpine:3.24"]
      [16; 18; 20; 21; 22];
  ]

let opensuse_packages zlib _release version =
  [Printf.sprintf "clang%d-devel" version; Printf.sprintf "llvm%d-devel" version;
   zlib]

let opensuse_leap = distribution ~survey:"suse"
  ~filter:{|os-distribution = "opensuse-leap"|}
  ~packages:(fun release version ->
    let zlib =
      if release.os_version = Some "15.6" then "zlib-devel"
      else "zlib-ng-compat-devel" in
    opensuse_packages zlib release version) [
    release ~os_version:"15.6" ~ci:["opensuse-15.6"]
      ~images:["opensuse/leap:15.6"]
      ~broken:[11, "clang11-devel is not installable \
                    (it requires clang-tools = 11.0.1, which is missing)"]
      [5; 7; 9; 11; 13; 14; 15; 17; 19];
    release ~os_version:"16.0" ~ci:["opensuse-16.0"]
      ~images:["opensuse/leap:16.0"] [15; 17; 19; 21];
  ]

let opensuse_tumbleweed = distribution ~survey:"suse"
  ~filter:{|os-distribution = "opensuse-tumbleweed"|}
  ~packages:(opensuse_packages "zlib-ng-compat-devel")
  [release ~ci:["opensuse-tumbleweed"] ~images:["opensuse/tumbleweed"]
     (range 18 23)]

(* llvm and clang are the current version (23), older ones are llvmN and
   clangN. llvm does not provide llvm23. *)
let arch = distribution ~survey:"arch" ~filter:{|os-distribution = "arch"|}
  ~packages:(fun release version ->
    if Some version = release.default then ["llvm"; "clang"]
    else [Printf.sprintf "llvm%d" version; Printf.sprintf "clang%d" version])
  [release ~ci:["archlinux"] ~images:["archlinux:latest"] ~default:23
     (range 20 23)]

(* llvm@N formulae for N < 14 have been removed. llvm@23 is only an alias of
   llvm: opam checks installed formulae with "brew list --full-name", which
   lists llvm, so the current version must be required as llvm. The survey
   uses the formulae.brew.sh API (from any image). *)
let homebrew = distribution ~survey:"homebrew" ~test:false
  ~filter:{|os-distribution = "homebrew" & os = "macos"|}
  ~packages:(fun release version ->
    if Some version = release.default then ["llvm"]
    else [Printf.sprintf "llvm@%d" version])
  [release ~ci:["macos-homebrew"] ~images:["alpine:3.24"] ~default:23
     (range 14 23)]

(* libclang is in the clang-N port. *)
let macports = distribution ~test:false
  ~filter:{|os-distribution = "macports" & os = "macos"|}
  ~packages:(fun _release version ->
    [Printf.sprintf "llvm-%d" version; Printf.sprintf "clang-%d" version])
  [release (range 11 23)]

(* devel/llvm11 has expired and devel/llvm13 expires on 2026-12-25. *)
let freebsd = distribution ~test:false ~filter:{|os = "freebsd"|}
  ~packages:(fun _release version -> [Printf.sprintf "devel/llvm%d" version])
  [release ~ci:["freebsd"] (12 :: range 14 23)]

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

let warning version release =
  match skipped version release, best_available version release with
  | [], _ | _, None -> None
  | skipped, Some best ->
      Some (Printf.sprintf "LLVM %s not used on this system: %s. \
          LLVM %d is used instead."
        (String.concat ", " (List.map (fun (v, _) -> string_of_int v) skipped))
        (String.concat "; " (List.map snd skipped)) best)

(* Consecutive releases that select the same packages (and the same warning)
   are grouped in a single depext. *)
let distribution_choices version distribution =
  let choices =
    List.mapi (fun index release ->
      index, release,
      (Option.map (distribution.packages release)
         (best_available version release),
       warning version release))
      distribution.releases in
  let rec group accu choices =
    match choices with
    | [] -> List.rev accu
    | (index, release, choice) :: tl ->
        match accu with
        | (first, _, choice') :: accu' when choice = choice' ->
            group ((first, index, choice) :: accu') tl
        | _ -> group ((release, index, choice) :: accu) tl in
  group [] choices |> List.map (fun (first, last_index, choice) ->
    String.concat " & "
      (distribution.filter ::
       version_filter distribution.releases first last_index), choice)

let accept_failures version =
  List.concat_map (fun distribution ->
    List.concat_map (fun release ->
      match best_available version release with
      | None -> release.ci
      | Some _ -> []) distribution.releases) distributions

let other_depexts = {|  ["libclang-dev" "llvm-dev" "clang"] {
    (os-family = "debian" | os-family = "ubuntu") &
    os-distribution != "debian" & os-distribution != "ubuntu"}
  ["llvm-core/clang"] {os-distribution = "gentoo"}
|}

let add_depexts buffer version =
  Buffer.add_string buffer "depexts: [\n";
  let choices = List.concat_map (distribution_choices version) distributions in
  choices |> List.iter (fun (filter, (packages, _)) ->
    packages |> Option.iter (fun packages ->
      Printf.bprintf buffer "  [%s]\n    {%s}\n" (quote_packages packages)
        filter));
  Buffer.add_string buffer other_depexts;
  Buffer.add_string buffer "]\n";
  match List.filter_map (fun (filter, (_, warning)) ->
      Option.map (fun warning -> filter, warning) warning) choices with
  | [] -> ()
  | warnings ->
      Buffer.add_string buffer "post-messages: [\n";
      warnings |> List.iter (fun (filter, warning) ->
        Printf.bprintf buffer "  \"%s\"\n    {%s}\n" warning filter);
      Buffer.add_string buffer "]\n"

let generate_opam_file version =
  let buffer = Buffer.create 1024 in
  Printf.bprintf buffer {|opam-version: "2.0"
maintainer: "Thierry Martinez <martinez@nsup.org>"
authors: "The LLVM team"
homepage: "http://llvm.org"
bug-reports: "https://github.com/thierry-martinez/conf-libclang"
dev-repo: "git+https://github.com/ocamllibs/conf-libclang.git"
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
|} version;
  add_depexts buffer version;
  Buffer.add_string buffer {|x-ci-accept-failures: [
  "oraclelinux-7" # clang-devel is not available
|};
  accept_failures version |> List.iter (fun ci ->
    Printf.bprintf buffer {|  "%s" # no LLVM <= %d available
|} ci version);
  Printf.bprintf buffer {|]
url {
  src:
    "%s"
  checksum:
    "%s"
}
synopsis: "Virtual package relying on the installation of llvm and clang libraries (<= %d.x)"
|} source_archive_url source_archive_checksum version;
  write_file (Printf.sprintf "conf-libclang.%d/opam" version)
    (Buffer.contents buffer)

(* CI *)

let ci_dir = "_ci"

(* The package reduced to its depexts, for opam install --depext-only *)
let generate_test_package version =
  let buffer = Buffer.create 1024 in
  Buffer.add_string buffer "opam-version: \"2.0\"\nsynopsis: \"test\"\n\
    flags: conf\n";
  add_depexts buffer version;
  write_file
    (Printf.sprintf "%s/repo/packages/conf-libclang/conf-libclang.%d/opam"
       ci_dir version)
    (Buffer.contents buffer)

type job = {
  name : string;
  kind : string; (* survey or test: template in ci/jobs-common.yml *)
  image : string;
  variables : (string * string) list;
}

let ints l = String.concat " " (List.map string_of_int l)

let job_name image = String.map (function ':' | '/' -> '-' | c -> c) image

(* The GitLab runners pull anonymously, and the Docker Hub limit of
   unauthenticated pulls is reached when the child pipeline starts its 150
   jobs: the images are pulled from mirrors instead (the official images of
   Docker Hub are mirrored on Amazon ECR Public). Local runs (ci/local.sh)
   keep the Docker Hub names of jobs.tsv. *)
let mirror image =
  let prefix p = String.starts_with ~prefix:p image in
  if prefix "quay.io/" then image
  else if prefix "opensuse/" then
    "registry.opensuse.org/" ^
      (if String.contains image ':' then image else image ^ ":latest")
  else "public.ecr.aws/docker/library/" ^ image

let survey_jobs distribution =
  distribution.survey |> Option.to_list |> List.concat_map (fun survey ->
    distribution.releases |> List.concat_map (fun release ->
      release.images |> List.map (fun image -> {
        name = Printf.sprintf "survey:%s%s" survey
          (if survey = "homebrew" then "" else ":" ^ job_name image);
        image; kind = "survey";
        variables = [
          "SURVEY", survey;
          "EXPECTED_AVAILABLE", ints (List.sort compare release.available);
          "EXPECTED_DEFAULT",
            Option.fold ~none:"" ~some:string_of_int release.default]})))

(* One test for each distinct choice, with the greatest N selecting it. *)
let test_jobs distribution =
  if not distribution.test then [] else
  distribution.releases |> List.concat_map (fun release ->
    let choices =
      List.fold_left (fun accu version ->
        match best_available version release with
        | None -> accu
        | Some best -> (best, version) :: List.remove_assoc best accu)
        [] (range min_version max_version) |> List.rev in
    release.images |> List.concat_map (fun image ->
      choices |> List.map (fun (best, version) -> {
        name = Printf.sprintf "test:%s:%d" (job_name image) version;
        image; kind = "test";
        variables = [
          "N", string_of_int version;
          "EXPECTED_VERSION", string_of_int best;
          "EXPECTED_DEPEXTS",
            String.concat " "
              (List.sort compare (distribution.packages release best))]})))

let generate_ci () =
  let jobs =
    List.concat_map survey_jobs distributions @
    List.concat_map test_jobs distributions in
  (* CI_JOBS_FILTER: comma-separated substrings, keeps the jobs whose name
     contains one of them (e.g. a pipeline variable "survey,test:fedora") *)
  let jobs =
    match Sys.getenv_opt "CI_JOBS_FILTER" with
    | None | Some "" -> jobs
    | Some filter ->
        let patterns = String.split_on_char ',' filter in
        let contains pattern name =
          let n = String.length pattern and m = String.length name in
          let rec at i =
            i + n <= m && (String.sub name i n = pattern || at (i + 1)) in
          at 0 in
        List.filter (fun job ->
          List.exists (fun pattern -> contains pattern job.name) patterns)
          jobs in
  for version = min_version to max_version do
    generate_test_package version
  done;
  write_file (Filename.concat ci_dir "repo/repo") "opam-version: \"2.0\"\n";
  let buffer = Buffer.create 4096 in
  Buffer.add_string buffer "# Generated by generate.ml --ci: do not edit.\n";
  Buffer.add_string buffer
    (In_channel.with_open_text "ci/jobs-common.yml" In_channel.input_all);
  jobs |> List.iter (fun job ->
    Printf.bprintf buffer "%S:\n  extends: .%s\n  image: %S\n  variables:\n"
      job.name job.kind (mirror job.image);
    job.variables |> List.iter (fun (name, value) ->
      Printf.bprintf buffer "    %s: %S\n" name value);
    Buffer.add_char buffer '\n');
  write_file (Filename.concat ci_dir "jobs.yml") (Buffer.contents buffer);
  let tsv = Buffer.create 4096 in
  jobs |> List.iter (fun job ->
    Printf.bprintf tsv "%s\t%s\t%s\n" job.name job.image
      (String.concat "\t"
         (List.map (fun (n, v) -> Printf.sprintf "%s=%s" n v) job.variables)));
  write_file (Filename.concat ci_dir "jobs.tsv") (Buffer.contents tsv)

let () =
  for version = min_version to max_version do
    generate_opam_file version
  done;
  if Array.exists (( = ) "--ci") Sys.argv then generate_ci ()
