{
  description = "A system shell running inside Clozure CL";

  inputs = {
    nixpkgs.url = "github:NixOS/nixpkgs/nixos-unstable";
    # The macOS package tracks the darwin-tested channel separately so its
    # SBCL can move without rebuilding the Linux CCL package.
    nixpkgs-darwin.url = "github:NixOS/nixpkgs/nixpkgs-unstable";
    # Newer Nixpkgs releases lack a working SBCL build for Intel Macs.
    nixpkgs-intel.url = "github:NixOS/nixpkgs/nixpkgs-25.05-darwin";
  };

  outputs =
    {
      self,
      nixpkgs,
      nixpkgs-darwin,
      nixpkgs-intel,
    }:
    let
      system = "x86_64-linux";
      pkgs = import nixpkgs { inherit system; };
      lib = pkgs.lib;
      version = "2.1.0";
      buildCommit = self.shortRev or self.dirtyShortRev or "unknown";

      dependencyLines = lib.splitString "\n" (builtins.readFile ./dependencies.lock);
      dependencyRevision =
        name:
        let
          prefix = "${name}=";
          matches = builtins.filter (line: lib.hasPrefix prefix line) dependencyLines;
        in
        if builtins.length matches != 1 then
          throw "dependencies.lock must contain exactly one ${prefix} entry"
        else
          let
            revision = lib.removePrefix prefix (builtins.head matches);
          in
          if builtins.match "[0-9a-f]{40}" revision == null then
            throw "dependencies.lock ${prefix} entry must be a full Git revision"
          else
            revision;

      cclBaseRev = dependencyRevision "ccl-base";
      cclXstateRev = dependencyRevision "ccl-xstate";
      cclRev = dependencyRevision "ccl";
      clinediRev = dependencyRevision "clinedi";
      structlispRev = dependencyRevision "structlisp";
      clColoristRev = dependencyRevision "cl-colorist";
      colorlispRev = dependencyRevision "colorlisp";
      colordiffRev = dependencyRevision "colordiff";

      clinediSource = pkgs.fetchgit {
        name = "clinedi-${builtins.substring 0 7 clinediRev}";
        url = "https://github.com/lambda-symbolics/clinedi.git";
        rev = clinediRev;
        hash = "sha256-u2antKUlqo1s5fStyJXUIWdrpjmS08CaWYndsUfDU/o=";
        leaveDotGit = true;
      };

      structlispSource = pkgs.fetchgit {
        name = "structlisp-${builtins.substring 0 7 structlispRev}";
        url = "https://github.com/lambda-symbolics/structlisp.git";
        rev = structlispRev;
        hash = "sha256-RmJDWvqPOjwh6M/7pyxedy9Q7nctLcphVLHMqD7+/64=";
        leaveDotGit = true;
      };

      clColoristSource = pkgs.fetchgit {
        name = "cl-colorist-${builtins.substring 0 7 clColoristRev}";
        url = "https://github.com/lambda-symbolics/cl-colorist.git";
        rev = clColoristRev;
        hash = "sha256-ZnX5+Id9bzvQ2G1wbhd3epVg6HzAHhFSP+gUCREfBBw=";
        leaveDotGit = true;
      };

      colorlispSource = pkgs.fetchgit {
        name = "colorlisp-${builtins.substring 0 7 colorlispRev}";
        url = "https://github.com/lambda-symbolics/colorlisp.git";
        rev = colorlispRev;
        hash = "sha256-qLznQ/DEKt+HufP4wGSTwaH8bMEqgHoiE8V3NtNp5VI=";
        leaveDotGit = true;
      };

      colordiffSource = pkgs.fetchgit {
        name = "colordiff-${builtins.substring 0 7 colordiffRev}";
        url = "https://github.com/lambda-symbolics/colordiff.git";
        rev = colordiffRev;
        hash = "sha256-2UbjHhFW44hcnspZEF2Y+ZsclZGE08e75ZTfC4Gg70I=";
        leaveDotGit = true;
      };

      # The CCL release archive supplies bootstrap binaries that are absent
      # from Git. Keep that archive as the base, but fetch every divergent
      # source change from its immutable commit in the maintained fork.
      cclXstatePatch = pkgs.fetchurl {
        url = "https://github.com/luciusmagn/ccl/commit/${cclXstateRev}.diff";
        hash = "sha256-YSitne9gEbXXQTZc0Pndc9YUefzIcEWdaQ2MooRQ0Vk=";
      };

      cclArgvPatch = pkgs.fetchurl {
        url = "https://github.com/luciusmagn/ccl/commit/${cclRev}.diff";
        hash = "sha256-q41Ywy0qIllOg/oaCO/ts3A1KfKMnW2Rw3KAv5DwVGg=";
      };

      quicklispProjectArchives = [
        (pkgs.fetchurl {
          url = "https://beta.quicklisp.org/archive/alexandria/2024-10-12/alexandria-20241012-git.tgz";
          hash = "md5-JEO5hs0nYPvZM4YxHw3OIQ==";
        })
        (pkgs.fetchurl {
          url = "https://beta.quicklisp.org/archive/babel/2026-01-01/babel-20260101-git.tgz";
          hash = "md5-YJwiEo3h/ZML21J9j5hSlw==";
        })
        (pkgs.fetchurl {
          url = "https://beta.quicklisp.org/archive/cffi/2026-01-01/cffi-20260101-git.tgz";
          hash = "md5-RubiAmn0u6CgzHk6+Sc6Ww==";
        })
        (pkgs.fetchurl {
          url = "https://beta.quicklisp.org/archive/cl-ppcre/2025-06-22/cl-ppcre-20250622-git.tgz";
          hash = "md5-5poTLfO75dJRc3g0wP267Q==";
        })
        (pkgs.fetchurl {
          url = "https://beta.quicklisp.org/archive/trivial-features/2025-06-22/trivial-features-20250622-git.tgz";
          hash = "md5-m6Er6bTs1leX6t9BRzmJ8A==";
        })
        (pkgs.fetchurl {
          url = "https://beta.quicklisp.org/archive/trivial-gray-streams/2024-10-12/trivial-gray-streams-20241012-git.tgz";
          hash = "md5-rw1kuvtgMmWRUqWvqzi/3w==";
        })
      ];

      quicklispTemplateFor = p:
        let
          quicklispTar = p.fetchurl {
            url = "https://beta.quicklisp.org/client/2021-02-13/quicklisp.tar";
            hash = "sha256-qKPIyRtR3RhRdautTXw5meu04lIL5abO4hJwNaxsh74=";
          };

          quicklispSetup = p.fetchurl {
            url = "https://beta.quicklisp.org/client/2021-02-11/setup.lisp";
            hash = "sha256-VJ/j5+DyZp2u3phDfJnNYOAsC4U209E1yaqdNG7ZUbY=";
          };

          quicklispAsdf = p.fetchurl {
            url = "https://beta.quicklisp.org/asdf/3.2.1/asdf.lisp";
            hash = "sha256-UZEvP3wsYsIE9RXZc0bVYBFSg5m78KdqEjMYND69i/A=";
          };

          quicklispClientInfo = p.fetchurl {
            url = "https://beta.quicklisp.org/client/2021-02-13/client-info.sexp";
            hash = "sha256-tPUVxe0gTZ+k6oY35gwLEldWCfRQ8mkZ2/uDXuKZM+A=";
          };

          quicklispDistInfo = p.fetchurl {
            url = "https://beta.quicklisp.org/dist/quicklisp/2026-01-01/distinfo.txt";
            hash = "sha256-/ENut1gsi2ny7IfXe9qkCHUCMo3sCfIcV214+si/XhU=";
          };

          quicklispReleases = p.fetchurl {
            url = "https://beta.quicklisp.org/dist/quicklisp/2026-01-01/releases.txt";
            hash = "sha256-nK1ZOY52ADLeAFPK/P3PFutDfK8aINZWaKjjtyZIXaQ=";
          };

          quicklispSystems = p.fetchurl {
            url = "https://beta.quicklisp.org/dist/quicklisp/2026-01-01/systems.txt";
            hash = "sha256-y4MJMhhAiHtUL6hT3E/pX5pOotfKAoxSHTK2fSvfUcc=";
          };
        in
        p.runCommand "cclsh-quicklisp-2026-01-01"
          {
            nativeBuildInputs = [ p.gnutar ];
          }
          ''
            mkdir -p "$out"
            tar -xf ${quicklispTar} -C "$out"
            cp ${quicklispSetup} "$out/setup.lisp"
            cp ${quicklispAsdf} "$out/asdf.lisp"
            cp ${quicklispClientInfo} "$out/client-info.sexp"
            mkdir -p "$out/dists/quicklisp" "$out/local-projects"
            cp ${quicklispDistInfo} "$out/dists/quicklisp/distinfo.txt"
            cp ${quicklispReleases} "$out/dists/quicklisp/releases.txt"
            cp ${quicklispSystems} "$out/dists/quicklisp/systems.txt"
            touch "$out/dists/quicklisp/enabled.txt"
          '';

      quicklispTemplate = quicklispTemplateFor pkgs;

      patchedCcl = pkgs.ccl.overrideAttrs (old: {
        patches = (old.patches or [ ]) ++ [
          cclXstatePatch
          cclArgvPatch
        ];
      });

      cclPatchProvenance =
        pkgs.runCommand "cclsh-ccl-patch-provenance"
          {
            nativeBuildInputs = [
              pkgs.gnutar
              pkgs.patch
            ];
          }
          ''
            mkdir local fork
            tar -xf ${pkgs.ccl.src} -C local --strip-components=1
            tar -xf ${pkgs.ccl.src} -C fork --strip-components=1

            patch -d local -p1 < ${./patches/ccl-linux-xstate.patch}
            patch -d local -p1 < ${./patches/ccl-cclsh-argv.patch}
            patch -d fork -p1 < ${cclXstatePatch}
            patch -d fork -p1 < ${cclArgvPatch}

            cmp local/lisp-kernel/x86-exceptions.c \
              fork/lisp-kernel/x86-exceptions.c
            cmp local/lisp-kernel/pmcl-kernel.c \
              fork/lisp-kernel/pmcl-kernel.c
            printf '%s\n' \
              "base ${cclBaseRev}" \
              "xstate ${cclXstateRev}" \
              "runtime ${cclRev}" \
              >$out
          '';

      cclsh = pkgs.stdenv.mkDerivation {
        pname = "cclsh";
        inherit version;
        src = self;

        nativeBuildInputs = [
          patchedCcl
          pkgs.coreutils
          pkgs.findutils
          pkgs.git
          pkgs.gnugrep
          pkgs.gnumake
          pkgs.util-linux
        ];

        postPatch = ''
          patchShebangs scripts tests
          substituteInPlace scripts/build scripts/verify-argument-boundary \
            --replace-fail /usr/bin/timeout ${pkgs.coreutils}/bin/timeout
          substituteInPlace scripts/verify-argument-boundary \
            --replace-fail /usr/bin/id ${pkgs.coreutils}/bin/id
          substituteInPlace source/pipeline.lisp \
            --replace-fail /usr/bin/cat ${pkgs.coreutils}/bin/cat \
            --replace-fail /bin/cat ${pkgs.coreutils}/bin/cat \
            --replace-fail /usr/bin/sh ${pkgs.runtimeShell} \
            --replace-fail /bin/sh ${pkgs.runtimeShell}
        '';

        buildPhase = ''
          runHook preBuild

          export HOME="$TMPDIR/home"
          mkdir -p "$HOME" "$out/share/cclsh"

          cp -R ${clinediSource} "$out/share/cclsh/clinedi"
          chmod -R u+w "$out/share/cclsh/clinedi"
          git -C "$out/share/cclsh/clinedi" reset --hard ${clinediRev}
          git -C "$out/share/cclsh/clinedi" clean -fdx

          cp -R ${structlispSource} "$out/share/cclsh/structlisp"
          chmod -R u+w "$out/share/cclsh/structlisp"
          git -C "$out/share/cclsh/structlisp" reset --hard ${structlispRev}
          git -C "$out/share/cclsh/structlisp" clean -fdx

          cp -R ${clColoristSource} "$out/share/cclsh/cl-colorist"
          chmod -R u+w "$out/share/cclsh/cl-colorist"
          git -C "$out/share/cclsh/cl-colorist" reset --hard ${clColoristRev}
          git -C "$out/share/cclsh/cl-colorist" clean -fdx

          cp -R ${colorlispSource} "$out/share/cclsh/colorlisp"
          chmod -R u+w "$out/share/cclsh/colorlisp"
          git -C "$out/share/cclsh/colorlisp" reset --hard ${colorlispRev}
          git -C "$out/share/cclsh/colorlisp" clean -fdx

          cp -R ${colordiffSource} "$out/share/cclsh/colordiff"
          chmod -R u+w "$out/share/cclsh/colordiff"
          git -C "$out/share/cclsh/colordiff" reset --hard ${colordiffRev}
          git -C "$out/share/cclsh/colordiff" clean -fdx

          for archive in ${lib.concatStringsSep " " (map toString quicklispProjectArchives)}; do
            tar -xf "$archive" -C "$out/share/cclsh"
          done

          cp -R ${quicklispTemplate} "$TMPDIR/quicklisp"
          chmod -R u+w "$TMPDIR/quicklisp"
          mkdir -p "$TMPDIR/quicklisp/local-init"
          printf '%s\n' \
            '(in-package #:quicklisp-client)' \
            "(pushnew #P\"$out/share/cclsh/\" *local-project-directories* :test #'equal)" \
            >"$TMPDIR/quicklisp/local-init/cclsh.lisp"

          export CCLSH_CCL=${patchedCcl}/share/ccl-installation/lx86cl64
          export CCLSH_CCL_IMAGE=${patchedCcl}/share/ccl-installation/lx86cl64.image
          export CCLSH_BUILD_COMMIT=${lib.escapeShellArg buildCommit}
          export CCLSH_CLINEDI_SOURCE="$out/share/cclsh/clinedi"
          export CCLSH_STRUCTLISP_SOURCE="$out/share/cclsh/structlisp"
          export CCLSH_CL_COLORIST_SOURCE="$out/share/cclsh/cl-colorist"
          export CCLSH_COLORLISP_SOURCE="$out/share/cclsh/colorlisp"
          export CCLSH_COLORDIFF_SOURCE="$out/share/cclsh/colordiff"
          export CCLSH_PROJECTS_SOURCE="$out/share/cclsh"
          export CCLSH_QUICKLISP_SETUP="$TMPDIR/quicklisp/setup.lisp"
          export CCLSH_PACKAGED_QUICKLISP_TEMPLATE="$out/share/cclsh/quicklisp"
          export ASDF_OUTPUT_TRANSLATIONS="$PWD/:$TMPDIR/cclsh-fasl/"
          # ColorLisp compiles Tree-sitter in the empty validation home.
          export CCLSH_BUILD_VALIDATION_TIMEOUT=120
          scripts/build
          scripts/build-fast

          runHook postBuild
        '';

        installPhase = ''
          runHook preInstall

          mkdir -p "$out/bin" "$out/share/cclsh/quicklisp"
          cp -L cclsh "$out/bin/cclsh"
          cp -L cclsh.image "$out/bin/cclsh.image"
          cp -L cclsh-fast "$out/bin/cclsh-fast"
          cp -R ${quicklispTemplate}/. "$out/share/cclsh/quicklisp/"
          rm -rf "$out/share/cclsh/clinedi/.git"
          rm -rf "$out/share/cclsh/structlisp/.git"
          rm -rf "$out/share/cclsh/cl-colorist/.git"
          rm -rf "$out/share/cclsh/colorlisp/.git"
          rm -rf "$out/share/cclsh/colordiff/.git"

          runHook postInstall
        '';

        dontStrip = true;

        meta = {
          description = "System shell running inside Clozure CL";
          homepage = "https://github.com/lambda-symbolics/cclsh";
          license = lib.licenses.isc;
          mainProgram = "cclsh";
          platforms = [ "x86_64-linux" ];
        };
      };

      portableCclsh = cclsh.overrideAttrs (old: {
        pname = "cclsh-portable";
        buildPhase =
          lib.replaceStrings
            [
              ''
                export CCLSH_PACKAGED_QUICKLISP_TEMPLATE="$out/share/cclsh/quicklisp"
              ''
            ]
            [ "" ]
            old.buildPhase;
      });

      # macOS has no CCLSH CCL image; it runs the SBCL source launcher over
      # the same locked sibling sources. On first use without ~/quicklisp,
      # the wrapper seeds the packaged Quicklisp template where saved images
      # put theirs; Quicklisp then fetches the SBCL host libraries.
      darwinSystems = [
        "aarch64-darwin"
        "x86_64-darwin"
      ];

      sbclLauncherFor =
        darwinSystem:
        let
          packages = if darwinSystem == "x86_64-darwin" then nixpkgs-intel else nixpkgs-darwin;
          p = import packages { system = darwinSystem; };
          template = quicklispTemplateFor p;
          # Plain trees: leaveDotGit hashes are not reproducible across hosts.
          source =
            name: rev: hash:
            p.fetchFromGitHub {
              owner = "lambda-symbolics";
              repo = name;
              inherit rev hash;
            };
          sources = {
            clinedi = source "clinedi" clinediRev "sha256-zqVfTJ2bJvNZ485wqnhCNDytOZXckIBSBgOY57LScLA=";
            structlisp = source "structlisp" structlispRev "sha256-PkdOV4vZqdksdKl0Kh3rN+geiO8FF/yjVKUFhY1G78E=";
            cl-colorist = source "cl-colorist" clColoristRev "sha256-VrJkXhLkRaAcv+f7ckSgIeH8oU3Ft2XAXaAs13pPNnw=";
            colorlisp = source "colorlisp" colorlispRev "sha256-P8zoiBaNyZpR9QDJOi3wF/D3BWy3GaPOlz/LPBd4Tyc=";
            colordiff = source "colordiff" colordiffRev "sha256-lvTWd4kS2/gfja7pUGIxtD4Mr57TJg+7knQU0zAL6pM=";
          };
        in
        p.stdenvNoCC.mkDerivation {
          pname = "cclsh-sbcl";
          inherit version;
          src = self;
          dontBuild = true;

          installPhase = ''
            runHook preInstall

            root="$out/share/cclsh"
            mkdir -p "$root" "$out/bin"
            cp -R . "$root/cclsh"
            ${lib.concatStringsSep "\n" (
              lib.mapAttrsToList (name: source: ''
                cp -R ${source} "$root/${name}"
              '') sources
            )}
            patchShebangs "$root/cclsh/scripts/cclsh-sbcl"

            cat >"$out/bin/cclsh" <<EOF
            #!${p.runtimeShell}
            set -eu
            if [ -z "\''${CCLSH_QUICKLISP_SETUP:-}" ] && [ ! -f "\$HOME/quicklisp/setup.lisp" ]; then
                ql="\''${CCLSH_QUICKLISP_HOME:-\''${XDG_DATA_HOME:-\$HOME/.local/share}/cclsh/quicklisp}"
                if [ ! -e "\$ql" ]; then
                    mkdir -p "\$(dirname "\$ql")"
                    seed=\$(mktemp -d "\$ql.XXXXXX")
                    cp -R ${template}/. "\$seed/"
                    chmod -R u+w "\$seed"
                    # A second launcher may have installed the template first.
                    if ! ${p.coreutils}/bin/mv -T "\$seed" "\$ql" 2>/dev/null; then
                        rm -rf "\$seed"
                        test -f "\$ql/setup.lisp" || { echo "cclsh: cannot install Quicklisp in \$ql" >&2; exit 1; }
                    fi
                fi
                export CCLSH_QUICKLISP_SETUP="\$ql/setup.lisp"
            fi
            export CCLSH_SBCL="\''${CCLSH_SBCL:-${lib.getExe p.sbcl}}"
            export CCLSH_FASL_CACHE="\''${CCLSH_FASL_CACHE:-\''${XDG_CACHE_HOME:-\$HOME/.cache}/cclsh/fasl/${builtins.baseNameOf p.sbcl}}"
            exec "$root/cclsh/scripts/cclsh-sbcl" "\$@"
            EOF
            chmod 755 "$out/bin/cclsh"

            runHook postInstall
          '';

          meta = {
            description = "System shell running inside Common Lisp (SBCL source launcher)";
            homepage = "https://github.com/lambda-symbolics/cclsh";
            license = lib.licenses.isc;
            mainProgram = "cclsh";
            platforms = darwinSystems;
          };
        };

      sbclLaunchers = lib.genAttrs darwinSystems sbclLauncherFor;

      releaseArtifact = pkgs.runCommand
        "cclsh-${version}-linux-x86_64-release"
        {
          nativeBuildInputs = [
            pkgs.coreutils
            pkgs.gnutar
            pkgs.xz
          ];
        }
        ''
          root="$TMPDIR/cclsh-${version}-linux-x86_64"
          install -d -m 755 "$root/bin" "$root/lib" "$root/libexec" \
            "$root/licenses"

          install -m 755 ${./release/cclsh} "$root/bin/cclsh"
          install -m 755 ${./release/cclsh-fast} "$root/bin/cclsh-fast"
          install -m 644 ${./release/README.txt} "$root/README.txt"
          install -m 644 ${./LICENSE} "$root/licenses/cclsh-isc.txt"
          install -m 644 ${./patches/LICENSE} "$root/licenses/ccl-apache-2.0.txt"
          tar -xOf ${pkgs.glibc.src} --wildcards --no-anchored COPYING.LIB \
            >"$root/licenses/glibc-lgpl-2.1.txt"

          install -m 755 ${portableCclsh}/bin/cclsh "$root/libexec/cclsh-kernel"
          install -m 755 ${portableCclsh}/bin/cclsh-fast \
            "$root/libexec/cclsh-fast-kernel"
          install -m 644 ${portableCclsh}/bin/cclsh.image "$root/lib/cclsh.image"
          ln "$root/lib/cclsh.image" "$root/lib/cclsh-loader.image"
          install -m 755 ${pkgs.stdenv.cc.bintools.dynamicLinker} \
            "$root/lib/cclsh-loader"

          for library in \
            libc.so.6 libdl.so.2 libm.so.6 libpthread.so.0 librt.so.1 \
            libutil.so.1
          do
            cp -L ${pkgs.glibc}/lib/"$library" "$root/lib/$library"
          done

          install -m 755 ${./release/cclsh} "$root/lib/cclsh"

          mkdir -p "$out"
          tar --create --xz --file="$out/cclsh-${version}-linux-x86_64.tar.xz" \
            --directory="$TMPDIR" \
            --sort=name \
            --mtime='@1' \
            --owner=0 \
            --group=0 \
            --numeric-owner \
            "cclsh-${version}-linux-x86_64"
        '';
    in
    {
      packages = {
        ${system} = {
          default = cclsh;
          cclsh = cclsh;
          patched-ccl = patchedCcl;
          release-artifact = releaseArtifact;
        };
      }
      // lib.mapAttrs (_: launcher: {
        default = launcher;
        cclsh-sbcl = launcher;
      }) sbclLaunchers;

      apps = {
        ${system}.default = {
          type = "app";
          program = "${lib.getExe cclsh}";
        };
      }
      // lib.mapAttrs (_: launcher: {
        default = {
          type = "app";
          program = "${lib.getExe launcher}";
        };
      }) sbclLaunchers;

      checks.${system} = {
        ccl-patch-provenance = cclPatchProvenance;
        installed = pkgs.runCommand "cclsh-installed-check" { } ''
          export HOME="$TMPDIR/home"
          export XDG_CACHE_HOME="$TMPDIR/cache"
          export XDG_CONFIG_HOME="$TMPDIR/config"
          export XDG_DATA_HOME="$TMPDIR/data"
          export XDG_RUNTIME_DIR="$TMPDIR/runtime"
          mkdir -p "$HOME" "$XDG_RUNTIME_DIR"
          chmod 700 "$XDG_RUNTIME_DIR"

          ${lib.getExe cclsh} --version >version
          grep -F "cclsh ${version}" version
          grep -F "clinedi ${clinediRev}" version
          grep -F "cl-colorist ${clColoristRev}" version
          ${lib.getExe cclsh} -c 'exit 0'
          ${cclsh}/bin/cclsh-fast --version >fast-version
          cmp version fast-version
          ${cclsh}/bin/cclsh-fast daemon start
          ${cclsh}/bin/cclsh-fast daemon status | grep -F 'ready=1 active=0'
          ${cclsh}/bin/cclsh-fast daemon stop
          ${lib.getExe cclsh} -c \
            '(progn (unless (and (probe-file (merge-pathnames "setup.lisp" ql-setup:*quicklisp-home*)) (ql-dist:find-dist "quicklisp") (uiop:subpathp asdf:*user-cache* (uiop:ensure-directory-pathname (pathname (cclsh:getenv "XDG_CACHE_HOME")))) (member #P"${cclsh}/share/cclsh/" ql::*local-project-directories* :test (function equal))) (error "packaged Quicklisp is not writable and initialized")) (values))'
          test -f "$XDG_DATA_HOME/cclsh/quicklisp/setup.lisp"

          cp -R "$XDG_DATA_HOME/cclsh/quicklisp" "$HOME/quicklisp"
          mkdir -p "$HOME/quicklisp/local-init" "$TMPDIR/personal-projects"
          printf '%s\n' \
            '(in-package #:quicklisp-client)' \
            "(pushnew #P\"$TMPDIR/personal-projects/\" *local-project-directories* :test #'equal)" \
            >"$HOME/quicklisp/local-init/cclsh-check.lisp"

          ${lib.getExe cclsh} -c \
            "(when (member #P\"$TMPDIR/personal-projects/\" ql::*local-project-directories* :test (function equal)) (error \"plain command loaded Quicklisp local-init\"))"
          ${lib.getExe cclsh} -lc \
            "(unless (member #P\"$TMPDIR/personal-projects/\" ql::*local-project-directories* :test (function equal)) (error \"configured command skipped Quicklisp local-init\"))"

          export CCLSH_QUICKLISP_HOME="$TMPDIR/incomplete"
          mkdir -p "$CCLSH_QUICKLISP_HOME"
          ${lib.getExe cclsh} -c \
            '(when (quicklisp-setup) (error "incomplete Quicklisp override was accepted"))' \
            2>incomplete-error
          grep -F "exists without setup.lisp" incomplete-error
          test ! -e "$CCLSH_QUICKLISP_HOME/setup.lisp"

          export CCLSH_QUICKLISP_HOME=/dev/null/quicklisp
          ${lib.getExe cclsh} -c \
            '(when (quicklisp-setup) (error "unwritable Quicklisp override was accepted"))' \
            2>unwritable-error
          grep -F "packaged Quicklisp unavailable" unwritable-error

          set +e
          argument_output=$(${lib.getExe cclsh} -c --no-avx 2>&1)
          argument_status=$?
          set -e
          test "$argument_status" -eq 127
          printf '%s\n' "$argument_output" | grep -F -- --no-avx

          touch "$out"
        '';
      };

      devShells.${system}.default = pkgs.mkShell {
        packages = [
          patchedCcl
          pkgs.git
          pkgs.gnumake
          pkgs.util-linux
        ];
      };

      formatter.${system} = pkgs.nixfmt;
    };
}
