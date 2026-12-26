# This file defines overlays
{
  outputs,
  inputs,
  ...
}: let
  addPatches = pkg: patches:
    pkg.overrideAttrs (oldAttrs: {
      patches = (oldAttrs.patches or []) ++ patches;
    });
in {
  # Add custom packages from the 'pkgs' directory
  additions = final: _prev: import ../pkgs {pkgs = final;};

  # Radio astronomical simulation tools
  oskar = inputs.oskar.overlays.default;
  ska-ost-array-config = inputs.ska-ost-array-config.overlays.default;

  # Declarative Rust toolchains (provides pkgs.fenix)
  rust = inputs.fenix.overlays.default;

  # Change package versions, add patches, set compilation flags, etc.
  # https://nixos.wiki/wiki/Overlays
  modifications = final: prev: {
    # example = addPatches prev.example [./example.diff];
    glances = prev.glances.overrideAttrs (
      {
        # The v5.0.0.1 release still declares version 5.0.0 in its metadata.
        dontCheckPythonMetadata = true;
      }
      // final.lib.optionalAttrs final.stdenv.hostPlatform.isAarch64 {
        doCheck = false;
        doInstallCheck = false;
        nativeCheckInputs = [];
        checkInputs = [];
      }
    );

    # pname differs from the project name in its metadata.
    proton-vpn = prev.proton-vpn.overrideAttrs {dontCheckPythonMetadata = true;};

    # gnustep-base fails to configure on unstable (no -fconstant-string-class).
    xarchiver = prev.xarchiver.override {inherit (final.stable) unar;};

    # update/extract/cluster-only/label re-exec `sys.executable -m graphify` to pin
    # PYTHONHASHSEED; the bare interpreter lacks the wrapper's site-packages, so
    # pre-setting the seed skips the re-exec.
    graphify = prev.graphify.overridePythonAttrs (oldAttrs: {
      makeWrapperArgs = (oldAttrs.makeWrapperArgs or []) ++ ["--set-default" "PYTHONHASHSEED" "0"];
    });

    # Python package fixes (applied to every interpreter's package set).
    pythonPackagesExtensions =
      (prev.pythonPackagesExtensions or [])
      ++ [
        (pyFinal: pyPrev: {
          # Marked broken upstream (pins isort<9; tests import a removed
          # inline_snapshot module), yet tree-sitter-config needs it at build
          # time to generate its bindings, which graphify pulls in.
          datamodel-code-generator = pyPrev.datamodel-code-generator.overridePythonAttrs (oldAttrs: {
            pythonRelaxDeps = (oldAttrs.pythonRelaxDeps or []) ++ ["isort"];
            doCheck = false;
            meta = oldAttrs.meta // {broken = false;};
          });
          # Upstream caps scikit-build-core <1.1 only for free-threaded CI builds.
          ducc0 = pyPrev.ducc0.overridePythonAttrs (oldAttrs: {
            postPatch =
              (oldAttrs.postPatch or "")
              + ''
                substituteInPlace pyproject.toml --replace-fail '"scikit-build-core>=1.0,<1.1"' '"scikit-build-core>=1.0"'
              '';
          });
          # Functional test regression_4680 emits the wrong messages on 3.13.
          pylint =
            if pyPrev.pythonOlder "3.14"
            then
              pyPrev.pylint.overridePythonAttrs (oldAttrs: {
                disabledTests = (oldAttrs.disabledTests or []) ++ ["regression_4680"];
              })
            else pyPrev.pylint;
          # 0.4.2 clashes with pytest-astropy's -R option on pytest >= 9.2.
          pytest-remotedata = pyPrev.pytest-remotedata.overridePythonAttrs {
            version = "0.4.3";
            src = pyFinal.fetchPypi {
              pname = "pytest_remotedata";
              version = "0.4.3";
              hash = "sha256-KXFPu+rWyeUD9WHeCGbFjcedFaXLFUgLsrlTYmMlAuQ=";
            };
            build-system = with pyFinal; [hatchling hatch-vcs];
            dependencies = [pyFinal.packaging];
          };
        })
      ];
  };

  # Alias inputs.nixpkgs-stable to pkgs.stable,
  # set system and allow unfree
  stable-packages = final: _prev: {
    stable = import inputs.nixpkgs-stable {
      system = final.stdenv.hostPlatform.system;
      config.allowUnfree = true;
    };
  };

  # For every flake input, create pkgs.inputs.${flake} alias from
  # 'inputs.${flake}.packages.${pkgs.system}' or
  # 'inputs.${flake}.legacyPackages.${pkgs.system}'
  flake-inputs = final: _: {
    inputs =
      builtins.mapAttrs (
        _: flake: let
          legacyPackages = (flake.legacyPackages or {}).${final.stdenv.hostPlatform.system} or {};
          packages = (flake.packages or {}).${final.stdenv.hostPlatform.system} or {};
        in
          if legacyPackages != {}
          then legacyPackages
          else packages
      )
      inputs;
  };
}
