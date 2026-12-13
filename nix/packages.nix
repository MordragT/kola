{
  perSystem =
    {
      pkgs,
      inputs',
      ...
    }:
    {
      packages =
        let
          toolchain =
            with inputs'.fenix.packages;
            combine [
              latest.toolchain
              targets.wasm32-unknown-unknown.latest.rust-std
              targets.wasm32-wasip1.latest.rust-std
              targets.wasm32-wasip2.latest.rust-std
            ];

          platform = pkgs.makeRustPlatform {
            # Use nightly rustc and cargo provided by fenix for building
            cargo = toolchain;
            rustc = toolchain;
          };

          cargoLock = {
            lockFile = ../Cargo.lock;
            outputHashes."bumpalo-3.21.0" = "sha256-98sZf1SWgiIp+nuzTM3bTKTcmLeIMI4Gd7TYuLR6vpM=";
          };

          kola = platform.buildRustPackage {
            pname = "kola";
            version = "0.1.0";
            src = ../.;

            inherit cargoLock;
          };
        in
        {
          inherit kola toolchain;

          default = kola;

          kola-ls = platform.buildRustPackage {
            pname = "kola-ls";
            version = "0.1.0";
            src = ../.;

            inherit cargoLock;

            cargoBuildFlags = [
              "-p"
              "kola-ls"
            ];
          };
        };
    };
}
