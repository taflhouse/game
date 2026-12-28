{

  inputs = {
    miso.url = "github:dmjio/miso";
    # The project's own mirror of gitlab.haskell.org, which turns away the
    # deploy's downloads with a check for bots.
    miso.inputs.ghc-wasm-meta.url = "github:haskell-wasm/ghc-wasm-meta";
  };

  outputs = inputs:
    inputs.miso.inputs.flake-utils.lib.eachDefaultSystem (system: {
      devShells = {
        default = inputs.miso.outputs.devShells.${system}.default;
        wasm = inputs.miso.outputs.devShells.${system}.wasm;
      };
    });
}
