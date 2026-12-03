{
  age-plugin-yubikey,
  fetchFromGitHub,
  rustPlatform,
}:
age-plugin-yubikey.overrideAttrs (
  finalAttrs: _: {
    version = "0.6.0";
    src = fetchFromGitHub {
      owner = "str4d";
      repo = "age-plugin-yubikey";
      tag = "v${finalAttrs.version}";
      hash = "sha256-BLiwOLXYR8cXV0RwB/mgGeYubAi3vwvvkHpnZz2FayY=";
    };
    cargoDeps = rustPlatform.fetchCargoVendor {
      inherit (finalAttrs) pname version src;
      hash = "sha256-vtamtRysiB22GA40gaeScQiElH9+VZcSa97CjTodhHA=";
    };
  }
)
