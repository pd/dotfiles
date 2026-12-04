{
  age,
  fetchFromGitHub,
  makeWrapper,
  symlinkJoin,
}:
let
  unwrapped = age.overrideAttrs (
    finalAttrs: _: {
      version = "1.4.0";
      src = fetchFromGitHub {
        owner = "FiloSottile";
        repo = "age";
        tag = "v${finalAttrs.version}";
        hash = "sha256-nigbTdhVWlG9Hc6zuMg2Fdxub3AxMul9YIlV1yGhKtA=";
      };
      vendorHash = "sha256-cNh9U7OjoxewskX/+Ezln+U7p44g2h+Zx1dVKAaK6Ww=";
    }
  );
in
symlinkJoin {
  pname = "age";
  inherit (unwrapped) version meta;
  paths = [ unwrapped ];
  nativeBuildInputs = [ makeWrapper ];
  postBuild = ''
    wrapProgram $out/bin/age --set-default AGE_PQC_REQUIRED YES
  '';
}
