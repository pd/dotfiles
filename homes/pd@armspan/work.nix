{ pkgs, ... }:
{
  programs.bun = {
    enable = true;
    settings = {
      telemetry = false;
    };
  };

  home.packages = with pkgs; [
    ansible
    mermaid-cli
    nodejs_24
    pandoc
    sshpass
    tart

    pd.sonarqube-cli

    (python3.withPackages (pp: [
      pp.avro
      pp.boto3
      pp.duckdb
      pp.jinja2
      pp.pandas
      pp.pyarrow
    ]))

    (texliveBasic.withPackages (
      ps: with ps; [
        bookmark
        booktabs
        etoolbox
        fancyhdr
        fancyvrb
        float
        hyperref
        lastpage
        listings
        mdwtools
        microtype
        needspace
        newunicodechar
        parskip
        placeins
        sectsty
        titlesec
        tocloft
        unicode-math
        upquote
        xcolor
        xetex
        xurl
      ]
    ))
  ];

  ssh.knownHosts.aberdeen = {
    hostNames = [
      "aberdeen"
      "aberdeen.taild4866.ts.net"
    ];
    publicKey = "ssh-rsa AAAAB3NzaC1yc2EAAAADAQABAAABgQDNN/iKxEJ+sckq7KBj2pbCd+4Ps2a++iY1HLNx0a/BDNEjsigTghW2FkBOE03/hCmWTjy9VcuN/2Sy2yad8skdV62p8/SphiRk6fkyQIdj5v0Y0DvbuwfRfqNIJYPsbMh6RyQwj0V+xD4n8SjaMHEC4CO+gTdxeu0Kva3GVj2K0XCnHARAsHLB7M/KbNTyvF8gdkQlApSzpZgQeAAxGCnGZfyjNkwgZu8e7IAFCv9R5qqzgav62NRfCyMB5KlFyLtPU957gobVS4WQr27BjSBys1QlOPCKDHBmT3DCAEfdj5IUr+eygwJrUCbC2nRBVie4MUL58Q23G3B8AzAgNJla/1PT1w6Qfi0Fqy4zWeKhFdNEswXGrK4+HqmrhhP6GpjWjiPhYWslzLpzJ2cfFfa1R7XDeDoQ+CBbrX2eN6Lh4s0bFrBB5ap9iU2RS0THF3fJ7lFoOwH+n1JEaIfnhQwfGsqaOg83xQ87kgfXckSzuyVsXcc8Vp/8NVyA5rP9Dgc=";
  };
}
