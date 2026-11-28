{
  pkgs,
  hledger-ukcgt,
  eriData,
}:
let
  mkIntegrationCheck =
    {
      name,
      script,
      dataDir,
      extraInputs ? [ ],
      extraEnv ? "",
    }:
    pkgs.runCommand name
      (
        {
          nativeBuildInputs = [
            hledger-ukcgt
            pkgs.cgtcalc
            pkgs.cgt-calc
          ]
          ++ extraInputs;
          LANG = "en_US.UTF-8";
        }
        // pkgs.lib.optionalAttrs pkgs.stdenv.isLinux {
          LOCALE_ARCHIVE = "${pkgs.glibcLocales}/lib/locale/locale-archive";
        }
      )
      ''
        ${extraEnv}
        bash ${../test/integration}/${script} \
          ${dataDir} \
          hledger-ukcgt
        touch $out
      '';
in
{
  # HMRC worked examples + spin-offs + ERI
  integration-hmrc = mkIntegrationCheck {
    name = "integration-hmrc";
    script = "run-all.sh";
    dataDir = ../test/fixtures;
    extraEnv = ''export CGT_CALC_ERI_DIR="${eriData}"'';
  };

  # Morgan Stanley StockPlan Connect (MSSB) CSVs + rules
  integration-mssb = mkIntegrationCheck {
    name = "integration-mssb";
    script = "run-mssb.sh";
    dataDir = ../examples/mssb;
    extraInputs = [
      pkgs.hledger
      pkgs.python3
    ];
  };

  # Freetrade GBP GIA CSV + rules (direct cgt-calc vs hledger RAW vs native)
  integration-freetrade = mkIntegrationCheck {
    name = "integration-freetrade";
    script = "run-freetrade.sh";
    dataDir = ../examples/freetrade;
    extraInputs = [ pkgs.hledger ];
  };

  # Trading 212 GBP Invest (GIA) CSV + rules (direct cgt-calc vs hledger RAW vs native)
  integration-trading212 = mkIntegrationCheck {
    name = "integration-trading212";
    script = "run-trading212.sh";
    dataDir = ../examples/trading212;
    extraInputs = [ pkgs.hledger ];
  };

  # Vanguard UK Personal Investor (.Xlsx + vanguard_import.py -> direct cgt-calc vs RAW vs native)
  integration-vanguard = mkIntegrationCheck {
    name = "integration-vanguard";
    script = "run-vanguard.sh";
    dataDir = ../examples/vanguard;
    extraInputs = [
      pkgs.hledger
      pkgs.python3
    ];
  };
}
