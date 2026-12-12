{ inputs, ... }:
{
  # Check tiers (perSystem.tests and perSystem.heavy), checks.eval and the
  # CI matrix, ciMatrix.<system> and ciMatrixHeavy.<system>, which CI and
  # `ncf ci` build from.
  imports = [ inputs.common.flakeModules.ci-matrix ];
}
