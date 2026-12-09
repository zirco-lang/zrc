{ fenix, system }:
{
  minimal = fenix.packages.${system}.minimal.toolchain;
  complete = fenix.packages.${system}.complete.toolchain;
}
