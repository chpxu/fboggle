{
  python,
  pkgs,
  ...
}:
{
  packages = [ pkgs.uv ];
  env = [
    # https://wiki.nixos.org/wiki/Python#using_uv
    {
      name = "UV_PYTHON_DOWNLOADS";
      value = "never";
    }
    {
      name = "UV_PYTHON";
      value = python.interpreter;
    }
  ];
}
