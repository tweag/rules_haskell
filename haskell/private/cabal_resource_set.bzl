"""Local resources of the cabal Setup build actions."""

def cabal_resource_set(_os, _inputs_size):
    """Returns the local resources of one cabal Setup build.

    Without a resource set Bazel counts each build as 250 MB, while the GHC
    run of one package peaks at 450 to 830 MB, so `--local_resources` could
    not keep concurrent builds within the available memory.

    Args:
      _os: The execution platform's OS name, unused.
      _inputs_size: The number of action inputs, unused.

    Returns:
      A dict of the CPUs and the memory in MB to reserve.
    """
    return {"cpu": 1, "memory": 1024}
