import os
import sys
import sysconfig
from importlib.metadata import distribution
from subprocess import check_output

import my_library

# PEP 517 also prepares WHEEL before building the editable wheel.
tag = f"cp{sys.version_info.major}{sys.version_info.minor}"
flags = sysconfig.get_config_var("ABIFLAGS") or ("d" if sysconfig.get_config_var("Py_DEBUG") else "")
assert f"Tag: {tag}-{tag}{flags}-" in distribution("mixed-targets").read_text("WHEEL")
assert my_library.answer == 42
assert check_output(["fast"], text=True).strip() == "native"

# The embedding binary must be able to load the interpreter's shared library.
if sys.platform == "win32":
    os.environ["PATH"] += os.pathsep + sys.base_prefix
else:
    variable = "DYLD_LIBRARY_PATH" if sys.platform == "darwin" else "LD_LIBRARY_PATH"
    paths = [sysconfig.get_config_var("LIBDIR"), os.environ.get(variable)]
    os.environ[variable] = os.pathsep.join(filter(None, paths))
assert check_output(["runner"], text=True).strip() == sys.version

print("SUCCESS")
