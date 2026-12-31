-* code for canned examples
dir = applicationDirectory() | "venv"
setupVirtualEnvironment dir

loadPackage("Python", Configuration => {
	"executable" => applicationDirectory() | "venv/bin/python3"})
pipInstall "matplotlib"
import "matplotlib"
*-

doc ///
  Key
     setupVirtualEnvironment
    (setupVirtualEnvironment, String)
  Headline
    set up a virtual environment
  Usage
    setupVirtualEnvironment dir
  Inputs
    dir:String
  Description
    Text
      This sets up a Python virtual environment.  It is equivalent to calling
      @CODE "python3 -m venv dir"@ on the command line.
    CannedExample
      i1 : dir = applicationDirectory() | "venv"

      o1 = /home/m2user/.Macaulay2/venv

      i2 : setupVirtualEnvironment dir
  Caveat
    To use the virtual environment, you must restart Macaulay2 and
    then load the Python package with the "executable" configuration
    option set to point to the Python executable in @VAR "dir"@.
  SeeAlso
    pipInstall
    "Python tutorial: creating a virtual environment and installing NumPy"
///

doc ///
  Key
     pipInstall
    (pipInstall, String)
  Headline
    install a Python package
  Usage
    pipInstall pkg
  Inputs
    pkg:String
  Description
    Text
      This method installs a Python package.  It is equivalent to calling
      @CODE "pip install pkg"@ on the command line.

      You likely want to create a virtual environment first.  See
      @TO setupVirtualEnvironment@.

      Let's suppose that one exists in
      @M2CODE "applicationDirectory() | \"venv\""@.
    CannedExample
      i1 : loadPackage("Python", Configuration => {
                "executable" => applicationDirectory() | "venv/bin/python3"})

      o1 = Python

      o1 : Package

      i2 : pipInstall "matplotlib"
      Collecting matplotlib
        Downloading matplotlib-3.11.2-cp312-cp312-manylinux2014_x86_64.manylinux_2_17_x86_64.whl.metadata (80 kB)
           ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━ 80.3/80.3 kB 6.4 MB/s eta 0:00:00
      Collecting contourpy>=1.0.1 (from matplotlib)
        Downloading contourpy-1.4.0-cp312-cp312-manylinux_2_27_x86_64.manylinux_2_28_x86_64.whl.metadata (3.8 kB)
      Collecting cycler>=0.10 (from matplotlib)
        Downloading cycler-0.12.1-py3-none-any.whl.metadata (3.8 kB)
      Collecting fonttools>=4.28.2 (from matplotlib)
        Downloading fonttools-4.69.1-cp312-cp312-manylinux2014_x86_64.manylinux_2_17_x86_64.whl.metadata (147 kB)
           ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━ 147.7/147.7 kB 12.3 MB/s eta 0:00:00
      Collecting kiwisolver>=1.3.1 (from matplotlib)
        Downloading kiwisolver-1.5.1-cp312-cp312-manylinux2014_x86_64.manylinux_2_17_x86_64.whl.metadata (5.2 kB)
      Collecting numpy>=1.25 (from matplotlib)
        Downloading numpy-2.6.0-cp312-cp312-manylinux_2_27_x86_64.manylinux_2_28_x86_64.whl.metadata (6.8 kB)
      Collecting packaging>=20.0 (from matplotlib)
        Downloading packaging-26.4-py3-none-any.whl.metadata (3.5 kB)
      Collecting pillow>=9 (from matplotlib)
        Downloading pillow-13.0.0-cp312-cp312-manylinux_2_27_x86_64.manylinux_2_28_x86_64.whl.metadata (9.1 kB)
      Collecting pyparsing>=3 (from matplotlib)
        Downloading pyparsing-3.3.4-py3-none-any.whl.metadata (5.8 kB)
      Collecting python-dateutil>=2.7 (from matplotlib)
        Downloading python_dateutil-4.0.0-py3-none-any.whl.metadata (7.3 kB)
      Collecting tzdata (from python-dateutil>=2.7->matplotlib)
        Downloading tzdata-2026.6-py2.py3-none-any.whl.metadata (1.4 kB)
      Downloading matplotlib-3.11.2-cp312-cp312-manylinux2014_x86_64.manylinux_2_17_x86_64.whl (9.9 MB)
         ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━ 9.9/9.9 MB 11.7 MB/s eta 0:00:00
      Downloading contourpy-1.4.0-cp312-cp312-manylinux_2_27_x86_64.manylinux_2_28_x86_64.whl (383 kB)
         ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━ 383.2/383.2 kB 12.5 MB/s eta 0:00:00
      Downloading cycler-0.12.1-py3-none-any.whl (8.3 kB)
      Downloading fonttools-4.69.1-cp312-cp312-manylinux2014_x86_64.manylinux_2_17_x86_64.whl (6.7 MB)
         ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━ 6.7/6.7 MB 11.7 MB/s eta 0:00:00
      Downloading kiwisolver-1.5.1-cp312-cp312-manylinux2014_x86_64.manylinux_2_17_x86_64.whl (1.5 MB)
         ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━ 1.5/1.5 MB 11.8 MB/s eta 0:00:00
      Downloading numpy-2.6.0-cp312-cp312-manylinux_2_27_x86_64.manylinux_2_28_x86_64.whl (16.4 MB)
         ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━ 16.4/16.4 MB 11.7 MB/s eta 0:00:00
      Downloading packaging-26.4-py3-none-any.whl (140 kB)
         ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━ 140.0/140.0 kB 13.6 MB/s eta 0:00:00
      Downloading pillow-13.0.0-cp312-cp312-manylinux_2_27_x86_64.manylinux_2_28_x86_64.whl (7.1 MB)
         ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━ 7.1/7.1 MB 11.7 MB/s eta 0:00:00
      Downloading pyparsing-3.3.4-py3-none-any.whl (124 kB)
         ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━ 124.8/124.8 kB 13.4 MB/s eta 0:00:00
      Downloading python_dateutil-4.0.0-py3-none-any.whl (92 kB)
         ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━ 92.9/92.9 kB 13.9 MB/s eta 0:00:00
      Downloading tzdata-2026.6-py2.py3-none-any.whl (348 kB)
         ━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━━ 348.2/348.2 kB 12.2 MB/s eta 0:00:00
      Installing collected packages: tzdata, pyparsing, pillow, packaging, numpy, kiwisolver, fonttools, cycler, python-dateutil, contourpy, matplotlib
      Successfully installed contourpy-1.4.0 cycler-0.12.1 fonttools-4.69.1 kiwisolver-1.5.1 matplotlib-3.11.2 numpy-2.6.0 packaging-26.4 pillow-13.0.0 pyparsing-3.3.4 python-dateutil-4.0.0 tzdata-2026.6

      i3 : import "matplotlib"

      o3 = <module 'matplotlib' from '/home/m2user/.Macaulay2/venv/lib/python3.12/site-packages/matplotlib/__init__.py'>

      o3 : PythonObject of class module
  SeeAlso
    setupVirtualEnvironment
    import
    "Python tutorial: creating a virtual environment and installing NumPy"
///
