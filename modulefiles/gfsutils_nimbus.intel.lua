help([[
Build environment for GFS utilities on Nimbus with Intel oneAPI (ifx) compilers
]])

-- Module paths and versions default to the Nimbus Spack stack.
prepend_path("MODULEPATH", os.getenv("intel_modulepath") or "/opt/intel/oneapi/modulefiles")
prepend_path("MODULEPATH", os.getenv("stack_core_path") or "/lfs-c1b/work/alexander_richert/stack/spack-stack/envs/nco-sci-oneapi-2026.1.0/modules_flat/Core")

local tcm_ver=os.getenv("tcm_ver") or "1.5"
local stack_intel_ver=os.getenv("stack_intel_ver") or "2026.1.1"
local stack_intel_mpi_ver=os.getenv("stack_intel_mpi_ver") or "2021.18"
local cmake_ver=os.getenv("cmake_ver") or "3.31.11"

local jasper_ver=os.getenv("jasper_ver") or "4.2.8"
local zlib_ver=os.getenv("zlib_ver") or "1.3.2"
local libpng_ver=os.getenv("libpng_ver") or "1.6.55"
local hdf5_ver=os.getenv("hdf5_ver") or "1.14.5"
local pnetcdf_ver=os.getenv("pnetcdf_ver") or "1.12.3"
local netcdf_c_ver=os.getenv("netcdf_c_ver") or "4.9.2"
local netcdf_fortran_ver=os.getenv("netcdf_fortran_ver") or "4.6.1"

local bufr_ver=os.getenv("bufr_ver") or "12.3.0"
local bacio_ver=os.getenv("bacio_ver") or "2.4.1"
local w3emc_ver=os.getenv("w3emc_ver") or "2.13.0"
local ip_ver=os.getenv("ip_ver") or "5.4.0"
local sigio_ver=os.getenv("sigio_ver") or "2.3.3"
local sfcio_ver=os.getenv("sfcio_ver") or "1.4.2"
local nemsio_ver=os.getenv("nemsio_ver") or "2.5.5"
local wrf_io_ver=os.getenv("wrf_io_ver") or "1.3.0"
local g2_ver=os.getenv("g2_ver") or "3.5.1"
local landsfcutil_ver=os.getenv("landsfcutil_ver") or "2.4.2"
local wgrib2_ver=os.getenv("wgrib2_ver") or "3.8.0"
local ncio_ver=os.getenv("ncio_ver") or "1.1.2"

local stack_python_ver=os.getenv("stack_python_ver") or "3.11.15"
local python_venv_ver=os.getenv("python_venv_ver") or "1.0"
local py_setuptools_ver=os.getenv("py_setuptools_ver") or "73.0.1"
local py_numpy_ver=os.getenv("py_numpy_ver") or "1.26.4"
local openblas_ver=os.getenv("openblas_ver") or "0.3.33"

load("tbb")
load("compiler-rt")
load("umf")
load(pathJoin("tcm", tcm_ver))
load(pathJoin("compiler", stack_intel_ver))
load(pathJoin("mpi", stack_intel_mpi_ver))
load(pathJoin("cmake", cmake_ver))

load(pathJoin("python", stack_python_ver))
load(pathJoin("python-venv", python_venv_ver))
load(pathJoin("py-setuptools", py_setuptools_ver))
load(pathJoin("py-numpy", py_numpy_ver))
load(pathJoin("openblas", openblas_ver))

load(pathJoin("jasper", jasper_ver))
load(pathJoin("zlib", zlib_ver))
load(pathJoin("libpng", libpng_ver))

load(pathJoin("hdf5", hdf5_ver))
load(pathJoin("parallel-netcdf", pnetcdf_ver))
load(pathJoin("netcdf-c", netcdf_c_ver))
load(pathJoin("netcdf-fortran", netcdf_fortran_ver))

load(pathJoin("bufr", bufr_ver))
load(pathJoin("bacio", bacio_ver))
load(pathJoin("w3emc", w3emc_ver))
load(pathJoin("ip", ip_ver))
load(pathJoin("sigio", sigio_ver))
load(pathJoin("sfcio", sfcio_ver))
load(pathJoin("nemsio", nemsio_ver))
load(pathJoin("wrf-io", wrf_io_ver))
load(pathJoin("g2", g2_ver))
load(pathJoin("landsfcutil", landsfcutil_ver))
load(pathJoin("wgrib2", wgrib2_ver))
load(pathJoin("ncio", ncio_ver))

setenv("CC", "mpiicx")
setenv("CXX", "mpiicpx")
setenv("FC", "mpiifx")

whatis("Description: GFS utilities environment on Nimbus with Intel Compilers")
