project(
    'libpitlakq',
    'c', 'fortran',
    meson_version: '>=1.4',
    default_options: ['buildtype=release'],
)

py = import('python').find_installation(pure: false)
fc = meson.get_compiler('fortran')
numpy_dep = dependency('numpy')

# `constituents_kin_on.f90` is missing on purpose. It defines the same subroutine
# as `constituents.f90`.
sources = files(
    'src/w2/kinetics.f90',
    'src/w2/heat_exchange.f90',
    'src/w2/hydrodynamics.f90',
    'src/w2/close_files.f90',
    'src/w2/deallocate_pointers.f90',
    'src/w2/update_kb.f90',
    'src/w2/read_input.f90',
    'src/w2/set_pointers.f90',
    'src/w2/constituents.f90',
    'src/w2/time_varying_data.f90',
    'src/w2/allocateMain.f90',
    'src/w2/cleanup.f90',
    'src/w2/co2sat.f90',
    'src/w2/deallocate_main.f90',
    'src/w2/density.f90',
    'src/w2/initVariables.f90',
    'src/w2/miscCalculations.f90',
    'src/w2/selective_withdrawal.f90',
    'src/w2/setallzero.f90',
    'src/w2/shared_data.f90',
    'src/w2/shared_data_kinetics.f90',
    'src/w2/times.f90',
)

fortran_args = []
if fc.get_id() == 'gcc'
    # Without `-ffp-contract=off`, ARM rounds differently than x86-64, which changes
    # single water temperatures by up to 0.8 degrees.
    fortran_args += ['-fallow-argument-mismatch', '-ffp-contract=off']
elif fc.get_id() == 'llvm-flang'
    fortran_args += ['-ffp-contract=off']
elif fc.get_id() == 'intel-llvm-cl'
    # By default, ifx reorders calculations, which changes the results much more
    # than a different platform does. Switching off FMA has no effect.
    fortran_args += ['/fp:precise']
elif fc.get_id() == 'intel-llvm'
    fortran_args += ['-fp-model=precise']
endif

# On Windows, ifx exports upper-case names without an underscore.
c_args = []
if fc.get_id() == 'intel-llvm-cl'
    c_args += ['-DNO_APPEND_FORTRAN', '-DUPPERCASE_FORTRAN']
endif

# The linker of the C compiler does not find the runtime library of flang.
link_args = {}
if fc.get_id() == 'llvm-flang'
    link_args += {'link_language': 'fortran'}
endif

f2py_include = run_command(
    py, '-c', 'import numpy.f2py; print(numpy.f2py.get_include())',
    check: true,
).stdout().strip()

wrappers = custom_target(
    input: sources,
    output: [
        'w2_fortranmodule.c',
        'w2_fortran-f2pywrappers.f',
        'w2_fortran-f2pywrappers2.f90',
    ],
    command: [
        py, '-m', 'numpy.f2py', '@INPUT@',
        '-m', 'w2_fortran', '--lower', '--build-dir', '@OUTDIR@',
    ],
)

py.extension_module(
    'w2_fortran',
    sources, wrappers, f2py_include / 'fortranobject.c',
    # Meson refuses `include_directories` for a path in the source tree, where Pixi
    # keeps its environments.
    c_args: c_args + ['-I' + f2py_include],
    dependencies: numpy_dep,
    fortran_args: fortran_args,
    install: true,
    subdir: 'libpitlakq',
    kwargs: link_args,
)

py.install_sources('src/libpitlakq/__init__.py', subdir: 'libpitlakq')
