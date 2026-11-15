project(
    'fortcuh2',
    'fortran',
    version: '0.0.2',
    default_options: ['warning_level=3', 'debug=true', 'buildtype=debug'],
)

# Add compiler options
_fargs = []  # Extra arguments
_deps = []  # Dependencies
_linkto = []  # All the sub-libraries
_incdirs = []  # All the includes

# Platform detection
fc = meson.get_compiler('fortran')
host_system = host_machine.system()
is_windows = host_system == 'windows'
is_mingw = is_windows and fc.get_id() == 'gcc'

# The consumer of this dependency is a C++ executable: when the
# library is built static, the C++ linker driver needs the Fortran
# runtime spelled out (a shared libfortcuh2 carries the dependency in
# its own DT_NEEDED, which is why only --default-library=static
# surfaces the missing _gfortran_* symbols).
if fc.get_id() == 'gcc'
    _deps += fc.find_library('gfortran', required: true)
endif

# Conditional arguments
_fargs += fc.get_supported_arguments(
    [
        '-Wno-return-type',
        '-Wno-unused-variable',
        '-fimplicit-none',
    ],
)


# --------------------- Project
cuh2 = library(
    'fortcuh2',
    'eam_dat.f90',
    'eamroutines.f90',
    'eam_isoc.f90',
    dependencies: _deps,
    fortran_args: _fargs,
    install: true,
)
_linkto += cuh2

fortcuh2_dep = declare_dependency(
    include_directories: _incdirs,
    link_with: _linkto,
    dependencies: _deps,
)

if (not meson.is_subproject())

    add_languages('cpp', required: true)

    cuh2exec = executable(
        'tmp_run',
        'main.f90',
        dependencies: fortcuh2_dep,
        fortran_args: _fargs,
    )

    cxx_link = executable(
        'fortcuh2_cxx_link',
        'tests/cxx_link.cpp',
        dependencies: fortcuh2_dep,
        link_language: 'cpp',
    )
    test('cxx_static_link', cxx_link)

endif
