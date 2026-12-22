#**************************************************************************
#*                                                                        *
#*                                 OCaml                                  *
#*                                                                        *
#*            Sebastien Hinderer, projet Gallium, INRIA Paris             *
#*                                                                        *
#*   Copyright 2018 Institut National de Recherche en Informatique et     *
#*     en Automatique.                                                    *
#*                                                                        *
#*   All rights reserved.  This file is distributed under the terms of    *
#*   the GNU Lesser General Public License version 2.1, with the          *
#*   special exception on linking described in the file LICENSE.          *
#*                                                                        *
#**************************************************************************

# Process this file with autoconf to produce a configure script.

# Require Autoconf 2.72 for repeatability in CI
AC_PREREQ([2.72])
AC_INIT([OCaml],
        [OCAML__VERSION],
        [caml-list@inria.fr],
        [ocaml],
        [https://ocaml.org/])

AC_MSG_NOTICE([Configuring OCaml version AC_PACKAGE_VERSION])

# It's important for the setting up of defaults and the checking of the
# --with-relative-libdir option to know whether the user specified --libdir.
# Unfortunately, autoconf doesn't provide an easy way to determine this, so we
# simply repeat autoconf's argument parsing for the libdir and mandir options.
# This is done early in the script to ensure that only autoconf and site-config
# scripts have run.
libdir_given=no
mandir_given=no
for ac_arg
do
  case $ac_arg in
    -mandir=* | --mandir=* | --mandi=* | --mand=* | --man=* | --ma=* | --m=* | \
    -mandir | --mandir | --mandi | --mand | --man | --ma | --m)
      mandir_given=yes;;
    -libdir=* | --libdir=* | --libdi=* | --libd=* | \
    -libdir   | --libdir   | --libdi   | --libd)
      libdir_given=yes;;
  esac
done

# Configuration variables

## Command-line arguments passed to configure
CONFIGURE_ARGS="$*"

# Command to build executables
# Ultimately, MKEXE may build an executable using the C compiler or it may use
# a wrapper for a linker (i.e. flexlink). The build system must therefore not
# rely on $CFLAGS because these cannot be processed by flexlink (and are not
# passed)
mkexe_cmd='$(CC)'
mkexe_extra_flags=''
mkexe_via_cc_extra_cmd=''
mkexe_ldflags_prefix=''
mkexe_via_cc_ldflags_prefix=''

# Flags for building executable files with debugging symbols
mkexedebugflag="-g"
common_cflags=""
common_cppflags=""
internal_cflags=""
internal_cppflags=""
bytecode_cflags=""
bytecode_cppflags=""
oc_ldflags=""
oc_dll_ldflags=""
oc_exe_ldflags=""

tsan=false
# TSan flags for each compilation stage
tsan_cppflags="-DWITH_THREAD_SANITIZER"
tsan_cflags="-fsanitize=thread"
tsan_distinguish_volatile_cflags=""
tsan_ldflags="-fsanitize=thread"

# The C# compiler and its flags
CSC=""
CSCFLAGS=""

ostype="Unix"
SO="so"
toolchain="cc"
reserved_header_bits=0
instrumented_runtime=false
instrumented_runtime_libs=""
bootstrapping_flexdll=false
flexdll_dir=
lib_dynlink=false
lib_str=false
lib_systhreads=false
lib_unix=false
optional_libraries=''
optional_bytecode_tools=''
optional_native_tools=''
ocamltest_libunix=None
ocamltest_unix_impl="dummy"
unix_library=""
unix_directory=""
target_libdir_is_relative=false
srcdir_abs=''
srcdir_abs_real=''
build_map_flags=''
runtime_search=''
runtime_search_target=''

# Information about the package

## Source directory
AC_CONFIG_SRCDIR([runtime/interp.c])

## Directory containing auxiliary scripts used during build
AC_CONFIG_AUX_DIR([build-aux])

## Output variables

AC_SUBST([CONFIGURE_ARGS])
AC_SUBST([native_compiler])
AC_SUBST([default_build_target])
AC_SUBST([VERSION], [AC_PACKAGE_VERSION])
AC_SUBST([OCAML_DEVELOPMENT_VERSION], [OCAML__DEVELOPMENT_VERSION])
AC_SUBST([OCAML_RELEASE_EXTRA], [OCAML__RELEASE_EXTRA])
AC_SUBST([OCAML_VERSION_MAJOR], [OCAML__VERSION_MAJOR])
AC_SUBST([OCAML_VERSION_MINOR], [OCAML__VERSION_MINOR])
AC_SUBST([OCAML_VERSION_PATCHLEVEL], [OCAML__VERSION_PATCHLEVEL])
AC_SUBST([OCAML_VERSION_EXTRA], [OCAML__VERSION_EXTRA])
AC_SUBST([OCAML_VERSION_SHORT], [OCAML__VERSION_SHORT])
AC_SUBST([OCAML_RELEASE_NUMBER], [OCAML__RELEASE_NUMBER])
AC_DEFINE([MAGIC_NUMBER_PREFIX], ["][MAGIC_NUMBER__PREFIX]["])
AC_DEFINE([MAGIC_NUMBER_VERSION], ["][MAGIC_NUMBER__VERSION]["])
AC_DEFINE([EXEC_MAGIC_LENGTH], [MAGIC_NUMBER__LENGTH])
AC_SUBST([MAGIC_LENGTH], [MAGIC_NUMBER__LENGTH])
AC_DEFINE([EXEC_FORMAT], ["][EXEC__FORMAT]["])
AC_SUBST([EXEC_MAGIC_NUMBER], [EXEC__MAGIC_NUMBER])
AC_SUBST([CMI_MAGIC_NUMBER], [CMI__MAGIC_NUMBER])
AC_SUBST([CMO_MAGIC_NUMBER], [CMO__MAGIC_NUMBER])
AC_SUBST([CMA_MAGIC_NUMBER], [CMA__MAGIC_NUMBER])
AC_SUBST([CMX_MAGIC_NUMBER])
AC_SUBST([CMXA_MAGIC_NUMBER])
AC_SUBST([AST_IMPL_MAGIC_NUMBER], [AST_IMPL__MAGIC_NUMBER])
AC_SUBST([AST_INTF_MAGIC_NUMBER], [AST_INTF__MAGIC_NUMBER])
AC_SUBST([CMXS_MAGIC_NUMBER], [CMXS__MAGIC_NUMBER])
AC_SUBST([CMT_MAGIC_NUMBER], [CMT__MAGIC_NUMBER])
AC_SUBST([LINEAR_MAGIC_NUMBER], [LINEAR__MAGIC_NUMBER])
AC_SUBST([CC])
AC_SUBST([ocaml_cc_vendor])
AC_SUBST([DEP_CC])
AC_SUBST([DEP_CPPFLAGS])
AC_SUBST([DEP_CC_PREFIX])
AC_SUBST([SAK_BUILD])
AC_SUBST([SAK])
AC_SUBST([encode_C_literal])
AC_SUBST([ocaml_cv_prog_diff_supports_color])
AC_SUBST([CSC])
AC_SUBST([CSCFLAGS])
# Note: This is present for the flexdll bootstrap where it exposed as the old
# TOOLPREF variable. It would be better if flexdll where updated to require
# WINDRES instead.
AC_SUBST([ac_tool_prefix])
AC_SUBST([libext])
AC_SUBST([S])
AC_SUBST([runtime_asm_objects])
AC_SUBST([SO])
AC_SUBST([arch])
AC_SUBST([arch_specific_SOURCES])
AC_SUBST([arch64])
AC_SUBST([model])
AC_SUBST([target_features])
AC_SUBST([system])
AC_SUBST([target_os_type])
AC_SUBST([bytecode_cflags])
AC_SUBST([bytecode_cppflags])
AC_SUBST([native_cflags])
AC_SUBST([native_cppflags])
AC_SUBST([oc_bytecode_cflags])
AC_SUBST([oc_bytecode_cppflags])
AC_SUBST([oc_native_cflags])
AC_SUBST([oc_native_cppflags])
AC_SUBST([systhread_support])
AC_SUBST([ocamlsrcdir])
AC_SUBST([unix_or_win32])
AC_SUBST([LN_S])
AC_SUBST([ocamlyacc_wstr_module])
AC_SUBST([outputexe])
AC_SUBST([outputobj])
AC_SUBST([syslib])
AC_SUBST([fpic])
AC_SUBST([mkexe])
AC_SUBST([mkexe_exp])
AC_SUBST([mkexedebugflag])
AC_SUBST([mkexe_via_cc_ldflags])
AC_SUBST([mkexe_via_cc_extra_cmd])
AC_SUBST([ccomp_type])
AC_SUBST([toolchain])
AC_SUBST([common_cflags])
AC_SUBST([oc_cflags])
AC_SUBST([tsan])
AC_SUBST([tsan_native_runtime_c_sources])
AC_SUBST([common_cppflags])
AC_SUBST([oc_cppflags])
AC_SUBST([oc_ldflags])
AC_SUBST([oc_dll_ldflags])
AC_SUBST([cclibs])
AC_SUBST([native_ldflags])
AC_SUBST([with_nonexecstack_note])
AC_SUBST([zstd_libs])
AC_SUBST([bytecode_cflags])
AC_SUBST([bytecode_cppflags])
AC_SUBST([flexdll_source_dir])
AC_SUBST([bootstrapping_flexdll])
AC_SUBST([flexdll_dir])
AC_SUBST([shebangscripts])
AC_SUBST([launch_method])
AC_SUBST([launch_method_target])
AC_SUBST([AR])
AC_SUBST([ARFLAGS])
AC_SUBST([mklib])
AC_SUBST([supports_shared_libraries])
AC_SUBST([natdynlink])
AC_SUBST([natdynlinkopts])
AC_SUBST([natdynlink_archive])
AC_SUBST([cmxs])
AC_SUBST([debug_runtime])
AC_SUBST([codegen_invariants])
AC_SUBST([instrumented_runtime])
AC_SUBST([instrumented_runtime_libs])
AC_SUBST([otherlibraries])
AC_SUBST([otherlibs])
AC_SUBST([lib_dynlink])
AC_SUBST([lib_runtime_events])
AC_SUBST([lib_str])
AC_SUBST([lib_systhreads])
AC_SUBST([lib_unix])
AC_SUBST([optional_libraries])
AC_SUBST([optional_bytecode_tools])
AC_SUBST([optional_native_tools])
AC_SUBST([ocamltest_CPP])
AC_SUBST([ocamltest_CXX])
AC_SUBST([ocamltest_libunix])
AC_SUBST([unix_library])
AC_SUBST([unix_directory])
AC_SUBST([cc_has_debug_prefix_map])
AC_SUBST([ocaml_cv_prog_as_debug_prefix_map])
AC_SUBST([as_is_cc])
AC_SUBST([with_debugger]) # TODO: rename this variable
AC_SUBST([build_ocamldebug])
AC_SUBST([build_ocamltex])
AC_SUBST([build_ocamldoc])
AC_SUBST([ocamldoc_target])
AC_SUBST([ocamldoc_opt_target])
AC_SUBST([with_ocamldoc])
AC_SUBST([documentation_tool])
AC_SUBST([documentation_tool_cmd])
AC_SUBST([build_ocamlobjinfo])
AC_SUBST([build_ocamltest])
AC_SUBST([ocamltest])
AC_SUBST([ocamltest_target])
AC_SUBST([ocamltest_opt_target])
AC_SUBST([ASPP])
AC_SUBST([endianness])
AC_SUBST([AS])
AC_SUBST([asm_cfi_supported])
AC_SUBST([asm_size_type_directives])
AC_SUBST([asm_dwarf_version])
AC_SUBST([sharedlib_cflags])
AC_SUBST([rpath])
AC_SUBST([mkdll])
AC_SUBST([mkdll_exp])
AC_SUBST([mkmaindll])
AC_SUBST([mkmaindll_exp])
AC_SUBST([mksharedlibrpath])
AC_SUBST([install_bytecode_programs])
AC_SUBST([install_source_artifacts])
AC_SUBST([install_ocamlnat])
AC_SUBST([reserved_header_bits])
AC_SUBST([frame_pointers])
AC_SUBST([flambda])
AC_SUBST([flambda_invariants])
AC_SUBST([cmm_invariants])
AC_SUBST([windows_unicode])
AC_SUBST([align_double])
AC_SUBST([align_int64])
AC_SUBST([flat_float_array])
AC_SUBST([function_sections])
AC_SUBST([oc_native_compflags])
AC_SUBST([afl])
AC_SUBST([flexdll_chain])
AC_SUBST([flexdll_cc_var])
AC_SUBST([PACKLD])
AC_SUBST([build_libraries_manpages])
AC_SUBST([compute_deps])
AC_SUBST([ocaml_prefix])
AC_SUBST([ocaml_bindir])
AC_SUBST([ocaml_libdir])
AC_SUBST([TARGET_LIBDIR])
AC_SUBST([QS])
AC_SUBST([ar_supports_response_files])
AC_SUBST([target_libdir_is_relative])
AC_SUBST([srcdir_abs])
AC_SUBST([srcdir_abs_real])
AC_SUBST([build_map_flags])
AC_SUBST([zinc_runtime_id])
AC_SUBST([bytecode_runtime_id])
AC_SUBST([native_runtime_id])
AC_SUBST([suffixing])
AC_SUBST([runtime_search])
AC_SUBST([runtime_search_target])
AC_SUBST([cc_extra_warnings])
AC_SUBST([cxx_extra_warnings])
AC_SUBST([header_cflags])
AC_SUBST([header_ldflags])
AC_SUBST([header_libs])

## Generated files

AC_CONFIG_FILES([Makefile.build_config])
AC_CONFIG_FILES([Makefile.config])
AC_CONFIG_FILES([stdlib/sys.ml])
AC_CONFIG_FILES([otherlibs/dynlink/dynlink_config.ml])
AC_CONFIG_FILES([utils/config.common.ml])
AC_CONFIG_FILES([utils/config.generated.ml])
AC_CONFIG_HEADERS([runtime/caml/exec.h])
AC_CONFIG_HEADERS([runtime/caml/m.h])
AC_CONFIG_HEADERS([runtime/caml/s.h])
AC_CONFIG_HEADERS([runtime/caml/version.h])
AC_CONFIG_FILES([compilerlibs/META])
AC_CONFIG_FILES([otherlibs/dynlink/META])
AC_CONFIG_FILES([otherlibs/runtime_events/META])
AC_CONFIG_FILES([stdlib/META])
AS_IF([test -d manual],
  [AC_CONFIG_FILES([manual/src/version.tex])
  AC_CONFIG_FILES([manual/src/html_processing/src/common.ml])])

# Definitions related to the version of OCaml
AC_DEFINE([OCAML_VERSION_MAJOR], [OCAML__VERSION_MAJOR])
AC_DEFINE([OCAML_VERSION_MINOR], [OCAML__VERSION_MINOR])
AC_DEFINE([OCAML_VERSION_PATCHLEVEL], [OCAML__VERSION_PATCHLEVEL])
m4_if([OCAML__VERSION_EXTRA],[], [],
  [AC_DEFINE([OCAML_VERSION_ADDITIONAL], ["][OCAML__VERSION_EXTRA]["])
  AC_DEFINE([OCAML_VERSION_EXTRA], ["][OCAML__VERSION_EXTRA]["])])
AC_DEFINE([OCAML_VERSION], [OCAML__VERSION_NUMBER])
AC_DEFINE([OCAML_VERSION_STRING], ["][OCAML__VERSION]["])
AC_DEFINE([OCAML_RELEASE_NUMBER], [OCAML__RELEASE_NUMBER])

# Works out how many "o"s are needed in quoted strings
AC_CONFIG_COMMANDS_PRE(OCAML_QUOTED_STRING_ID)

# Checks for system types

AC_CANONICAL_BUILD
AC_CANONICAL_HOST
# Allow "ocaml" to be used as the last component of the target triplet in case
# we are using a custom toolchain for a freestanding target. To do so, the
# target triplet is temporarily rewritten to "<arch>-none" to compute the
# canonical target
save_target_alias="$target_alias"
AS_CASE([$target_alias],
  [*-*-ocaml],
    [ac_save_IFS=$IFS
    IFS='-'
    set x $target_alias
    target_alias="$2-none"
    IFS=$ac_save_IFS])
AC_CANONICAL_TARGET
target_alias="$save_target_alias"

# Override cross_compiling and ac_tool_prefix variables since the C toolchain is
# used to generate target code when building a cross compiler
cross_compiling=no
AS_IF([test x"$target_alias" != x],
  [AS_IF([test x"$build_alias" = x],
    [cross_compiling=maybe],
    [AS_IF([test x"$build_alias" != x"$target_alias"],
      [cross_compiling=yes])])])
AS_IF([test -n "$target_alias"],
  [ac_tool_prefix=$target_alias-])

# $cygwin_build_env=true if the build is taking place in any kind of Cygwin-like
# environment (which may include cross-compiling _from_ Cygwin)
# All patterns end with * (cf. build-aux/config.sub)
#
# In Cygwin itself, the mingw-w64 compilers are cross-compilers
# (host=x86_64-pc-cygwin; target=*-w64-mingw32) and $build when running from
# within Cygwin is always *-pc-cygwin.
#
# In MSYS2, the mingw-w64 compilers are normal host compilers, which MSYS2 makes
# available through different Environments (similar to the Microsoft Visual
# Studio Tools Command Prompts; see https://www.msys2.org/docs/environments/).
# It is possible to use MSYS2's "Cygwin" gcc (the equivalent of compiling native
# Cygwin), in which case $build is *-*-cygwin (some older MSYS2 installations
# may report the legacy *-*-msys*)
# The mingw-w64 Environments manually set $build to *-w64-mingw32, but the
# _native_ value inferred by config.guess (which uses uname -s) will be
# *-pc-mingw32 (for the 32-bit _target_ environments, even though MSYS2 is a
# 64-bit build environment) and *-pc-mingw64 (for the 64-bit _target_
# environments).
#
# This leads to the four patterns below, all of which imply that the build is
# taking place on a system where Cygwin's utilities (cygpath, etc.) can be
# expected to be found and its semantics (CYGWIN=winsymlinks:native, etc.) be
# expected to apply.
#
# Note that although build=x86_64-pc-mingw64 will be accepted here, it is highly
# likely that that's a misconfigured environment, and the script will
# subsequently fail if host has not been altered to x86_64-w64-mingw32.
AS_CASE([$build],
  [*-*-cygwin*|*-*-msys*|*-*-mingw32*|*-*-mingw64*],
    [cygwin_build_env=true],
  [cygwin_build_env=false])

# Ensure that AC_CONFIG_LINKS will either create symlinks which are compatible
# with native Windows (i.e. NTFS symlinks, not WSL or Cygwin-emulated ones) or
# use its fallback mechanisms. Native Windows versions of ocamlc/ocamlopt cannot
# interpret either WSL or Cygwin-emulated symlinks.
AS_CASE([$cygwin_build_env,$host],
  [true,*-pc-windows|true,*-w64-mingw32*],
    [AC_CONFIG_COMMANDS([native-symlinks], [],
      [export CYGWIN="\$CYGWIN\${CYGWIN:+ }winsymlinks:nativestrict"
      export MSYS="\$MSYS\${MSYS:+ }winsymlinks:nativestrict"])])

# Sanitize the Windows target triplets. After this block, the patterns are:
# *-*-cygwin - Cygwin (the vendor part is always ignored, though it should
#              always be 'pc')
# *-w64-mingw32* - mingw-w64. The vendor part is always matched because
#                  *-pc-mingw* is a likely misconfiguration and the triplet
#                  matters both for flexlink and for prefixed compilers/tools.
#                  mingw32* is matched (rather than just mingw32) because some
#                  cross-compilation environments from Linux may add additional
#                  information after the mingw32
# *-pc-windows - MSVC. The full -pc-windows is matched because that's a suffix
#                which is specifically recognised by our build system (since
#                autotools still doesn't have full support for recognising MSVC)
OCAML_CHECK_WINDOWS_TRIPLET([$target])
OCAML_CHECK_WINDOWS_TRIPLET([$host])

# Systems that are known not to work, even in bytecode only.

AS_CASE([$target],
  [i386-*-solaris*],
    [AC_MSG_ERROR([Building for 32 bits target is not supported. \
If your host is 64 bits, you can try with './configure CC="gcc -m64"' \
(or "cc -m64" if you don't have GCC).])])

# MSVC special case

AS_CASE([$target],
  [*-pc-windows],
    [AS_IF([test -z "$CC"], [CC=cl])])

AC_CHECK_PROG([csc],[csc],[csc])
AS_IF([test -n "$csc"],
  [AS_CASE([$host],
    [*-w64-mingw32*|*-pc-windows],
      [CSC=csc
      CSCFLAGS="/nologo /nowarn:1668"
      AS_CASE([$host_cpu], [i*86], [CSCFLAGS="$CSCFLAGS /platform:x86"])],
    [AC_MSG_WARN([Mono is not yet supported - C sharp tests disabled])])])

# Environment-specific set-up

dnl The separator should be being treated differently for host/target for
dnl cross-compilers, but the installation layout for cross-compilers is already
dnl incorrect (for example, ld.conf is processed by _both_ the host and target
dnl runtimes), so this is left as target-specific for now.
AS_CASE([$target],
  [*-w64-mingw32*|*-pc-windows],
    [default_separator='\'],
  [default_separator='/'])

# Environment variables that are taken into account

AC_ARG_VAR([AR], [archive-maintaining program])
AC_ARG_VAR([ARFLAGS], [flags to give the archive-maintaining program])
AC_ARG_VAR([AS], [program for compiling assembly files])
AC_ARG_VAR([ASPP], [program for preprocessing and compiling assembly files])
AC_ARG_VAR([PARTIALLD], [how to build partial (relocatable) object files])
AC_ARG_VAR([RC], [program for compiling Windows Resource files])
AC_ARG_VAR([MANIFEST_TOOL], [program used to generate manifests (Windows)])
AC_ARG_VAR([STRIP], [program used to perform stripping])
AC_ARG_VAR([FLEXLINKFLAGS], [extra flags to give to flexlink (Windows targets)])

AC_ARG_VAR([COMPILER_BYTECODE_CFLAGS],
  [CFLAGS for compiling C files to be linked with bytecode])
AC_ARG_VAR([COMPILER_BYTECODE_CPPFLAGS],
  [CPPFLAGS for compiling C files to be linked with bytecode])
AC_ARG_VAR([COMPILER_NATIVE_CFLAGS],
  [CFLAGS for compiling C files to be linked with native code])
AC_ARG_VAR([COMPILER_NATIVE_CPPFLAGS],
  [CPPFLAGS for compiling C files to be linked with native code])

# Command-line arguments to configure

AC_ARG_ENABLE([debug-runtime],
  [AS_HELP_STRING([--disable-debug-runtime],
    [do not build runtime with debugging support])])

AC_ARG_ENABLE([codegen-invariants],
  [AS_HELP_STRING([--enable-codegen-invariants],
    [enable invariants checks in native codegen])])

AC_ARG_ENABLE([ocamldebug],
  [AS_HELP_STRING([--enable-ocamldebug],
    [build ocamldebug @<:@default=auto@:>@])],
  [],
  [enable_ocamldebug=auto])

AC_ARG_ENABLE([debugger],
  [AS_HELP_STRING([--enable-debugger],
    [alias for --enable-ocamldebug])],
  [enable_ocamldebug=$enableval],
  [])

AC_ARG_ENABLE([dependency-generation],
  [AS_HELP_STRING([--disable-dependency-generation],
    [do not compute dependency information for C sources])],
  [],
  [enable_dependency_generation=auto])

AC_ARG_VAR([DLLIBS],
  [which libraries to use (in addition to -ldl) to load dynamic libs])

AC_ARG_ENABLE([instrumented-runtime],
  [AS_HELP_STRING([--enable-instrumented-runtime],
    [build the instrumented runtime @<:@default=auto@:>@])],
  [],
  [enable_instrumented_runtime=auto])

AC_ARG_ENABLE([vmthreads], [],
  [AS_IF([test "x$enableval" != 'xno'],
    [AC_MSG_ERROR(m4_normalize([The vmthreads library is no longer available.
      It was deleted in OCaml 4.09.]))])],
  [])

AC_ARG_ENABLE([systhreads],
  [AS_HELP_STRING([--disable-systhreads],
    [disable the Win32/POSIX threads library])])

AC_ARG_ENABLE([tsan],
  [AS_HELP_STRING([--enable-tsan],
    [enable ThreadSanitizer support @<:@default=no@:>@])],
  [],
  [enable_tsan=no])

# Preprocessor and linker flags for libunwind (currently only used when TSan is
# enabled)

AC_ARG_VAR([LIBUNWIND_CPPFLAGS],
  [C preprocessor flags for libunwind (e.g. -I<location of libunwind headers>)])

AC_ARG_VAR([LIBUNWIND_LDFLAGS],
  [linker flags for libunwind (e.g. -L<location of libunwind>])

AC_ARG_ENABLE([graph-lib], [],
  [AS_IF([test "x$enableval" != 'xno'],
    [AC_MSG_ERROR(m4_normalize([The graphics library is no longer distributed
      with OCaml since version 4.09. It is now distributed as a separate
      "graphics" package: https://github.com/ocaml/graphics]))])],
  [])

AC_ARG_ENABLE([str-lib],
  [AS_HELP_STRING([--disable-str-lib],
    [do not build the str library])])

AC_ARG_ENABLE([unix-lib],
  [AS_HELP_STRING([--disable-unix-lib],
    [do not build the unix library])])

AC_ARG_ENABLE([bigarray-lib], [],
  [AS_IF([test "x$enableval" != 'xno'],
    [AC_MSG_ERROR(m4_normalize([The bigarray-lib option was deleted in OCaml
      5.0, as the Bigarray module is now part of the standard library.]))])],
  [])

AC_ARG_ENABLE([ocamldoc],
  [AS_HELP_STRING([--disable-ocamldoc],
    [do not build the ocamldoc documentation system])],
  [],
  [enable_ocamldoc='auto'])

AC_ARG_WITH([odoc],
  [AS_HELP_STRING([--with-odoc],
    [build documentation with odoc])])

AC_ARG_ENABLE([ocamlobjinfo],
  [AS_HELP_STRING([--disable-ocamlobjinfo],
    [do not build ocamlobjinfo])])

AC_ARG_ENABLE([ocamltest],
  [AS_HELP_STRING([--disable-ocamltest],
    [do not build ocamltest])])

AC_ARG_ENABLE([native-toplevel],
  [AS_HELP_STRING([--enable-native-toplevel],
    [build the native toplevel])])

AC_ARG_ENABLE([frame-pointers],
  [AS_HELP_STRING([--enable-frame-pointers],
    [use frame pointers in runtime and generated code])])

AC_ARG_ENABLE([naked-pointers], [],
  [AS_IF([test "x$enableval" != 'xno'],
    [AC_MSG_ERROR([Naked pointers were prohibited in OCaml 5.0.])])],
  [])

AC_ARG_ENABLE([naked-pointers-checker], [],
  [AS_IF([test "x$enableval" != 'xno'],
    [AC_MSG_ERROR([The naked pointers checker was removed in OCaml 5.0.])])],
  [])

AC_ARG_ENABLE([spacetime], [],
  [AS_IF([test "x$enableval" != 'xno'],
    [AC_MSG_ERROR([spacetime profiling was deleted in OCaml 4.12.])])],
  [])

AC_ARG_ENABLE([cfi],
  [AS_HELP_STRING([--disable-cfi],
    [disable the CFI directives in assembly files])])

AC_ARG_ENABLE([imprecise-c99-float-ops],
  [AS_HELP_STRING([--enable-imprecise-c99-float-ops],
    [enables potentially imprecise replacement implementations
     of C99 float ops if unavailable on this platform])])

AC_ARG_ENABLE([installing-source-artifacts],
  [AS_HELP_STRING([--enable-installing-source-artifacts],
    [install *.cmt* and *.mli files])])
AC_ARG_ENABLE([installing-bytecode-programs],
  [AS_HELP_STRING([--enable-installing-bytecode-programs],
    [also install the bytecode versions of programs])])

AC_ARG_ENABLE([native-compiler],
  [AS_HELP_STRING([--disable-native-compiler],
    [do not build the native compiler])])

AC_ARG_ENABLE([flambda],
  [AS_HELP_STRING([--enable-flambda],
    [enable flambda optimizations])])

AC_ARG_ENABLE([flambda-invariants],
  [AS_HELP_STRING([--enable-flambda-invariants],
    [enable invariants checks in flambda])])

AC_ARG_ENABLE([cmm-invariants],
  [AS_HELP_STRING([--enable-cmm-invariants],
    [enable invariants checks in Cmm])])

AC_ARG_VAR([TARGET_BINDIR],
  [location of the runtime binaries on the target system])

AC_ARG_VAR([TARGET_LIBDIR],
  [location of the libraries on the target system, to be used for dynlink;
  defaults to the value of libdir])

AC_ARG_WITH([target-sh],
  [AS_HELP_STRING([--with-target-sh],
    [location of Posix sh on the target system])],
  [AS_IF([test x"$withval" = 'xno'],
    [launch_method_target='exe'],
    [launch_method_target="$withval"])],
  [launch_method_target=''])

AC_ARG_WITH([additional-stublibsdir],
  [AS_HELP_STRING([--with-additional-stublibsdir],
    [additional directory for searching for bytecode stub libraries])],
  [AS_CASE([$withval],
    [no],
      [ocaml_additional_stublibs_dir=''],
    [yes],
      [ocaml_additional_stublibs_dir="..${default_separator}stublibs"],
    [ocaml_additional_stublibs_dir="$withval"])],
  [ocaml_additional_stublibs_dir=''])

AC_ARG_ENABLE([reserved-header-bits],
  [AS_HELP_STRING([--enable-reserved-header-bits=BITS],
    [reserve BITS (between 0 and 31) bits in block headers])],
  [AS_CASE([$enable_reserved_header_bits],
    [[[0-9]]|[[1-2]][[0-9]]|3[[0-1]]],
      [reserved_header_bits=$enable_reserved_header_bits],
  [AC_MSG_ERROR([invalid argument to --enable-reserved-header-bits])])])

AC_ARG_ENABLE([stdlib-manpages],
  [AS_HELP_STRING([--disable-stdlib-manpages],
    [do not build or install the library man pages])],
  [],
  [enable_stdlib_manpages='auto'])

AC_ARG_ENABLE([warn-error],
  [AS_HELP_STRING([--enable-warn-error],
    [treat C compiler warnings as errors])])

AC_ARG_VAR([WINDOWS_UNICODE_MODE],
  [how to handle Unicode under Windows: ansi, compatible])

AC_ARG_ENABLE([force-safe-string], [],
  [AS_IF([test "x$enableval" = 'xno'],
    [AC_MSG_ERROR([Support for mutable strings was removed in OCaml 5.0.])])],
  [])

AC_ARG_VAR([DEFAULT_STRING], [obsolete])
AS_IF([test x"$DEFAULT_STRING" = "xunsafe"],
  [AC_MSG_ERROR([Support for mutable strings was removed in OCaml 5.0.])])

AC_ARG_ENABLE([flat-float-array],
  [AS_HELP_STRING([--disable-flat-float-array],
    [do not use flat float arrays])])

AC_ARG_ENABLE([function-sections],
  [AS_HELP_STRING([--disable-function-sections],
    [do not emit each function in a separate section])],
  [],
  [enable_function_sections=auto])

AC_ARG_ENABLE([mmap-map-stack],
  [AS_HELP_STRING([--enable-mmap-map-stack],
    [use mmap to allocate stacks instead of malloc])])

AC_ARG_WITH([relative-libdir],
  [AS_HELP_STRING([--with-relative-libdir],
    m4_normalize([location of the Standard Library, specified relative to
       --bindir (if no argument is given to --with-relative-libdir, defaults to
       ../lib/ocaml)]))],
  [AS_CASE([$withval],
    [no],
      [bindir_to_libdir=''],
    [yes],
      [bindir_to_libdir="..${default_separator}lib${default_separator}ocaml"],
    [bindir_to_libdir="$withval"])],
  [bindir_to_libdir=''])

AC_ARG_ENABLE([suffixing],
  [AS_HELP_STRING([--disable-suffixing],
    [disable suffixing of runtime executables and shared libraries])],
  [AS_IF([test "x$enableval" = 'xno'], [suffixing=false], [suffixing=true])],
  [suffixing=true])

AC_ARG_ENABLE([runtime-search],
  [AS_HELP_STRING([--enable-runtime-search],
    [allow the distribution's bytecode executables to search for ocamlrun])],
  [AS_CASE([$enableval],
    [no],[],
    [yes],[runtime_search='enable'],
    [fallback],[runtime_search='fallback'],
    [AC_MSG_ERROR(m4_normalize([valid values are yes, no or fallback for
       --enable-runtime-search]))])])

AC_ARG_ENABLE([runtime-search-target],
  [AS_HELP_STRING([--enable-runtime-search-target],
    [allow bytecode executables produced by ocamlc to search for ocamlrun])],
  [AS_CASE([$enableval],
    [no],[],
    [yes],[runtime_search_target='enable'],
    [fallback],[runtime_search_target='fallback'],
    [AC_MSG_ERROR(m4_normalize([valid values are yes, no or fallback for
       --enable-runtime-search-target]))])])

AS_CASE([$suffixing,$runtime_search,$runtime_search_target],
  [true,*,*|false,,],[],
  [false,*,*],[AC_MSG_ERROR(m4_normalize([--disable-suffixed cannot be used with
       --enable-runtime-search or --enable-runtime-search-target]))])

AC_ARG_WITH([afl],
  [AS_HELP_STRING([--with-afl],
    [use the AFL fuzzer])])

AC_ARG_WITH([flexdll],
  [AS_HELP_STRING([--with-flexdll],
    [bootstrap FlexDLL from the given sources])],
  [AS_IF([test x"$withval" = 'xyes'],[with_flexdll=flexdll])])

AC_ARG_WITH([zstd],
  [AS_HELP_STRING([--without-zstd],
    [disable compression of compilation artefacts])])

AC_ARG_WITH([target-features],
  [AS_HELP_STRING([--with-target-features=LIST],
    [instruction set extensions ocamlopt uses by default, as a level,
     feature names and no-FEATURE separated by commas, instead of
     detecting them])])

AS_IF([test x"$enable_unix_lib" = "xno"],
  [AS_IF([test x"$enable_ocamldebug" = "xyes"],
    [AC_MSG_ERROR([ocamldebug requires the unix library])],
    [enable_ocamldebug="no"])])

AS_IF([test x"$enable_unix_lib" = "xno" || test x"$enable_str_lib" = "xno"],
  [AS_IF([test x"$enable_ocamldoc" = "xyes"],
    [AC_MSG_ERROR([ocamldoc requires the unix and str libraries])],
    [enable_ocamldoc="no"
     build_ocamltex=false])],
  [build_ocamltex=true])

AS_IF([test x"$enable_ocamldoc" = "xno"],
  [AS_IF([test x"$enable_stdlib_manpages" = "xyes"],
    [AC_MSG_ERROR([--enable-stdlib-manpages requires ocamldoc])])
  ocamldoc_target=""
  ocamldoc_opt_target=""
  with_ocamldoc=""
  enable_stdlib_manpages=no
  build_ocamldoc=false],
  [ocamldoc_target=ocamldoc
  ocamldoc_opt_target=ocamldoc.opt
  with_ocamldoc=ocamldoc
  build_ocamldoc=true
  optional_libraries="$optional_libraries ocamldoc/odoc_info"
  AC_CONFIG_FILES([ocamldoc/META])])

# Are we building a cross-compiler

AS_IF(
  [test x"$host" = x"$target"],
    [cross_compiler=false],
    [# We require a non-cross compiler of the same version
    AC_MSG_CHECKING(m4_normalize([if the installed OCaml compiler can build the
      cross compiler]))
    already_installed_version="$(ocamlc -vnum)"
    AS_IF([test x"AC_PACKAGE_VERSION" = x"$already_installed_version"],
      [AC_MSG_RESULT([yes (AC_PACKAGE_VERSION)])],
      [AC_MSG_RESULT(m4_normalize([no (AC_PACKAGE_VERSION vs
        $already_installed_version)]))
      AC_MSG_ERROR([exiting])])
    cross_compiler=true])

# Bypass libtool check for the manifest tool
AC_CHECK_TOOLS(MANIFEST_TOOL, [mt], :)

# Initialization of libtool
# Allow the MSVC linker to be found even if ld isn't installed.
# User-specified LD still takes precedence.
AS_IF([$cross_compiler],
  [AC_CHECK_TARGET_TOOLS([LD],[ld link],[false])],
  [AC_CHECK_TOOLS([LD],[ld link])])
# libtool will detect a build-to-host C toolchain but when building an OCaml
# cross compiler we need the C toolchain to build the target runtime so we
# temporarily define host* values as macros for target* values so that the
# proper toolchain is configured. Note that host=target unless we are building a
# cross compiler so this is transparent for the usual use case.
pushdef([host], target)dnl
pushdef([host_alias], target_alias)dnl
pushdef([host_cpu], target_cpu)dnl
pushdef([host_vendor], target_vendor)dnl
pushdef([host_os], target_os)dnl
# libtool expects host_os=mingw for native Windows
# Also, it has been observed that, on some platforms (e.g. msvc) LT_INIT
# alters the CFLAGS variable, so we save its value before calling the macro
# and restore it after the call
old_host_os=$host_os
AS_IF([test x"$host_os" = "xwindows"],[host_os=mingw])
saved_CFLAGS="$CFLAGS"
LT_INIT
CFLAGS="$saved_CFLAGS"
host_os=$old_host_os
popdef([host_os])dnl
popdef([host_vendor])dnl
popdef([host_cpu])dnl
popdef([host_alias])dnl
popdef([host])dnl

OCAML_WITH_NONEXECSTACK_NOTE
OCAML_ASM_SIZE_TYPE_DIRECTIVES

## Find vendor of the C compiler
OCAML_CC_VENDOR

AS_CASE([$target],
  [*-pc-windows],
    [OCAML_CC_CCOMP_TYPE
    AS_CASE(["$ocaml_cv_cc_ccomp_type"],
      [msvc], [ccomp_type=msvc],
      [cc], [AC_MSG_ERROR([unsupported cc-like compiler driver for $target])],
      [AC_MSG_ERROR([unknown ccomp_type $ocaml_cv_cc_ccomp_type])])
    SO=dll],
  [ccomp_type=cc])

AS_IF([test "$ccomp_type" = 'msvc'],
  [S=asm
  outputexe=-Fe
  outputobj=-Fo
  syslib='$(1).lib'],
  [S=s
  outputexe='-o '
  outputobj='-o '
  syslib='-l$(1)'])

DEP_CC_PREFIX=''
AS_CASE([$target],
  [sparc-sun-solaris*],
    [DEP_CC="false"],
  [*-pc-windows],
    [AS_CASE([$ocaml_cc_vendor],
      [msvc-*-clang-*],
      [DEP_CC="$CC"
      DEP_CC_PREFIX='/clang:'],
      [AC_CHECK_TOOLS(
        [DEP_CC],
        [$DEP_CC x86_64-w64-mingw32-gcc i686-w64-mingw32-gcc gcc cc],
        [false])
        # The C compiler may not be targetting Windows, so explicitly include
        # the _WIN32 define
        DEP_CPPFLAGS=-D_WIN32])],
  [DEP_CC="$CC"])

AS_CASE([$enable_dependency_generation],
  [yes],
    [AS_IF([test "$DEP_CC" = "false"],
      [AC_MSG_ERROR(m4_normalize([The MSVC ports cannot generate dependency
        information. Install gcc (or another CC-like compiler)]))],
      [compute_deps=true])],
  [no], [compute_deps=false],
  [AS_IF([test -e .git],
    [AS_IF([test "$DEP_CC" = "false"],
      [compute_deps=false],
      [compute_deps=true])],
    [compute_deps=false])])

AS_CASE([$target],
  # In config/Makefile.mingw*, we had:
  # TARGET=i686-w64-mingw32 and x86_64-w64-mingw32
  # TOOLPREF=$(TARGET)-
  # AR=$(TOOLPREF)ar
  # However autoconf and libtool seem to use ar
  # So we let them do, at the moment
  [*-pc-windows],
    [
      mkexe_via_cc_extra_cmd=' && $(call MERGEMANIFESTEXE,$(1))'
      libext=lib
      AR=""
      AS_IF([test "$target_cpu" = "x86_64" ],
        [machine="-machine:AMD64 "],
        [machine=""])
      mklib="link -lib -nologo $machine /out:\$(1) \$(2)"
    ],
  [mklib="rm -f \$(1) && ${AR} c${ARFLAGS:=r} \$(1) \$(2)"])

## In cross-compilation mode, can we run executables produced?
# At the moment, it's required, but the fact is used in C99 function detection
OCAML_TARGET_IS_EXECUTABLE

# Determine how to call the C preprocessor directly.
# Most of the time, calling the C preprocessor through the C compiler is
# desirable and even important.
# In some cases, though, we want to use the C preprocessor only to
# expand macros. In such cases, it is much more convenient to be able
# to invoke it directly rather than through the C compiler, for instance
# because, when invoked directly, the C preprocessor does not require
# to be invoked on a file with a '.c' extension
# We thus figure out how to invoke the C preprocessor directly but
# let the CPP variable untouched, except for the MSVC port where we set it
# manually to make sure the backward compatibility is preserved
AS_CASE([$ocaml_cc_vendor],
  [xlc-*],
    [CPP="$CC -E -qnoppline" # suppress incompatible XLC line directives
    ocamltest_CPP="$CPP"],
  [sunc-*],
    [CPP="$CC -E -Qn" # suppress generation of Sun PRO ident string
    ocamltest_CPP="$CPP"],
  [msvc-*],
    [CPP="$CC -nologo -EP -TC"
    ocamltest_CPP="$CPP 2> nul"],
  [CPP="$CC -E -P"
  ocamltest_CPP="$CPP"])

# Absolute path to the toplevel source directory

# A sentinel character (X) is added at the end of the directory name
# and then removed, in case the directory name finishes with an odd character.
# (The $(...) construct strips trailing \n characters.)
# Also, it is important to use `printf` rather than `echo` because the
# behaviour of `echo` is indeterminate and uncontrollable if the
# absolute path contains backslashes, which will definitely be the case
# on Windows
# See https://lists.gnu.org/archive/html/autoconf/2019-07/msg00002.html
# for the detailed explanation.

srcdir_abs=$(unset CDPATH; cd -- "$srcdir" && printf %sX "$PWD") || fail
srcdir_abs=${srcdir_abs%X}

AS_CASE([$cygwin_build_env,$host],
  [true,*-w64-mingw32*|true,*-pc-windows],
    [OCAML_CHECK_LN_ON_WINDOWS
    ocamlsrcdir="$(LC_ALL=C.UTF-8 cygpath -w -- "$srcdir_abs")"],
  [LN_S='ln -sf'
  ocamlsrcdir="$srcdir_abs"])

# Whether ar supports @FILE arguments

AS_CASE([$lt_cv_ar_at_file],
  [no], [ar_supports_response_files=false],
  [ar_supports_response_files=true])

# Libraries to build depending on the target

AS_CASE([$target],
  [*-w64-mingw32*|*-pc-windows],
    [unix_or_win32="win32"
    ocamltest_libunix="Some false"
    ocamlyacc_wstr_module="yacc/wstr"],
  [unix_or_win32="unix"
  ocamltest_libunix="Some true"
  ocamlyacc_wstr_module=""])

otherlibraries="dynlink runtime_events"
otherlibs="runtime_events"
optional_libraries="$optional_libraries otherlibs/dynlink/dynlink"
lib_dynlink=true
dnl dldir needs to be expanded by autoconf, not by configure, if it were instead
dnl put in $dldir, this would end up in config.status, except that the value
dnl would be missing.
m4_define([dldir], [otherlibs/dynlink])
AC_CONFIG_LINKS(
  dldir[/dynlink_cmo_format.mli:file_formats/cmo_format.mli]
  dldir[/dynlink_cmxs_format.mli:file_formats/cmxs_format.mli]
  dldir[/dynlink_platform_intf.mli:]dldir[/dynlink_platform_intf.ml]
)
m4_undefine([dldir])
lib_runtime_events=true
AS_IF([test x"$enable_unix_lib" != "xno"],
  [enable_unix_lib=yes
  AC_CONFIG_FILES([otherlibs/unix/META])
  otherlibraries="$otherlibraries unix"
  otherlibs="$otherlibs unix"
  lib_unix=true
  AC_CONFIG_LINKS([
    otherlibs/unix/unix.ml:otherlibs/unix/unix_${unix_or_win32}.ml
  ])
  ocamltest_unix_impl="real"
  unix_directory="otherlibs/unix"
  unix_library="${unix_directory}/unix"],
  [ocamltest_libunix="None"])

AS_IF([test x"$enable_str_lib" != "xno"],
  [otherlibraries="$otherlibraries str"
  otherlibs="$otherlibs str"
  lib_str=true
  AC_CONFIG_FILES([otherlibs/str/META])])

# Checks for system services

## Test whether #! scripts are supported
## TODO: have two values, one for host and one for target
AC_SYS_INTERPRETER

shebangscripts=false
launch_method='exe'
AS_IF([test "x$interpval" = "xyes"],
  [AS_CASE([$target],
    [*-cygwin],
      [# Cygwin supports shebangs, which we use for the compiler itself, but
      # partially for legacy, and partially so that executables can be easily
      # run from outside Cygwin, the executables ocamlc and ocamlopt produce do
      # not use shebang scripts
      shebangscripts=true
      launch_method='sh'
      AS_IF([test x"$launch_method_target" = 'x'],
        [launch_method_target='exe'])],
    [*-w64-mingw32*|*-pc-windows], [],
    [shebangscripts=true
    launch_method='sh']
  )]
)

# Checks for programs

## Check for the C compiler: done by libtool
## AC_PROG_CC

## Check for C99 support: done by libtool
## AC_PROG_CC_C99

## Determine which flags to use for the C compiler

AS_CASE([$ocaml_cc_vendor],
  [xlc-*],
    [warn_error_flag=''
    cc_extra_warnings=''
    cxx_extra_warnings=''
    cc_warnings='-qflag=i:i'], # all warnings enabled
  [sunc-*],
    [cc_extra_warnings=''
     cxx_extra_warnings=''
     cc_warnings=''],
  [msvc-*],
    [AS_CASE([$ocaml_cc_vendor],
      [msvc-*-clang-*],
        [cc_warnings='-W4 -Wno-unused-parameter -Wno-sign-compare -Wundef'
         warn_error_flag='-WX'],
      [cc_warnings='-W2'
       cc_extra_warnings='-permissive-'
       warn_error_flag='-WX -options:strict'
       cxx_extra_warnings="$cc_extra_warnings $warn_error_flag"])],
  [warn_error_flag='-Werror'
  cc_extra_warnings='-Wextra -Wpedantic -pedantic -std=c11'
  cxx_extra_warnings='-Werror -Wextra -Wpedantic -pedantic'
  cc_warnings="-Wall -Wint-conversion -Wstrict-prototypes \
-Wold-style-definition -Wundef"])

AS_CASE([$ocaml_cc_vendor],
  [msvc-*-clang-*],
    [AX_CHECK_COMPILE_FLAG([-Wno-cast-function-type-mismatch],
      [cc_warnings="$cc_warnings -Wno-cast-function-type-mismatch"], [],
      [$warn_error_flag])])

# Use -Wimplicit-fallthrough if supported
for flag in '-Wimplicit-fallthrough=5' '-Wimplicit-fallthrough'; do
  AX_CHECK_COMPILE_FLAG([$flag],
    [cc_warnings="$cc_warnings $flag"; break], [], [$warn_error_flag])
done

# Additional warnings
for flag in \
  '-Wformat-signedness' \
  '-Wold-style-declaration' \
  '-Wwrite-strings' \
; do
    AX_CHECK_COMPILE_FLAG([$flag],
      [cc_warnings="$cc_warnings $flag"], [], [$warn_error_flag])
done

AS_CASE([$enable_warn_error,OCAML__DEVELOPMENT_VERSION],
  [yes,*|,true],
    [cc_warnings="$cc_warnings $warn_error_flag"],
    [cc_extra_warnings=''
    cxx_extra_warnings=''])

AS_CASE([$target],
  [*-w64-mingw32*|*-pc-windows],
    [AS_CASE([$WINDOWS_UNICODE_MODE],
      [ansi],
        [windows_unicode=0],
      [compatible|""],
        [windows_unicode=1],
      [AC_MSG_ERROR([unexpected windows unicode mode])])],
  [windows_unicode=0])

# We select high optimization levels, provided we can turn off:
# - strict type-based aliasing analysis (too risky for the OCaml runtime)
# - strict no-overflow conditions on signed integer arithmetic
#   (the OCaml runtime assumes Java-style behavior of signed integer arith.)
# Concerning optimization level, -O3 is somewhat risky, so take -O2.
# Concerning language version, recent enough versions of GCC and Clang
# default to gnu11 (C11 + GNU extensions) or gnu17, which is fine.
AS_CASE([$ocaml_cc_vendor],
  [clang-*],
    [common_cflags="-O2 -fno-strict-aliasing -fwrapv";
    internal_cflags="$cc_warnings -fno-common"],
  [*gcc-[[0123]]-*|*gcc-4-[[0-8]]],
    # No C11 support
    [AC_MSG_ERROR(m4_normalize([This version of GCC is too old.
      Please use GCC version 4.9 or above.]), 69)],
  [gcc-*],
    [common_cflags="-O2 -fno-strict-aliasing -fwrapv";
    internal_cflags="$cc_warnings -fno-common -fexcess-precision=standard \
-Wvla"],
  [mingw-*-*-gcc-*],
    [internal_cflags="-Wno-unused $cc_warnings \
-fexcess-precision=standard"
    # TODO: see whether the code can be fixed to avoid -Wno-unused
    common_cflags="-O2 -fno-strict-aliasing -fwrapv -mms-bitfields"
    internal_cppflags='-D__USE_MINGW_ANSI_STDIO=0 -DUNICODE -D_UNICODE'
    internal_cppflags="$internal_cppflags -DWINDOWS_UNICODE=$windows_unicode"],
  [mingw-*],
    [AC_MSG_ERROR([Unsupported C compiler for a MinGW-w64 build])],
  [msvc-0*|msvc-1[[0-8]]*|msvc-19[[012]]*|msvc-193[[0-7]]],
    # No C11 atomics support
    [AC_MSG_ERROR(m4_normalize([This version of MSVC is too old.
    Please use Visual Studio version 17.8 or above.]), 69)],
  [msvc-*],
    [common_cflags='-nologo -O2 -Gy- -MD'
    common_cppflags="-D_CRT_SECURE_NO_DEPRECATE"
    internal_cflags="$cc_warnings"
    internal_cppflags='-DUNICODE -D_UNICODE -D_CRT_NONSTDC_NO_WARNINGS'
    AX_CHECK_COMPILE_FLAG([-volatileMetadata-],
      [internal_cflags="$internal_cflags -volatileMetadata-"], [],
      [$warn_error_flag])
    internal_cppflags="$internal_cppflags -DWINDOWS_UNICODE=$windows_unicode"],
  [xlc-*],
    [common_cflags="-O5 -qtune=balanced -qnoipa -qinline";
    internal_cflags="$cc_warnings"],
  [sunc-*], # Optimization should be >= O4 to inline functions
            # and prevent unresolved externals
    [common_cflags="-O4 -xc99=all"
    common_cppflags="-D_XPG6"
    internal_cflags="$cc_warnings"],
  [common_cflags="-O"])

AS_CASE([$target],
  [*-apple-darwin*],
    [AX_CHECK_COMPILE_FLAG([-Werror=unguarded-availability-new],
      [common_cflags="-Werror=unguarded-availability-new $common_cflags"], [],
      [$warn_error_flag])])

# Enable the prefetchw instruction on x86 and x86_64.
AS_CASE([$target],
  [i686*|x86_64*],
    [AX_CHECK_COMPILE_FLAG([-mprfchw],
      [internal_cflags="$internal_cflags -mprfchw"], [], [$warn_error_flag])])

# Enable SSE2 on x86 mingw to avoid using 80-bit registers.
AS_CASE([$target],
  [i686-w64-mingw32*],
    [internal_cflags="$internal_cflags -mfpmath=sse -msse2"])

# Default to enabling large file support and year 2038 support on 32-bit.
AS_CASE([$target],
  [*-pc-windows], [], # LFS and 64-bit time_t are always enabled.
  [AC_SYS_YEAR2038_RECOMMENDED
  AS_CASE([$ac_cv_sys_largefile_opts],
    ["none needed"|"support not detected"], [],
    [common_cppflags="$common_cppflags $ac_cv_sys_largefile_opts"])
  AS_CASE([$ac_cv_sys_year2038_opts],
    ["none needed"|"support not detected"], [],
    [common_cppflags="$common_cppflags $ac_cv_sys_year2038_opts"])])

# Require Windows 8 / Server 2012 or later
AS_CASE([$target],
  [*-pc-cygwin|*-w64-mingw32*|*-pc-windows],
    [internal_cppflags="$internal_cppflags -D_WIN32_WINNT=0x602"])

# Adjust according to target

# On Windows we do not take $enable_shared because it does not seem
# to work. This should be better understood later
#AS_CASE([$target],
#  [*-pc-windows],
#    [enable_shared=yes])

AS_IF([test x"$enable_shared" = "xno"],
  [supports_shared_libraries=false
  AS_CASE([$target],
    [*-pc-windows|*-w64-mingw32*],
    [AC_MSG_ERROR([Cannot build native Win32 with --disable-shared])])],
  [supports_shared_libraries=true])

# Define flexlink chain and flags correctly for the different Windows ports
flexlink_flags=''
AS_CASE([$target],
  [x86_64-*-cygwin],
    [flexdll_chain='cygwin64'
    flexdll_cc_var='CYG64CC'
    flexlink_flags='-merge-manifest -stack 16777216'],
  [i686-w64-mingw32*],
    [flexdll_chain='mingw'
    flexdll_cc_var='MINCC'
    flexlink_flags='-stack 16777216'],
  [x86_64-w64-mingw32*],
    [flexdll_chain='mingw64'
    flexdll_cc_var='MIN64CC'
    flexlink_flags='-stack 33554432'],
  [i686-pc-windows],
    [flexdll_chain='msvc'
    flexdll_cc_var='MSVCC'
    flexlink_flags='-merge-manifest -stack 16777216'],
  [x86_64-pc-windows],
    [flexdll_chain='msvc64'
    flexdll_cc_var='MSVCC64'
    flexlink_flags='-merge-manifest -stack 33554432'],
  [flexdll_chain=''])

AS_IF([test -n "$MANIFEST_TOOL"],
  [flexlink_flags="${flexlink_flags:+$flexlink_flags }-use-mt $MANIFEST_TOOL"])

AS_IF([test x"$supports_shared_libraries" != 'xfalse'], [
  AC_MSG_CHECKING([for flexdll sources])
  AS_IF([test x"$with_flexdll" = "xno"],
    [flexdll_source_dir=''
    AC_MSG_RESULT([disabled])],
    [flexmsg=''
    AS_CASE([$target],
      [*-*-cygwin|*-w64-mingw32*|*-pc-windows],
      [dnl When bootstrapping from the git submodule (flexdll directory), just
       dnl use that, however if another directory has been specified with
       dnl --with-flexdll=<path> then copy the contents of <path> to
       dnl flexdll-sources. This allows us to guarantee that flexdll is always
       dnl built at one directory level below the root, so we can specify
       dnl ROOTDIR=..
      AS_IF([m4_normalize([test x"$with_flexdll" = 'x'
                            || test x"$with_flexdll" = 'xflexdll'])],
        [AS_IF([test -f 'flexdll/flexdll.h'],
          [flexdll_source_dir=flexdll],
          [AS_IF([test x"$with_flexdll" != 'x'],
            [AC_MSG_RESULT([requested but not available])
            AC_MSG_ERROR([exiting])])])],
        [rm -rf flexdll-sources
        AS_IF([test -f "$with_flexdll/flexdll.h"],
          [mkdir -p flexdll-sources
          cp -r "$with_flexdll"/* flexdll-sources/
          flexdll_source_dir='flexdll-sources'
          flexmsg=" (from $with_flexdll)"],
          [AC_MSG_RESULT([requested but not available])
          AC_MSG_ERROR([exiting])])])
      AS_IF([test x"$flexdll_source_dir" = 'x'],
        [AC_MSG_RESULT([no])],
        [AC_MSG_RESULT([$flexdll_source_dir$flexmsg])
        bootstrapping_flexdll=true
        flexdll_dir=\"+flexdll\"
        AS_CASE([$target], [*-pc-windows], [AC_CHECK_PROGS(RC, [rc])])
        AS_IF([$cross_compiler],
          [AC_CHECK_TARGET_TOOLS(RC, [windres])],
          [AC_CHECK_TOOLS(RC, [windres])])])],
      [AS_IF([test x"$with_flexdll" != 'x'],
        [AC_MSG_RESULT([requested but not supported])
        AC_MSG_ERROR([exiting])])])])

  AS_CASE([$target],
    [*-*-cygwin|*-w64-mingw32*|*-pc-windows],
      [AC_CHECK_PROG([flexlink],[flexlink],[flexlink])])

  AS_IF([test -n "$flexlink" && test -z "$flexdll_source_dir"],[
    OCAML_TEST_FLEXLINK([$flexlink], [$flexdll_chain],
                        [$internal_cppflags], [$host])

    # When building on Cygwin/MSYS2, flexlink may be a shell script which
    # then cannot be executed by ocamlc/ocamlopt. Having located flexlink,
    # ensure it can be executed from a native Windows process. The check
    # is only necessary when cross-compiling.
    AS_IF([test x"$build" != x"$host"],[
      AS_IF([$cygwin_build_env],
        [flexlink_where="$(cmd /c "$flexlink" -where 2>/dev/null)"
        AS_IF([test -z "$flexlink_where"],
          [AC_MSG_ERROR(m4_normalize([$flexlink is not executable from a
          native Win32 process]))
        ])
      ])
    ])
  ])

  OCAML_TEST_FLEXDLL_H([$flexdll_source_dir])

  AS_IF([test -n "$flexlink" && test x"$have_flexdll_h" = 'xno'],
    [OCAML_TEST_FLEXLINK_WHERE([$flexlink])
    AS_IF([test "x$have_flexdll_h" = 'xyes'],
      [internal_cppflags="$internal_cppflags -I \"$flexlink_where\""])
  ])
])

AS_CASE([$have_flexdll_h,$supports_shared_libraries,$target],
 [no,true,*-*-cygwin],
   [supports_shared_libraries=false
   AC_MSG_WARN([flexdll.h not found: shared library support disabled.])],
 [no,*,*-w64-mingw32*|no,*,*-pc-windows],
   [AC_MSG_ERROR([flexdll.h is required for native Win32])])

AS_CASE([$flexdll_source_dir,$supports_shared_libraries,$flexlink,$target],
  [,true,,*-*-cygwin],
    [supports_shared_libraries=false
    AC_MSG_WARN([flexlink not found: shared library support disabled.])],
  [,*,,*-w64-mingw32*|,*,,*-pc-windows],
    [AC_MSG_ERROR([flexlink is required for native Win32])])

mkexe_cmd_exp="$CC"

AS_CASE([$ocaml_cc_vendor,$target],
  [*,x86_64-*-darwin*],
    [oc_ldflags='-Wl,-no_compact_unwind';
    AC_DEFINE([HAS_ARCH_CODE32], [1])],
  [*,aarch64-*-darwin*|*,arm64-*-darwin*],
    AC_DEFINE([HAS_ARCH_CODE32], [1]),
  [*,*-*-cygwin],
    [common_cppflags="$common_cppflags -U_WIN32"
    AS_IF([$supports_shared_libraries],
      [mkexe_cmd_exp="flexlink -exe -chain ${flexdll_chain} ${flexlink_flags}"
      mkexe_cmd="flexlink -exe -chain ${flexdll_chain} ${flexlink_flags}"
      mkexe_ldflags_prefix='-link '],
      [mkexe_extra_flags=''
      oc_ldflags='-Wl,--stack,16777216']
    )
    ostype="Cygwin"],
  [*,*-w64-mingw32*],
    [AS_CASE([$target],
      [i686-*-*], [oc_dll_ldflags="-static-libgcc"])
    ostype="Win32"
    toolchain="mingw"
    mkexe_cmd_exp="flexlink -exe -chain ${flexdll_chain} ${flexlink_flags}"
    mkexe_cmd="flexlink -exe -chain ${flexdll_chain} ${flexlink_flags}"
    mkexe_ldflags_prefix='-link '
    oc_exe_ldflags='-municode'
    mkexe_extra_flags="$mkexe_ldflags_prefix$oc_exe_ldflags"
    SO="dll"],
  [*,*-pc-windows],
    [toolchain=msvc
    ostype="Win32"
    mkexe_cmd_exp="flexlink -exe -chain ${flexdll_chain} ${flexlink_flags}"
    mkexe_cmd="flexlink -exe -chain ${flexdll_chain} ${flexlink_flags}"
    mkexe_ldflags_prefix='-link '
    mkexe_via_cc_ldflags_prefix='/link '
    oc_exe_ldflags='/ENTRY:wmainCRTStartup'
    mkexe_extra_flags="$mkexe_ldflags_prefix$oc_exe_ldflags"
    mkexedebugflag=''],
  [*,x86_64-*-linux*],
    AC_DEFINE([HAS_ARCH_CODE32], [1]),
  [xlc-*,powerpc-ibm-aix*],
    [oc_ldflags='-brtl -bexpfull'
    AC_DEFINE([HAS_ARCH_CODE32], [1])],
  [gcc-*,powerpc-*-linux*],
    [oc_ldflags="-mbss-plt"],
  [*,*-*-none|*,*-*-elf*],
    [ostype="None"])

# How to build sak

AS_IF([test x"$build" = x"$target" -o x"$target_runnable" = xtrue],
  [AS_CASE([$target],
    [*-pc-windows],
      [SAK_BUILD=m4_normalize([
        "\$(CC) \$(OC_CFLAGS) \$(CFLAGS) \$(OC_CPPFLAGS) \$(CPPFLAGS) \$(2)
        /link /out:\$(1) $oc_exe_ldflags \$(OC_LDFLAGS) \$(LDFLAGS)"])],
    [SAK_BUILD=m4_normalize([
      '$(MKEXE_VIA_CC) $(OC_CFLAGS) $(CFLAGS) $(OC_CPPFLAGS) $(CPPFLAGS)'])])
  SAK="\$(ROOTDIR)/runtime/sak${EXEEXT}"],
  [AC_MSG_NOTICE([detecting the C toolchain for build])
  AX_PROG_CC_FOR_BUILD
  # Note that *-pc-windows is not supported for _build_ so we can use '-o'
  SAK_BUILD=m4_normalize(["$CC_FOR_BUILD $LDFLAGS_FOR_BUILD -o \$(1) \$(2)
    $CFLAGS_FOR_BUILD $CPPFLAGS_FOR_BUILD"])
  SAK="\$(ROOTDIR)/runtime/sak${BUILD_EXEEXT}"])

# sak command to use to encode C literal strings

AS_CASE([$target],
  [*-w64-mingw32*|*-pc-windows],
    [encode_C_literal="encode-C-utf16-literal"],
  [encode_C_literal="encode-C-utf8-literal"])

## Program to use to install files
AC_PROG_INSTALL

# Checks for libraries

## Mathematical library
AC_SEARCH_LIBS([cos], [m],
  [AS_CASE([$ac_cv_search_cos],
    [no], [AC_MSG_ERROR([Could not locate C math functions])],
    ['none required'], [mathlib=""],
    [mathlib="$ac_cv_search_cos"])])

# Checks for header files

AC_CHECK_HEADER([libgen.h],[AC_DEFINE([HAS_LIBGEN_H], [1])])
AC_CHECK_HEADER([pthread_np.h],[AC_DEFINE([HAS_PTHREAD_NP_H], [1])])
AC_CHECK_HEADER([dirent.h], [AC_DEFINE([HAS_DIRENT], [1])], [],
  [#include <sys/types.h>])

AC_CHECK_HEADER([sys/select.h], [AC_DEFINE([HAS_SYS_SELECT_H], [1])], [],
  [#include <sys/types.h>])

AC_CHECK_HEADER([sys/mman.h], [AC_DEFINE([HAS_SYS_MMAN_H], [1])])

AS_CASE([$target],
  [*-*-linux*],
    [AC_CHECK_HEADER([linux/futex.h], [AC_DEFINE([HAS_LINUX_FUTEX_H])])])

# Checks for types

## off_t
AC_TYPE_OFF_T

# Checks for structures

# Checks for compiler characteristics

AC_CHECK_SIZEOF(int)
AC_CHECK_SIZEOF(long)
AC_CHECK_SIZEOF(long *)
AC_CHECK_SIZEOF(short)
AC_CHECK_SIZEOF(long long)

AS_IF(
  [test "x$ac_cv_sizeof_long_p" = "x4" ],
    [bits=32; arch64=false],
  [test "x$ac_cv_sizeof_long_p" = "x8" ],
    [bits=64; arch64=true
    AC_DEFINE([ARCH_SIXTYFOUR], [1])],
  [AC_MSG_ERROR([Neither 32 nor 64 bits architecture.])]
)

AS_IF([test "x$ac_cv_sizeof_int" != "x4" && test "x$ac_cv_sizeof_long" != "x4" \
       && test "x$ac_cv_sizeof_short" != "x4"],
  [AC_MSG_ERROR([Sorry, we can't find a 32-bit integer type.])]
)

AS_IF(
  [test "x$ac_cv_sizeof_long" != "x8" &&
   test "x$ac_cv_sizeof_long_long" != "x8"],
  [AC_MSG_ERROR([Sorry, we can't find a 64-bit integer type.])]
)

AC_DEFINE_UNQUOTED([SIZEOF_PTR], [$ac_cv_sizeof_long_p])
AC_DEFINE_UNQUOTED([SIZEOF_LONGLONG], [$ac_cv_sizeof_long_long])

AC_MSG_NOTICE([Target is a $bits bits architecture])

AC_C_BIGENDIAN(
  [
    AC_DEFINE([ARCH_BIG_ENDIAN], [1])
    [endianness="be"]
  ],
  [endianness="le"],
  [AC_MSG_ERROR([could not determine endianness.])],
  [AC_MSG_ERROR([unable to handle universal endianness])]
)

AC_CHECK_ALIGNOF([double])
AC_CHECK_ALIGNOF([long])
AC_CHECK_ALIGNOF([long long])

align_double=false
align_int64=false

AS_IF([! $arch64],
  [AS_CASE([$target_cpu],
    [i686], [],
    [AS_IF([test "$ac_cv_alignof_double" -gt 4],
      [align_double=true
       AC_DEFINE([ARCH_ALIGN_DOUBLE], [1])])
     AS_IF([test "x$ac_cv_sizeof_long" = "x8" &&
            test "$ac_cv_alignof_long" -gt 4],
      [align_int64=true
       AC_DEFINE([ARCH_ALIGN_INT64], [1])],
      [AS_IF([test "x$ac_cv_sizeof_long_long" = "x8" &&
              test "$ac_cv_alignof_long_long" -gt 4],
      [align_int64=true
       AC_DEFINE([ARCH_ALIGN_INT64], [1])])])
    ])])

AC_CHECK_TYPES([max_align_t], [], [], [[#include <stddef.h>]])

# Atomics library

AS_IF([! $arch64],
  [AS_CASE([$ocaml_cc_vendor],
    [gcc-*], [cclibs="$cclibs -latomic"])])

# Support for C11 atomic types

OCAML_CC_C11_ATOMIC_CFLAGS([$cclibs])

# Full support for thread local storage
# macOS and MinGW-w64 have problems with thread local storage accessed from DLLs

AS_CASE([$target],
  [*-apple-darwin*|*-w64-mingw32*|*-pc-windows], [],
  [AC_DEFINE([HAS_FULL_THREAD_VARIABLES], [1])]
)

# Shared library support

sharedlib_cflags=''
mkdll='shared-libs-not-available'
mkdll_exp='shared-libs-not-available'
rpath=''
mksharedlibrpath=''
natdynlinkopts=""

AS_IF([test x"$enable_shared" != "xno"],
  [mkdll=''
  AS_CASE([$target],
    [x86_64-apple-darwin*],
      [mkdll_flags=\
'-shared -undefined dynamic_lookup -Wl,-no_compact_unwind -Wl,-w'
      supports_shared_libraries=true],
    [aarch64-apple-darwin*|arm64-apple-darwin*],
      [mkdll_flags='-shared -undefined dynamic_lookup -Wl,-w'
      supports_shared_libraries=true],
    [*-w64-mingw32*|*-pc-windows|*-*-cygwin],
      [mkdll_flags="-chain ${flexdll_chain} ${flexlink_flags}"
      mkdll_exp="flexlink ${mkdll_flags}"
      mkdll="flexlink ${mkdll_flags}"
      mkmaindll_exp="flexlink -maindll ${mkdll_flags}"
      mkmaindll="flexlink -maindll ${mkdll_flags}"],
    [powerpc-ibm-aix*],
      [AS_CASE([$ocaml_cc_vendor],
        [xlc*],
          [mkdll_flags='-qmkshrobj -G'
          supports_shared_libraries=true])],
    [*-*-solaris*],
      [sharedlib_cflags="-fPIC"
      mkdll_flags='-shared'
      rpath="-Wl,-rpath,"
      mksharedlibrpath="-Wl,-rpath,"
      supports_shared_libraries=true],
    [[*-*-linux*|*-*-freebsd[3-9]*|*-*-freebsd[1-9][0-9]*\
    |*-*-openbsd*|*-*-netbsd*|*-*-dragonfly*|*-*-gnu*|*-*-haiku*]],
      [sharedlib_cflags="-fPIC"
       AS_CASE([$ocaml_cc_vendor,$target],
         [gcc-*,powerpc-*-linux*],
           [mkdll_flags='-shared -mbss-plt'],
         [[*,i[3456]86-*]],
           # Disable DT_TEXTREL warnings on Linux and BSD i386
           # See https://github.com/ocaml/ocaml/issues/9800
           [mkdll_flags='-shared -Wl,-z,notext'],
         [mkdll_flags='-shared'])
       AS_CASE([$target],
         [[*-*-openbsd7.[3-9]|*-*-openbsd[89].*]],
           [mkdll_flags="${mkdll_flags} -Wl,--no-execute-only"])
      oc_ldflags="$oc_ldflags -Wl,-E"
      rpath="-Wl,-rpath,"
      mksharedlibrpath="-Wl,-rpath,"
      natdynlinkopts="-Wl,-E"
      supports_shared_libraries=true],
      [mkdll='shared-libs-not-available'])
  AS_IF([test -z "$mkdll"],
    [mkdll="\$(CC) $mkdll_flags"
    mkdll_exp="$CC $mkdll_flags"])])

AS_IF([test -z "$mkmaindll"],
  [mkmaindll_exp="$mkdll_exp"
  mkmaindll="$mkdll"])

# Make sure code sections in OCaml-generated executables are readable
# (required for marshaling of function closures)

AS_CASE([$target],
  [[*-*-openbsd7.[3-9]|*-*-openbsd[89].*]],
    [oc_ldflags="$oc_ldflags -Wl,--no-execute-only"
     natdynlinkopts="$natdynlinkopts -Wl,--no-execute-only"])

# Disable control flow integrity

AS_CASE([$target],
  [[*-*-openbsd7.[4-9]|*-*-openbsd[89].*]],
    [oc_ldflags="$oc_ldflags -Wl,-z,nobtcfi"
     natdynlinkopts="$natdynlinkopts -Wl,-z,nobtcfi"])


# Configure native dynlink

natdynlink=false

AS_IF([test x"$supports_shared_libraries" = 'xtrue'],
  [AS_CASE(["$target"],
    [*-*-cygwin], [natdynlink=true],
    [*-w64-mingw32*], [natdynlink=true],
    [*-pc-windows], [natdynlink=true],
    [[i[3456]86-*-linux*]], [natdynlink=true],
    [[x86_64-*-linux*]], [natdynlink=true],
    [arm64-*-darwin*], [natdynlink=true],
    [aarch64-*-darwin*], [natdynlink=true],
    [x86_64-*-darwin*], [natdynlink=true],
    [s390x*-*-linux*], [natdynlink=true],
    [powerpc*-*-linux*], [natdynlink=true],
    [powerpc*-*-freebsd*], [natdynlink=true],
    [x86_64-*-solaris*], [natdynlink=true],
    [i686-*-kfreebsd*], [natdynlink=true],
    [x86_64-*-kfreebsd*], [natdynlink=true],
    [x86_64-*-dragonfly*], [natdynlink=true],
    [[i[3456]86-*-freebsd*]], [natdynlink=true],
    [x86_64-*-freebsd*], [natdynlink=true],
    [[i[3456]86-*-openbsd*]], [natdynlink=true],
    [x86_64-*-openbsd*], [natdynlink=true],
    [[i[3456]86-*-netbsd*]], [natdynlink=true],
    [x86_64-*-netbsd*], [natdynlink=true],
    [[i[3456]86-*-haiku*]], [natdynlink=true],
    [x86_64-*-haiku*], [natdynlink=true],
    [arm*-*-linux*], [natdynlink=true],
    [arm*-*-freebsd*], [natdynlink=true],
    [earm*-*-netbsd*], [natdynlink=true],
    [aarch64-*-linux*], [natdynlink=true],
    [aarch64-*-freebsd*], [natdynlink=true],
    [aarch64-*-openbsd*], [natdynlink=true],
    [aarch64-*-netbsd*], [natdynlink=true],
    [riscv*-*-linux*], [natdynlink=true],
    [[i[3456]86-*-gnu*]], [natdynlink=true],
    [x86_64-*-gnu*], [natdynlink=true])])

# Try to work around the Skylake/Kaby Lake processor bug.
AS_CASE(["$ocaml_cc_vendor,$target"],
  [*gcc*,x86_64-*|*gcc*,i686-*],
    [AX_CHECK_COMPILE_FLAG([-fno-tree-vrp],
      [internal_cflags="$internal_cflags -fno-tree-vrp"], [],
      [$warn_error_flag])])

## Check whether __attribute__((optimize("tree-vectorize")))) is supported
OCAML_CC_SUPPORTS_TREE_VECTORIZE

# Check whether the C compiler supports the labels as values extension.
OCAML_CC_SUPPORTS_LABELS_AS_VALUES

# Configure the native-code compiler

arch=none
model=default
system=unknown

# In all the cases below, if $arch is set so then so too must $system,
# preserving $arch = 'none' <=> $system = 'unknown'
has_native_backend=no
native_ldflags=""
AS_CASE([$target],
  [[i[3456]86-*-linux*]],
    [arch=i386; system=linux],
  [[i[3456]86-*-freebsd*]],
    [arch=i386; system=freebsd],
  [[i[3456]86-*-netbsd*]],
    [arch=i386; system=netbsd],
  [[i[3456]86-*-openbsd*]],
    [arch=i386; system=openbsd],
  [[i[3456]86-*-haiku*]],
    [arch=i386; system=beos],
  [[i[3456]86-w64-mingw32*]],
    [arch=i386; system=mingw],
  [[i[3456]86-*-gnu*]],
    [arch=i386; system=gnu],
  [i686-pc-windows],
    [arch=i386; system=win32],
  [x86_64-pc-windows],
    [has_native_backend=yes; arch=amd64; system=win64],
  [[powerpc64le*-*-linux*]],
    [has_native_backend=yes; arch=power; model=ppc64le; system=linux],
  [[powerpc64*-*-linux-musl*]],
    [has_native_backend=yes; arch=power; model=ppc64; system=linux],
  [[powerpc64*-*-linux*]],
    [arch=power; model=ppc64; system=linux],
  [[powerpc64le*-*-freebsd*]],
    [has_native_backend=yes; arch=power; model=ppc64le; system=freebsd],
  [[powerpc64*-*-freebsd*]],
    [has_native_backend=yes; arch=power; model=ppc64; system=freebsd],
  [[s390x*-*-linux*]],
    [has_native_backend=yes; arch=s390x; model=z10; system=linux],
  # expected to match "gnueabihf" as well as "musleabihf"
  [armv6*-*-linux-*eabihf],
    [arch=arm; model=armv6; system=linux],
  [armv7*-*-linux-*eabihf],
    [arch=arm; model=armv7; system=linux],
  [armv8*-*-linux-*eabihf],
    [arch=arm; model=armv8; system=linux],
  [armv8*-*-linux-*eabi],
    [arch=arm; model=armv8; system=linux],
  [armv7*-*-linux-*eabi],
    [arch=arm; model=armv7; system=linux],
  [armv6t2*-*-linux-*eabi],
    [arch=arm; model=armv6t2; system=linux],
  [armv6*-*-linux-*eabi],
    [arch=arm; model=armv6; system=linux],
  [armv6*-*-freebsd*],
    [arch=arm; model=armv6; system=freebsd],
  [earmv6*-*-netbsd*],
    [arch=arm; model=armv6; system=netbsd],
  [earmv7*-*-netbsd*],
    [arch=arm; model=armv7; system=netbsd],
  [armv5te*-*-linux-*eabi],
    [arch=arm; model=armv5te; system=linux],
  [armv5*-*-linux-*eabi],
    [arch=arm; model=armv5; system=linux],
  [arm*-*-linux-*eabihf],
    [arch=arm; system=linux],
  [arm*-*-linux-*eabi],
    [arch=arm; system=linux],
  [arm*-*-openbsd*],
    [arch=arm; system=openbsd],
  [zaurus*-*-openbsd*],
    [arch=arm; system=openbsd],
  [x86_64-*-linux*],
    [has_native_backend=yes; arch=amd64; system=linux],
  [x86_64-*-dragonfly*],
    [has_native_backend=yes; arch=amd64; system=dragonfly],
  [x86_64-*-solaris*],
    [has_native_backend=yes; arch=amd64; system=solaris],
  [x86_64-*-freebsd*],
    [has_native_backend=yes; arch=amd64; system=freebsd],
  [x86_64-*-netbsd*],
    [has_native_backend=yes; arch=amd64; system=netbsd],
  [x86_64-*-openbsd*],
    [has_native_backend=yes; arch=amd64; system=openbsd],
  [x86_64-*-haiku*],
    [has_native_backend=yes; arch=amd64; system=beos],
  [arm64-*-darwin*],
    [has_native_backend=yes; arch=arm64; system=macosx],
  [aarch64-*-darwin*],
    [has_native_backend=yes; arch=arm64; system=macosx],
  [x86_64-*-darwin*],
    [has_native_backend=yes; arch=amd64; system=macosx],
  [x86_64-w64-mingw32*],
    [has_native_backend=yes; arch=amd64; system=mingw64],
  [aarch64-*-linux*],
    [AS_IF([$arch64],
       [has_native_backend=yes; arch=arm64; system=linux],
       [arch=arm; model=armv8; system=linux])],
  [aarch64-*-freebsd*],
    [has_native_backend=yes; arch=arm64; system=freebsd],
  [aarch64-*-openbsd*],
    [has_native_backend=yes; arch=arm64; system=openbsd],
  [aarch64-*-netbsd*],
    [has_native_backend=yes; arch=arm64; system=netbsd],
  [x86_64-*-cygwin],
    [has_native_backend=yes; arch=amd64; system=cygwin],
  [riscv64-*-linux*],
    [has_native_backend=yes; arch=riscv; model=riscv64; system=linux],
  [*-*-linux*],
    [system=linux],
  [x86_64-*-gnu*],
    [has_native_backend=yes; arch=amd64; system=gnu],
  [aarch64-*-none|arm64-*-none|aarch64-*-elf*|arm64-*-elf*],
    [has_native_backend=yes; arch=arm64; system=none],
  [powerpc64le*-*-none|powerpc64le*-*-elf*],
    [has_native_backend=yes; arch=power; model=ppc64le; system=none],
  [powerpc64*-*-none|powerpc64*-*-elf*],
    [has_native_backend=yes; arch=power; model=ppc64; system=none],
  [riscv64-*-none|riscv64-*-elf*],
    [has_native_backend=yes; arch=riscv; model=riscv64; system=none],
  [s390x*-*-none|s390x*-*-elf*],
    [has_native_backend=yes; arch=s390x; model=z10; system=none],
  [x86_64-*-none|x86_64-*-elf*],
    [has_native_backend=yes; arch=amd64; system=none]
)

# On arm64, choose how the multicore memory-model barrier that precedes a
# non-initializing store to a mutable field/element is emitted (see
# https://github.com/ocaml/ocaml/issues/13262).  The default is a
# store-release (stlr).  If FEAT_LRCPC2 is available we use stlur (a
# store-release with an unscaled offset, saving an address computation).  A
# few old cores (Cortex-A53/-A57/-A72/-A73) are slower with a release store,
# so we keep the dmb ishld; str barrier on them.  This is a build-host
# heuristic (like the arm32 arch/fpu default) and can be overridden with
# ocamlopt's -flrcpc2 / -fno-lrcpc2 / -fbarrier-store / -fstore-release.
AS_IF([test x"$arch" = "xarm64"],
  [AC_MSG_CHECKING([arm64 store for the assignment memory barrier])
   AC_RUN_IFELSE(
     [AC_LANG_PROGRAM([], [[
        volatile long dst = 0;
        long src = 1;
        __asm__ __volatile__(".arch armv8.4-a\n\tstlur %0, [%1, #0]"
          : : "r" (src), "r" (&dst) : "memory");
        return dst == 1 ? 0 : 1;
      ]])],
     [model=lrcpc2; ocaml_arm64_store="stlur (FEAT_LRCPC2)"],
     [AS_IF(
        [test -r /proc/cpuinfo &&
         grep -Eq 'CPU part.*(0xd03|0xd04|0xd07|0xd08|0xd09)' /proc/cpuinfo],
        [model=arm64_barrier; ocaml_arm64_store="dmb ishld; str (old core)"],
        [ocaml_arm64_store="stlr (store-release)"])],
     [ocaml_arm64_store="stlr (store-release, cross-compiling)"])
   AC_MSG_RESULT([$ocaml_arm64_store])])

AS_CASE([$with_target_features],
  [no],[target_features=''],
  [yes|''],[target_features=detect],
  [target_features="$with_target_features"])

# Pick the instruction set extensions ocamlopt uses by default. A native
# build runs the instruction, which checks the CPU, that the OS saves the
# AVX state, and that the assembler knows the mnemonic, all in one go. A
# cross build, or one whose CFLAGS already name a target, asks the C
# compiler's predefined macros instead. vfmadd213sd computes
# dst = src2 * dst + src3, so the run probe should give 2 * 3 + 1.
AS_IF([test x"$target_features" = xdetect],
  [target_features=''
  AS_IF([test x"$arch" = xamd64],
    [AC_MSG_CHECKING([whether ocamlopt can use FMA3 by default])
    AS_CASE(["$CC $CFLAGS $CPPFLAGS"],
      [*-march=*|*-mfma*|*-mno-fma*|*-mno-avx*|*/arch:*|*-arch:*],
        [ocaml_amd64_fma_probe=compile],
      [ocaml_amd64_fma_probe=run])
    AS_IF([test x"$ocaml_amd64_fma_probe" = xrun],
      [AC_RUN_IFELSE(
        [AC_LANG_PROGRAM([[
#if defined(_MSC_VER) && !defined(__clang__)
#include <immintrin.h>
#endif
          ]], [[
          volatile double x = 2.0, y = 3.0, z = 1.0;
#if defined(_MSC_VER) && !defined(__clang__)
          double r = _mm_cvtsd_f64(
            _mm_fmadd_sd(_mm_set_sd(x), _mm_set_sd(y), _mm_set_sd(z)));
#else
          double r = x, b = y, c = z;
          __asm__ __volatile__("vfmadd213sd %2, %1, %0"
            : "+x" (r) : "x" (b), "x" (c));
#endif
          return r == 7.0 ? 0 : 1;
        ]])],
        [ocaml_amd64_fma=yes],
        [ocaml_amd64_fma=no],
        [ocaml_amd64_fma_probe=compile])])
    AS_IF([test x"$ocaml_amd64_fma_probe" = xcompile],
      [AC_COMPILE_IFELSE(
        [AC_LANG_PROGRAM([[
#if !(defined(__FMA__) || (defined(_MSC_VER) && defined(__AVX2__)))
#error FMA3 is not enabled
#endif
          ]], [])],
        [ocaml_amd64_fma=yes],
        [ocaml_amd64_fma=no])])
    AS_IF([test x"$ocaml_amd64_fma" = xyes],
      [target_features="${target_features:+$target_features,}fma"])
    AC_MSG_RESULT([$ocaml_amd64_fma])])])

# On arm64, detect whether the C compiler lowers atomic read-modify-writes to
# libgcc's outline-atomics trampolines (__aarch64_{swp,cas,ldadd}*), the default
# on aarch64 Linux.  runtime/memory.c uses this to skip its memory-model fences
# after a HWCAP_ATOMICS check (see its Note [MM]).  We inspect the generated
# assembly rather than assume a default, so -mno-outline-atomics leaves the
# fences in place.
AS_IF([test x"$arch" = "xarm64"],
  [AC_MSG_CHECKING([whether atomic read-modify-writes use outline atomics])
   AC_LANG_CONFTEST([AC_LANG_SOURCE([[
     #include <stdatomic.h>
     long ex(_Atomic long *p, long v) { return atomic_exchange(p, v); }
     int cas(_Atomic long *p, long o, long n)
     { return atomic_compare_exchange_strong(p, &o, n); }
     long fa(_Atomic long *p, long v) { return atomic_fetch_add(p, v); }
   ]])])
   AS_IF(
     [$CC $CFLAGS $CPPFLAGS -S -o conftest.s conftest.$ac_ext >/dev/null 2>&1 &&
      grep -q '__aarch64_swp' conftest.s &&
      grep -q '__aarch64_cas' conftest.s &&
      grep -q '__aarch64_ldadd' conftest.s],
     [AC_DEFINE([HAS_OUTLINE_ATOMICS], [1])
      AC_MSG_RESULT([yes])],
     [AC_MSG_RESULT([no])])
   rm -f conftest.s conftest.$ac_ext])

AS_CASE([$arch],
  [amd64],
    [arch_specific_SOURCES='$(intel_SOURCES)'],
  [arch_specific_SOURCES=''])

native_cflags=''
oc_native_cflags=''
oc_native_cppflags="-DNATIVE_CODE\
 -DTARGET_${arch} -DMODEL_${model} -DSYS_${system}"
AS_CASE([$ccomp_type],
  [msvc],
    [runtime_asm_objects=${arch}nt.${OBJEXT}],
  [runtime_asm_objects=${arch}.${OBJEXT}])

AS_CASE([$enable_native_compiler,$has_native_backend],
  [no,*],
    [native_compiler=false
    AC_MSG_NOTICE([the native compiler is disabled])],
  [yes,no],
    [AC_MSG_ERROR([the native compiler is not supported on this platform], 69)],
  [*,no],
    [native_compiler=false
    AC_MSG_NOTICE([the native compiler is not supported on this platform])],
  [native_compiler=true])

AS_IF([$native_compiler],
  [default_build_target=world.opt],
  [default_build_target=world])

AS_IF([! $native_compiler], [natdynlink=false])

AS_IF([$natdynlink], [cmxs="cmxs"], [cmxs="cmx"])
AS_IF([$natdynlink],
  [natdynlink_archive="dynlink.cmxa"],
  [natdynlink_archive=""])

AS_CASE([$enable_native_toplevel,$natdynlink],
  [yes,false],
    [AC_MSG_ERROR(m4_normalize([
      The native toplevel requires native dynlink support]))],
  [yes,*],
    [install_ocamlnat=true],
  [install_ocamlnat=false])

AC_DEFINE_UNQUOTED([OCAML_OS_TYPE], ["$ostype"])
target_os_type="$ostype"

AS_IF([$cross_compiler],
  [AC_CHECK_TARGET_TOOL([DIRECT_LD],[ld],[false])],
  [AC_CHECK_TOOL([DIRECT_LD],[ld])])
AS_IF([test -z "$PARTIALLD"],
  [AS_CASE(["$target,$ocaml_cc_vendor"],
    [x86_64-*-darwin*,gcc-*], [PACKLD_FLAGS=' -arch x86_64'],
    [powerpc64le*-*-linux*,gcc-*], [PACKLD_FLAGS=' -m elf64lppc'],
    [powerpc*-*-linux*,gcc-*],
       [AS_IF([$arch64],
              [PACKLD_FLAGS=' -m elf64ppc'],
              [PACKLD_FLAGS=' -m elf32ppclinux'])],
    [PACKLD_FLAGS=''])
  # The string for PACKLD must be capable of being concatenated with the
  # output filename. Don't assume that all C compilers understand GNU -ofoo
  # form, so ensure that the definition includes a space at the end (which is
  # achieved using the $(EMPTY) expansion trick in Makefile.config.in).
  AS_CASE(["$ocaml_cc_vendor"],
    [msvc-*],
      # For the Microsoft C compiler there must be no space at the end of the
      # string.
      [PACKLD="link -lib -nologo $machine -out:"],
    [PACKLD="$DIRECT_LD -r$PACKLD_FLAGS -o "])],
  [PACKLD="$PARTIALLD -o "])

# Disable PIE at link time when ocamlopt does not produce position-independent
# code and the system produces PIE executables by default and demands PIC
# object files to do so.
# This issue does not affect amd64 (x86_64), aarch64 (arm64)
# and s390x (Z systems), since ocamlopt produces PIC object files by default.
# Currently the problem is known for Alpine Linux on other platforms
# (issue #7562), and probably affects all Linux distributions that use
# the musl standard library and dynamic loader.
# Other systems have PIE by default but can cope with non-PIC object files,
# e.g. Ubuntu >= 17.10 for i386, which uses the glibc dynamic loader.

AS_CASE([$arch],
  [amd64|arm64|s390x|none],
    # ocamlopt generates PIC code or doesn't generate code at all
    [],
  [AS_CASE([$target],
    # expected to match "*-linux-musl" as well as "*-linux-musleabi*"
    [*-linux-musl*],
      # Alpine and other musl-based Linux distributions
      [common_cflags="-no-pie $common_cflags"])])

# Assembler

AS_IF([test -n "$target_alias"],
  [toolpref="${target_alias}-"
  as_target="$target"
  as_cpu="$target_cpu"],
  [AS_IF([test -n "$host_alias"],
    [toolpref="${host_alias}-"
    as_target="$host"
    as_cpu="$host_cpu"],
    [toolpref=""
    as_target="$build"
    as_cpu="$build_cpu"])])

# Finding the assembler
# The OCaml build system distinguishes two different assemblers:
# 1. AS, used to assemble the code generated by the ocamlopt native compiler
# 2. ASPP, to assemble other assembly files that may require preprocessing
# In general, "$CC -c" is used as a default value for both AS and ASPP.
# On a few platforms (Windows) both values are overridden.
# On other platforms, (Linux with GCC) the assembler AS is called directly
# to avoiding forking a C compiler process for each compilation by ocamlopt.
# Both AS and ASPP can be overridden by the user.

as_is_cc=true
default_as=''

AS_CASE([$as_target,$ocaml_cc_vendor],
  [*-*-linux*,gcc-*],
    [AS_CASE([$as_cpu],
      [x86_64|arm*|aarch64*|i[[3-6]]86],
        [default_as="${toolpref}as"
        as_is_cc=false])],
  [*-*-cygwin,gcc-*],
    [default_as="${toolpref}as"
    as_is_cc=false],
  [i686-pc-windows,*],
    [default_as="ml -nologo -coff -Cp -c -Fo"
    default_aspp="$default_as"
    as_is_cc=false],
  [x86_64-pc-windows,*],
    [default_as="ml64 -nologo -Cp -c -Fo"
    default_aspp="$default_as"
    as_is_cc=false])

AS_IF([test -z "$default_as"],[default_as="$CC -c"])
AS_IF([test -z "$default_aspp"],[default_aspp="$CC -c"])

AS_IF([test "$with_pic"],
  [fpic=true
  AC_DEFINE([CAML_WITH_FPIC], [1])
  internal_cflags="$internal_cflags $sharedlib_cflags"
  default_aspp="$default_aspp $sharedlib_cflags"],
  [fpic=false])

AS_IF([test -z "$AS"], [AS="$default_as"])

AS_IF([test -z "$ASPP"], [ASPP="$default_aspp"])

AS_CASE([$ocaml_cc_vendor],
  [clang-*],
    [AC_MSG_CHECKING([DWARF version of $AS])
    m4_normalize([asm_dwarf_version="$(\
      $AS -### -g -c -x c /dev/null -o /dev/null 2>&1
        | sed -ne "s/.*dwarf-version=\([0-9]*\).*/Some \1/p")"])
    AC_MSG_RESULT([$asm_dwarf_version])
    test -n "$asm_dwarf_version" || asm_dwarf_version='None'],
  [asm_dwarf_version='None'])

# Utilities
AC_CHECK_PROG([rlwrap],[rlwrap],[rlwrap])
AS_CASE([$rlwrap,$system],
  [rlwrap,win*|rlwrap,mingw*],
    [AC_MSG_NOTICE([rlwrap doesn't work with native win32 - disabling])
     rlwrap=''])

# Checks for library functions

## Check the semantics of signal handlers
OCAML_SIGNAL_HANDLERS_SEMANTICS

## Check for C99 float ops

has_c99_float_ops=true
AC_CHECK_FUNCS(m4_normalize([expm1 log1p hypot fma exp2 log2 cbrt acosh asinh
  atanh erf erfc trunc round copysign]), [], [has_c99_float_ops=false])

AS_IF([$has_c99_float_ops],
  [AC_DEFINE([HAS_C99_FLOAT_OPS], [1])
  # Check whether round works (known bug in mingw-w64)
  OCAML_C99_CHECK_ROUND
  # Check whether fma works (regressed in mingw-w64 8.0.0; and present but
  # unimplemented in Cygwin64)
  OCAML_C99_CHECK_FMA],
  [AS_IF([test x"$enable_imprecise_c99_float_ops" != "xyes" ],
    [AC_MSG_ERROR(m4_normalize([C99 float ops unavailable, enable replacements
    with --enable-imprecise-c99-float-ops]))])])

## getentropy
AC_CHECK_FUNC([getentropy], [AC_DEFINE([HAS_GETENTROPY], [1])])

## getrusage
AC_CHECK_FUNC([getrusage], [AC_DEFINE([HAS_GETRUSAGE], [1])])

## times
AC_CHECK_FUNC([times], [AC_DEFINE([HAS_TIMES], [1])])

## strlcpy
AC_CHECK_FUNC([strlcpy], [AC_DEFINE([HAS_STRLCPY], [1])])

## secure_getenv and __secure_getenv

saved_CPPFLAGS="$CPPFLAGS"
CPPFLAGS="-D_GNU_SOURCE $CPPFLAGS"

AC_CHECK_FUNC([secure_getenv],
  [AC_DEFINE([HAS_SECURE_GETENV], [1])],
  [AC_CHECK_FUNC([__secure_getenv], [AC_DEFINE([HAS___SECURE_GETENV], [1])])])

CPPFLAGS="$saved_CPPFLAGS"

## issetugid

AC_CHECK_FUNC([issetugid], [AC_DEFINE([HAS_ISSETUGID], [1])])

## Checking for monotonic clock source
## On Windows MSVC, QueryPerformanceCounter and QueryPerformanceFrequency
## are always available.
## On Unix platforms, we check for the appropriate POSIX feature-test macros.
## On MacOS clock_gettime's CLOCK_MONOTONIC flag is not actually monotonic.

AS_CASE([$target],
  [*-pc-windows],
    [has_monotonic_clock=true],
  [*-apple-darwin*], [
    AC_CHECK_FUNCS([clock_gettime_nsec_np],
      [
        has_monotonic_clock=true
        AC_DEFINE([HAS_CLOCK_GETTIME_NSEC_NP], [1])
      ],
      [has_monotonic_clock=false])],
  [AC_PREPROC_IFELSE([AC_LANG_PROGRAM([[
    #include <unistd.h>
    #include <time.h>
    #if !(defined(_POSIX_TIMERS) && defined(_POSIX_MONOTONIC_CLOCK)   \
       && _POSIX_MONOTONIC_CLOCK != (-1))
      #error "no monotonic clock source"
    #endif
    ]])],
    [
      has_monotonic_clock=true
      AC_DEFINE([HAS_POSIX_MONOTONIC_CLOCK], [1])
    ],
    [has_monotonic_clock=false])
  ]
)

# The instrumented runtime can only be built if the proper clock source is
# found.
AS_IF([test "x$enable_instrumented_runtime" = "xyes" ],
  [
    AS_CASE([$target],
    [sparc-sun-solaris*],
      [instrumented_runtime=false],
    [*-pc-windows],
      [instrumented_runtime=true],
    [*-apple-darwin*], [
      AS_IF([$has_monotonic_clock],
        [instrumented_runtime=true],
        [AC_MSG_ERROR(m4_normalize([Instrumented runtime support requested
          but no proper monotonic clock source was found.]))]
    )],
    [AC_SEARCH_LIBS([clock_gettime], [rt],
      [has_clock_gettime=true],
      [has_clock_gettime=false])
      AS_IF([$has_clock_gettime],
        [AS_IF([$has_monotonic_clock],
           [instrumented_runtime=true
           AS_IF([test "x$ac_cv_search_clock_gettime" = "xnone required"],
             [instrumented_runtime_libs=""],
             [instrumented_runtime_libs=$ac_cv_search_clock_gettime])],
           [AC_MSG_ERROR(m4_normalize([Instrumented runtime support requested
             but no proper monotonic clock source was found.]))]
           )],
        [AC_MSG_ERROR(m4_normalize([Instrumented runtime support requested
          but clock_gettime is missing.]))]
      )])
    ]
)

# ThreadSanitizer support is currently only available for Linux/FreeBSD/macOS
# on amd64, Linux/macOS on arm64 and Linux on POWER and riscv64.
AS_IF([test "x$enable_tsan" = "xyes" ],
  [AS_CASE(["$arch"],
    [amd64],
      [AS_CASE(["$system"],
        [freebsd|linux|macosx],
        [AS_CASE(["$ocaml_cc_vendor"],
          [gcc-*|clang-*], [tsan=true],
          [AC_MSG_ERROR(m4_normalize([thread sanitizer not supported with
            vendor=$ocaml_cc_vendor"]))]
         )],
        [AC_MSG_ERROR([thread sanitizer not supported on system $system])]
       )],
    [arm64],
      [AS_CASE(["$system"],
        [linux|macosx],
        [AS_CASE(["$ocaml_cc_vendor"],
          [gcc-*|clang-*], [tsan=true],
          [AC_MSG_ERROR(m4_normalize([thread sanitizer not supported with
            vendor=$ocaml_cc_vendor"]))]
         )],
        [AC_MSG_ERROR([thread sanitizer not supported on system $system])]
       )],
    [power],
      [AS_CASE(["$system"],
        [linux],
        [AS_CASE(["$ocaml_cc_vendor"],
          [gcc-*|clang-*], [tsan=true],
          [AC_MSG_ERROR(m4_normalize([thread sanitizer not supported with
            vendor=$ocaml_cc_vendor"]))]
         )],
        [AC_MSG_ERROR([thread sanitizer not supported on system $system])]
       )],
    [riscv],
      [AS_CASE(["$system"],
        [linux],
        [AS_CASE(["$ocaml_cc_vendor"],
          [gcc-*|clang-*], [tsan=true],
          [AC_MSG_ERROR(m4_normalize([thread sanitizer not supported with
            vendor=$ocaml_cc_vendor"]))]
         )],
        [AC_MSG_ERROR([thread sanitizer not supported on system $system])]
       )],
      [AC_MSG_ERROR([thread sanitizer not supported on arch $arch])]
  )],
  [tsan=false])

AS_IF([$tsan],
  [AC_MSG_NOTICE([using thread sanitizer with vendor=$ocaml_cc_vendor])

  # Check for libtsan library files (necessary on some Linux distributions)
  SAVED_LDFLAGS="$LDFLAGS"
  LDFLAGS="$LDFLAGS -fsanitize=thread"
  AC_LINK_IFELSE([AC_LANG_PROGRAM([void __tsan_func_entry(void *retaddr);],
      [__tsan_func_entry((void *)0);])],
    [],
    [AC_MSG_ERROR([libtsan is necessary for TSan but cannot be found.
                   Try installing it on your system.])])
  LDFLAGS="$SAVED_LDFLAGS"

# We use tsan builtins which are internal functions and might not be
# backwards compatible. We explicitly check if the compiler uses the
# same declarations we expect.
# Some tsan builtins like __tsan_func_exit() have either of two
# signatures, void (void) or void (void *) (PR #14082).
# We first do a single check for all builtins for which we expect
# only one signature, then we check builtins for which we expect one
# of multiple signatures and set a preprocessor definition according
# to which one is found.
  AC_CACHE_CHECK([for ThreadSanitizer builtins],
    [ocaml_cv_tsan_builtins],
    [saved_LDFLAGS="$LDFLAGS"
    LDFLAGS="$LDFLAGS -fsanitize=thread $warn_error_flag"
    AC_LINK_IFELSE([AC_LANG_PROGRAM([[
void AnnotateHappensBefore(const char *f, int l, void *addr);
void AnnotateHappensAfter (const char *f, int l, void *addr);
void __tsan_func_entry   (void *);
void __tsan_write8       (void *location);
      ]],[[
  AnnotateHappensBefore(__FILE__, __LINE__, (void*)0);
  AnnotateHappensAfter (__FILE__, __LINE__, (void*)0);
  __tsan_func_entry   ((void*)0);
  __tsan_write8       ((void*)0);
      ]])],
      [ocaml_cv_tsan_builtins=yes],
      [ocaml_cv_tsan_builtins=no])
    LDFLAGS="$saved_LDFLAGS"])

  AS_IF([test "$ocaml_cv_tsan_builtins" = no],
    [AC_MSG_ERROR([libtsan doesn't provide the expected builtins])])

  AC_CACHE_CHECK([how many arguments __tsan_func_exit() takes],
    [ocaml_cv_func_which___tsan_func_exit],
    [saved_LDFLAGS="$LDFLAGS"

    # We need warning flags as using the wrong builtins is often a warning
    LDFLAGS="$LDFLAGS -fsanitize=thread $warn_error_flag"
    AC_LINK_IFELSE([AC_LANG_PROGRAM(
        [[void __tsan_func_exit(void);]],
        [[__tsan_func_exit();]])],
      [ocaml_cv_func_which___tsan_func_exit=void_void],
      # Else branch if the first program fails to link
      [AC_LINK_IFELSE([AC_LANG_PROGRAM(
          [[void __tsan_func_exit(void *);]],
          [[__tsan_func_exit((void *)0);]])],
        [ocaml_cv_func_which___tsan_func_exit=void_void_p],
        [ocaml_cv_func_which___tsan_func_exit=no])])
    LDFLAGS="$saved_LDFLAGS"])

  # Define a C macro based on the detected __tsan_func_exit signature
  AS_CASE([$ocaml_cv_func_which___tsan_func_exit],
    [void_void_p], [AC_DEFINE([HAVE___TSAN_FUNC_EXIT_VOID_VOID_P], [1],
                  [ThreadSanitizer exit function signature: void (void*)])],
    [void_void], [AC_DEFINE([HAVE___TSAN_FUNC_EXIT_VOID_VOID], [1],
                  [ThreadSanitizer exit function signature: void (void)])],
    [AC_MSG_ERROR([libtsan uses an unexpected signature for __tsan_func_exit])])

  AS_CASE([$ocaml_cc_vendor],
    [gcc-[[0123456789]]-*|gcc-10-*|clang-*],
      [],
    [tsan_cflags="$tsan_cflags -Wno-tsan"])
  AS_CASE([$ocaml_cc_vendor],
    [gcc*],
      [tsan_distinguish_volatile_cflags="--param=tsan-distinguish-volatile=1"],
    [clang*],
      [tsan_distinguish_volatile_cflags="-mllvm -tsan-distinguish-volatile"])
  AX_CHECK_COMPILE_FLAG([-fsanitize=thread $tsan_distinguish_volatile_cflags],
    [],
    [AC_MSG_ERROR(m4_normalize([The C compiler does not support the
      `$tsan_distinguish_volatile_cflags' flag. Try upgrading to GCC >= 11, or
      to Clang >= 11.]))], [$warn_error_flag])
  tsan_cflags="$tsan_cflags $tsan_distinguish_volatile_cflags"
  oc_native_cppflags="$oc_native_cppflags $tsan_cppflags"
  oc_native_cflags="$oc_native_cflags $tsan_cflags"
  native_cflags="$native_cflags $tsan_cflags"
  native_ldflags="$native_ldflags $tsan_ldflags"
  tsan_native_runtime_c_sources="tsan"],
  [AC_MSG_NOTICE([not using thread sanitizer])
  tsan_native_runtime_c_sources=""]
)

# libunwind detection when TSan is enabled
libunwind_cppflags=""
libunwind_ldflags=""

AS_IF([$tsan],
  [AS_IF([test "$system" = "macosx"],
    [AS_IF([test x"$LIBUNWIND_CPPFLAGS" != x -o \
                 x"$LIBUNWIND_LDFLAGS" != x],
      [AC_MSG_WARN(m4_normalize([
        On MacOSX, specifying paths for libunwind headers or libraries is
        strongly discouraged. It is recommended to rely on the defaults
        provided by the configure script
      ]))])])

  AS_IF([test x"$LIBUNWIND_CPPFLAGS" != x],
    [libunwind_cppflags="$LIBUNWIND_CPPFLAGS"],
    [libunwind_cppflags=""])

  AS_CASE(["$system"],
    ["freebsd"], [libunwind_ldflags="-lgcc_eh"],
    ["macosx"], [libunwind_ldflags="-framework System"],
    [AS_CASE(["$arch"],
      ["amd64"], [libunwind_ldflags="-lunwind -lunwind-x86_64"],
      ["arm64"], [libunwind_ldflags="-lunwind -lunwind-aarch64"],
      ["power"], [libunwind_ldflags="-lunwind -lunwind-ppc64"],
      ["riscv"], [libunwind_ldflags="-lunwind -lunwind-riscv"],
      )])

  AS_IF([test x"$LIBUNWIND_LDFLAGS" != x],
    [libunwind_ldflags="$LIBUNWIND_LDFLAGS $libunwind_ldflags"])

  oc_native_cppflags="$oc_native_cppflags $libunwind_cppflags"
  native_ldflags="$native_ldflags $libunwind_ldflags"

  OCAML_CHECK_LIBUNWIND

  AS_IF([! $libunwind_available],
    [AC_MSG_ERROR([libunwind is necessary for TSan but cannot be found])])

    # We need unwinding information at runtime, but since we use
    # -no_compact_unwind, we also need -keep_dwarf_unwind otherwise
    # the OS X linker will chuck away the DWARF-like (.eh_frame)
    # information.  (Older versions of OS X don't provide this.)

    AS_IF([$libunwind_available && test x"$system" = "xmacosx"],
      [extra_flags="-Wl,-keep_dwarf_unwind"
      mkexe="$mkexe $extra_flags"
      mksharedlib="$mksharedlib $extra_flags"])
  ])

## Sockets

## TODO: check whether the different libraries are really useful

sockets=true

AS_CASE([$target],
  [*-w64-mingw32*],
    [cclibs="$cclibs -lws2_32"
    AC_SEARCH_LIBS([socket], [ws2_32])
    AC_CHECK_FUNC([socketpair], [AC_DEFINE([HAS_SOCKETPAIR], [1])])],
  [*-pc-windows],
    [cclibs="$cclibs ws2_32.lib"
    dnl AC_SEARCH_LIBS doesn't work with MSVC; manually update LIBS
    AS_ECHO(["checking for library containing socket... (cached) ws2_32.lib"])
    LIBS="ws2_32.lib $LIBS"
    AC_CHECK_FUNC([socketpair], [AC_DEFINE([HAS_SOCKETPAIR], [1])])],
  [*-*-haiku],
    [cclibs="$cclibs -lnetwork"
    AC_SEARCH_LIBS([socket], [network])],
  [*-*-solaris*],
    [cclibs="$cclibs -lsocket -lnsl"
    AC_SEARCH_LIBS([socket], [socket])
    AC_SEARCH_LIBS([inet_ntop], [nsl])],
  [
    AC_CHECK_FUNCS(
      [socket socketpair bind listen accept connect],
      [],
      [sockets=false])
  ]
)

AS_IF([$sockets], [AC_DEFINE([HAS_SOCKETS], [1])])

AC_CHECK_FUNC([inet_aton], [AC_DEFINE([HAS_INET_ATON], [1])])

## Unix domain sockets support on Windows

AS_CASE([$target],
  [*-w64-mingw32*|*-pc-windows],
    [AC_CHECK_HEADERS([afunix.h], [AC_DEFINE([HAS_AFUNIX_H], [1])], [],
      [#include <winsock2.h>])])

## IPv6 support

ipv6=true

AS_CASE([$target],
  [*-w64-mingw32*|*-pc-windows],
    [AC_CHECK_TYPE(
      [struct sockaddr_in6], [], [ipv6=false], [#include <ws2tcpip.h>])],
  [AC_CHECK_TYPE(
    [struct sockaddr_in6], [], [ipv6=false],
[
#include <sys/types.h>
#include <sys/socket.h>
#include <netinet/in.h>
]
  )]
)

AS_IF([$ipv6],
  [AC_CHECK_FUNCS([getaddrinfo getnameinfo inet_pton inet_ntop], [],
    [ipv6=false])])
AS_IF([$ipv6],
  [AC_DEFINE([HAS_IPV6], [1])])

AC_CHECK_FUNC([rewinddir], [AC_DEFINE([HAS_REWINDDIR], [1])])

AC_CHECK_FUNC([lockf], [AC_DEFINE([HAS_LOCKF], [1])])

AC_CHECK_FUNC([mkfifo], [AC_DEFINE([HAS_MKFIFO], [1])])

AC_CHECK_FUNC([getcwd], [AC_DEFINE([HAS_GETCWD], [1])])

AC_CHECK_FUNC([system], [AC_DEFINE([HAS_SYSTEM], [1])])

## utime
AS_CASE([$target],
  # SetFileTime is used instead of _utime,
  [*-w64-mingw32*|*-pc-windows], [],
  [AC_CHECK_HEADER([sys/types.h],
    [AC_CHECK_HEADER([utime.h],
      [AC_CHECK_FUNC([utime], [AC_DEFINE([HAS_UTIME], [1])])])])])

AC_CHECK_FUNC([utimes], [AC_DEFINE([HAS_UTIMES], [1])])

AC_CHECK_FUNC([fchmod],
  [AC_CHECK_FUNC([fchown], [AC_DEFINE([HAS_FCHMOD], [1])])])

AC_CHECK_FUNC([truncate],
  [AC_CHECK_FUNC([ftruncate], [AC_DEFINE([HAS_TRUNCATE], [1])])])

## select
AC_CHECK_FUNC([select],
  [AC_CHECK_TYPE([fd_set],
    [AC_DEFINE([HAS_SELECT], [1])], [], [
#include <sys/types.h>
#include <sys/select.h>
  ])])

AC_CHECK_FUNC([nanosleep], [AC_DEFINE([HAS_NANOSLEEP], [1])])

AC_CHECK_FUNC([symlink],
  [AC_CHECK_FUNC([readlink],
    [AC_CHECK_FUNC([lstat], [AC_DEFINE([HAS_SYMLINK], [1])])])])

AC_CHECK_FUNC([realpath], [AC_DEFINE([HAS_REALPATH], [1])])

# wait
AC_CHECK_FUNC(
  [waitpid],
  [
    wait=true
    AC_DEFINE([HAS_WAITPID], [1])
  ],
  [wait=false])

AC_CHECK_FUNC(
  [wait4],
  [
    has_wait=true
    AC_DEFINE([HAS_WAIT4], [1])
  ])

AC_CHECK_FUNCS_ONCE([getlogin_r getgrnam_r getgrgid_r getpwnam_r getpwuid_r])

## getgroups
AC_CHECK_FUNC([getgroups], [AC_DEFINE([HAS_GETGROUPS], [1])])

## setgroups
AC_CHECK_FUNC([setgroups], [AC_DEFINE([HAS_SETGROUPS], [1])])

## initgroups
AC_CHECK_FUNC([initgroups], [AC_DEFINE([HAS_INITGROUPS], [1])])

## termios

AC_CHECK_HEADER([termios.h],
  [AC_CHECK_FUNC([tcgetattr],
    [AC_CHECK_FUNC([tcsetattr],
      [AC_CHECK_FUNC([tcsendbreak],
        [AC_CHECK_FUNC([tcflush],
          [AC_CHECK_FUNC([tcflow], [AC_DEFINE([HAS_TERMIOS], [1])])])])])])])

## setitimer

AC_CHECK_FUNC([setitimer],
  [
    setitimer=true
    AC_DEFINE([HAS_SETITIMER], [1])
  ],
  [setitimer=false])

## gethostname
AC_CHECK_FUNC([gethostname], [AC_DEFINE([HAS_GETHOSTNAME], [1])])

## uname

AC_CHECK_HEADER([sys/utsname.h],
  [AC_CHECK_FUNC([uname], [AC_DEFINE([HAS_UNAME], [1])])])

## gettimeofday

AC_CHECK_FUNC([gettimeofday],
  [
    gettimeofday=true
    AC_DEFINE([HAS_GETTIMEOFDAY], [1])
  ],
  [gettimeofday=false])

## mktime

AC_CHECK_FUNC([mktime], [AC_DEFINE([HAS_MKTIME], [1])])
AC_CHECK_FUNCS_ONCE([gmtime_r localtime_r])

## setsid

AS_CASE([$target],
  [*-*-cygwin|*-w64-mingw32*|*-pc-windows], [],
  [AC_CHECK_FUNC([setsid], [AC_DEFINE([HAS_SETSID], [1])])])

## putenv

AC_CHECK_FUNC([putenv], [AC_DEFINE([HAS_PUTENV], [1])])

## setenv and unsetenv

AC_CHECK_FUNC([setenv],
  [AC_CHECK_FUNC([unsetenv], [AC_DEFINE([HAS_SETENV_UNSETENV], [1])])])

## <locale.h>
AC_CHECK_HEADER([locale.h],
  [AC_CHECK_FUNC([newlocale],
    [AC_CHECK_FUNC([freelocale],
      [AC_CHECK_FUNC([uselocale],
        [AC_DEFINE([HAS_LOCALE_H], [1])
         AC_DEFINE([HAS_USELOCALE], [1])])])],
    [AC_CHECK_FUNC([_wsetlocale],
      [AC_DEFINE([HAS_LOCALE_H], [1])
       AC_CHECK_FUNC([_configthreadlocale],
         [AC_DEFINE([HAS_CONFIGTHREADLOCALE], [1])])])])])

AC_CHECK_HEADER([xlocale.h],
  [AC_CHECK_FUNC([newlocale],
    [AC_CHECK_FUNC([freelocale],
      [AC_CHECK_FUNC([uselocale],
        [AC_DEFINE([HAS_XLOCALE_H], [1])
         AC_DEFINE([HAS_USELOCALE], [1])])])])])

## strtod_l
AC_CHECK_FUNC([strtod_l],
  [AC_DEFINE([HAS_STRTOD_L], [1])
   AC_DEFINE([STRTOD_L], [strtod_l])],
  [AC_CHECK_FUNC([_create_locale],
    [AC_CHECK_FUNC([_strtod_l],
      [AC_DEFINE([HAS_STRTOD_L], [1])
       AC_DEFINE([STRTOD_L], [_strtod_l])])])])

## vsnprintf_l
AC_CHECK_FUNC([vsnprintf_l],
  [AC_DEFINE([HAS_VSNPRINTF_L], [1])],
  [AC_CHECK_FUNC([_create_locale],
    [AC_CHECK_FUNC([_vsnprintf_l],
      [AC_DEFINE([HAS_VSNPRINTF_L], [1])])])])

## shared library support
AS_IF([$supports_shared_libraries],
  [AS_CASE([$target],
    [*-w64-mingw32*|*-pc-windows|*-*-cygwin],
      [DLLIBS=""],
    [AC_CHECK_FUNC([dlopen],
      [supports_shared_libraries=true DLLIBS=""],
      [AC_CHECK_LIB([dl], [dlopen],
        [supports_shared_libraries=true DLLIBS="-ldl $DLLIBS"],
        [supports_shared_libraries=false])])])],
  [supports_shared_libraries=false])

AS_IF([$supports_shared_libraries],
  [AC_MSG_NOTICE([Dynamic loading of shared libraries is supported.])
  AC_DEFINE([SUPPORT_DYNAMIC_LINKING], [1])],
  [AC_MSG_NOTICE([Dynamic loading of shared libraries is not supported.])])

## mmap

AC_CHECK_HEADER([sys/mman.h],
  [AC_CHECK_FUNC([mmap],
    [AC_CHECK_FUNC([munmap], [AC_DEFINE([HAS_MMAP], [1])])])])

## pwrite

AC_CHECK_FUNC([pwrite], [AC_DEFINE([HAS_PWRITE], [1])])

## -fdebug-prefix-map support by the C compiler
AS_CASE([$ocaml_cc_vendor,$target],
  [*,*-pc-windows], [cc_has_debug_prefix_map=false],
  [xlc*,powerpc-ibm-aix*], [cc_has_debug_prefix_map=false],
  [sunc*,sparc-sun-*], [cc_has_debug_prefix_map=false],
  [AX_CHECK_COMPILE_FLAG([-fdebug-prefix-map=old=new],
    [cc_has_debug_prefix_map=true], [cc_has_debug_prefix_map=false],
    [$warn_error_flag])])

## -ffile-prefix-map support by the C compiler - used in the build, not by
## the compiler
AS_IF([test x"$bindir_to_libdir" != 'x'],
  [srcdir_abs_real="$(realpath "$srcdir_abs" 2>/dev/null)"
  AS_IF([test x"$srcdir_abs_real" = "x$srcdir_abs"],
    [srcdir_abs_real=''])
  AX_CHECK_COMPILE_FLAG([-Wa,--debug-prefix-map=old=new],
    [build_map_flags='-Wa,--debug-prefix-map='], [], [$warn_error_flag])
  AX_CHECK_COMPILE_FLAG([-ffile-prefix-map=old=new],
    [build_map_flags="$build_map_flags -ffile-prefix-map="],
    [AS_IF([$cc_has_debug_prefix_map],
      [build_map_flags="$build_map_flags -fdebug-prefix-map="])],
    [$warn_error_flag])])

## Does stat support nanosecond precision

stat_has_ns_precision=false
AC_CHECK_MEMBERS([struct stat.st_atim.tv_nsec, struct stat.st_atimespec.tv_nsec,
  struct stat.st_atimensec],
  [stat_has_ns_precision=true], [], [
    AC_INCLUDES_DEFAULT
    #include <sys/stat.h>])
AS_IF([$stat_has_ns_precision],
  [AC_MSG_NOTICE([stat supports nanosecond precision])],
  [AC_MSG_NOTICE([stat does not support nanosecond precision])])

# Number of arguments of gethostbyname_r

AX_FUNC_WHICH_GETHOSTBYNAME_R

AS_CASE([$ac_cv_func_which_gethostbyname_r],
  [six], [AC_DEFINE([HAS_GETHOSTBYNAME_R],[6])],
  [five], [AC_DEFINE([HAS_GETHOSTBYNAME_R],[5])],
  [three], [AC_MSG_WARN([OCaml does not support this variant])])

# Number of arguments of gethostbyaddr_r

AX_FUNC_WHICH_GETHOSTBYADDR_R

AS_CASE([$ac_cv_func_which_gethostbyaddr_r],
  [eight], [AC_DEFINE([HAS_GETHOSTBYADDR_R],[8])],
  [seven], [AC_DEFINE([HAS_GETHOSTBYADDR_R],[7])])

## mkstemp

AC_CHECK_FUNC([mkstemp], [AC_DEFINE([HAS_MKSTEMP], [1])])

## nice

AC_CHECK_FUNC([nice], [AC_DEFINE([HAS_NICE], [1])])

## dup3

OCAML_CHECK_DECL_MACOS([dup3],
  [AC_CHECK_FUNC([dup3], [AC_DEFINE([HAS_DUP3], [1])])], [],
  [#define _GNU_SOURCE
  AC_INCLUDES_DEFAULT])

## pipe2

OCAML_CHECK_DECL_MACOS([pipe2],
  [AC_CHECK_FUNC([pipe2], [AC_DEFINE([HAS_PIPE2], [1])])], [],
  [#define _GNU_SOURCE
  AC_INCLUDES_DEFAULT])

## accept4

AC_CHECK_FUNC([accept4], [AC_DEFINE([HAS_ACCEPT4], [1])])

## getauxval

AC_CHECK_FUNC([getauxval], [AC_DEFINE([HAS_GETAUXVAL], [1])])

## shmat
AC_CHECK_HEADER([sys/shm.h],
  [
    AC_DEFINE([HAS_SYS_SHM_H], [1])
    AC_CHECK_FUNC([shmat], [AC_DEFINE([HAS_SHMAT], [1])])
  ])

## execvpe

AC_CHECK_FUNC([execvpe], [AC_DEFINE([HAS_EXECVPE], [1])])

## posix_spawn

AC_CHECK_HEADER([spawn.h],
  [AC_CHECK_FUNC([posix_spawn],
    [AC_CHECK_FUNC([posix_spawnp], [AC_DEFINE([HAS_POSIX_SPAWN], [1])])])])

AS_IF([$cross_compiler],
  [AC_PATH_TARGET_TOOL([PKG_CONFIG], [pkg-config], [false])],
  [AC_PATH_TOOL([PKG_CONFIG], [pkg-config], [false])])

## ZSTD compression library

zstd_status=""
zstd_libs=""

AS_IF([test x"$with_zstd" != "xno"],
  # Try pkg-config first, as it gives the most reliable results
  [AS_IF([${PKG_CONFIG} libzstd 2>/dev/null],
    # Now check the version
    [AS_IF([${PKG_CONFIG} --atleast-version 1.4 libzstd],
      [zstd_libs=`${PKG_CONFIG} --libs libzstd`
       zstd_flags=`${PKG_CONFIG} --cflags libzstd`
       zstd_status="ok"],
      [zstd_status="zstd library too old: version 1.4 or later is needed"])],
  # Otherwise, try to find zstd the old way,
  # assuming it is installed in default places
    [AC_CHECK_LIB([zstd], [ZSTD_createCCtx],
      [AC_CHECK_DECL([ZSTD_compressStream2],
        [zstd_libs="-lzstd"
         zstd_flags=""
         zstd_status="ok"],
        [zstd_status="zstd library too old: version 1.4 or later is needed"],
        [[#include <zstd.h>]])],
      [zstd_status="zstd library not found"])])])

# When building the mingw-w64 port in Cygwin, it is very easy to have the
# library available, but not have the DLL in PATH. This then causes the build to
# fail as soon as ocamlrun is first executed. This check avoids automatically
# enabling zstd when the resulting executable doesn't actually work.
AS_CASE([$target],
  [*-w64-mingw32*|*-pc-windows],
    [check_zstd_runs=$target_runnable],
  [check_zstd_runs=false])

AS_IF([test x"$zstd_status" = "xok"],[
  AC_MSG_CHECKING([whether programs can be linked with zstd])
  OCAML_CC_SAVE_VARIABLES
  LIBS="$LIBS $zstd_libs"
  CFLAGS="$CFLAGS $zstd_flags"
  AC_LINK_IFELSE(
    [AC_LANG_SOURCE([[
#include <zstd.h>
int main(void) {
  return (ZSTD_versionNumber() == 0);
}
    ]])],
    [AC_MSG_RESULT([yes])
    AC_MSG_CHECKING([whether programs linked with zstd can execute])
    AS_IF([$check_zstd_runs],
      [AS_IF([ac_fn_c_try_run LINENO],
        [AC_MSG_RESULT([yes])],
        [AC_MSG_RESULT([no])
        zstd_libs=''
        zstd_flags=''
        zstd_status=\
"programs linked with zstd do not appear to be executable."])],
      [AC_MSG_RESULT([skipped])])],
    [AC_MSG_RESULT([no])
    zstd_libs=''
    zstd_flags=''
    zstd_status="zstd found, but programs cannot be linked with it."])
  OCAML_CC_RESTORE_VARIABLES])

AS_IF([test x"$zstd_status" = "xok"],
  [AC_MSG_NOTICE([compressed compilation artefacts supported])
   internal_cppflags="$internal_cppflags $zstd_flags"
   AC_DEFINE([HAS_ZSTD], [1])],
  [AS_CASE(["$with_zstd"],
     [no],
       [],
     [yes],
       [AC_MSG_ERROR([$zstd_status])],
     [AC_MSG_WARN([$zstd_status])
      AC_MSG_WARN([compressed compilation artefacts not supported])])])

## Determine whether the debugger should/can be built

AS_CASE([$enable_ocamldebug],
  [no],
    [with_debugger=""
    build_ocamldebug=false
    AC_MSG_NOTICE([ocamldebug disabled])],
  [AS_IF([$sockets],
    [with_debugger="ocamldebug"
    build_ocamldebug=true
    optional_bytecode_tools="$optional_bytecode_tools debugger/ocamldebug"
    AC_MSG_NOTICE([ocamldebug supported])],
    [with_debugger=""
    build_ocamldebug=false
    AC_MSG_NOTICE([ocamldebug not supported])])
  ])

## Should the runtime with debugging support be built
AS_CASE([$enable_debug_runtime],
  [no], [debug_runtime=false],
  [debug_runtime=true])

## Should the codegen with debugging support be built
AS_CASE([$enable_codegen_invariants],
  [no], [codegen_invariants=false],
  [codegen_invariants=true])

## Determine how to link with the POSIX threads library

AS_CASE([$target],
  [*-w64-mingw32*],
    [link_gcc_eh=''
     AC_CHECK_LIB([gcc_eh], [printf], [link_gcc_eh="-lgcc_eh"])
     PTHREAD_LIBS="-l:libpthread.a $link_gcc_eh"],
  [*-pc-windows],
    [PTHREAD_LIBS=''],
  [AX_PTHREAD(
    [
    # The two following lines add flags and libraries for pthread to the
    # global CFLAGS and LIBS variables. This means that all the subsequent
    # tests can rely on the assumption that pthread is enabled.
    CFLAGS="$CFLAGS $PTHREAD_CFLAGS"
    LIBS="$LIBS $PTHREAD_LIBS"],
    [AC_MSG_ERROR(m4_normalize([POSIX threads are required but not supported on
      this platform]))])])

## pthread_getaffinity_np, args differ from GNU and BSD
AC_MSG_CHECKING([arguments for pthread_getaffinity_np])
AC_LINK_IFELSE(
  [AC_LANG_PROGRAM(
    [[#define _GNU_SOURCE
      #include <sched.h>
      #ifdef HAS_PTHREAD_NP_H
      #include <pthread_np.h>
      #endif
      #include <pthread.h>]],
    [[cpu_set_t cs;
      CPU_ZERO(&cs);
      CPU_COUNT(&cs);
      pthread_getaffinity_np(pthread_self(), sizeof(cs), &cs);]])],
  [AC_MSG_RESULT([GNU])
  AC_DEFINE([HAS_GNU_GETAFFINITY_NP], [1])],
  [AC_LINK_IFELSE(
    [AC_LANG_PROGRAM(
      [[#include <pthread.h>
        #include <pthread_np.h>
        #include <sys/cpuset.h>]],
      [[cpuset_t cs;
        /* Not every BSD has CPU_ZERO and CPU_COUNT (NetBSD) */
        CPU_ZERO(&cs);
        CPU_COUNT(&cs);
        pthread_getaffinity_np(pthread_self(), sizeof(cs), &cs);]])],
    [AC_MSG_RESULT([BSD])
    AC_DEFINE([HAS_BSD_GETAFFINITY_NP], [1])],
    [AC_MSG_RESULT([pthread_getaffinity_np not found])])])

# pthread_cancel isn't implemented on Android Bionic libc
AC_CHECK_FUNCS([pthread_cancel])

AC_CHECK_FUNCS([pthread_setname_np pthread_set_name_np], [break])

## prctl
AC_CHECK_FUNCS(
  [prctl],
  [AC_DEFINE([HAS_PRCTL], [1])])

## SetThreadDescription
AC_CACHE_CHECK([for SetThreadDescription],
  [ac_cv_func_SetThreadDescription],
  [AC_LINK_IFELSE(
    [AC_LANG_PROGRAM(
      [[#include <windows.h>]],
      [[SetThreadDescription(GetCurrentThread(), L"test");]])],
    [ac_cv_func_SetThreadDescription=yes],
    [ac_cv_func_SetThreadDescription=no])])

AS_IF([test x"$ac_cv_func_SetThreadDescription" = 'xyes'],
  [AC_DEFINE([HAS_SETTHREADDESCRIPTION], [1])
  AC_CHECK_DECL(
    [SetThreadDescription],
    [AC_DEFINE([HAS_DECL_SETTHREADDESCRIPTION], [1])],
    [],
    [[#define WIN32_LEAN_AND_MEAN
      #include <windows.h>
      #include <processthreadsapi.h>]])])

## Activate the systhread library

AS_CASE([$enable_systhreads,$enable_unix_lib],
  [yes,no],
    [systhread_support=false
    AC_MSG_ERROR([the threads library requires the unix library])],
  [no,*|*,no],
    [systhread_support=false
    AC_MSG_NOTICE([the threads library is disabled])],
  [systhread_support=true
  AC_CONFIG_FILES([otherlibs/systhreads/META])
  otherlibraries="$otherlibraries systhreads"
  otherlibs="$otherlibs systhreads"
  lib_systhreads=true
  AC_MSG_NOTICE([the threads library is supported])])

## Does the assembler support debug prefix map and CFI directives
AS_IF([$native_compiler],
  [AS_CASE([$target],
    [*-w64-mingw32*|*-pc-windows], [],
    [OCAML_AS_HAS_DEBUG_PREFIX_MAP
    OCAML_AS_HAS_CFI_DIRECTIVES])])
# Always assign a valid default OCaml value
: ${ocaml_cv_prog_as_debug_prefix_map:=false}
: ${asm_cfi_supported:=false}

## Frame pointers

AS_IF([test x"$enable_frame_pointers" = "xyes"],
  [AS_CASE([$target],
    [x86_64-*-linux*|x86_64-*-darwin*|x86_64-*-freebsd*|x86_64-*-dragonfly*| \
     aarch64-*-linux*|aarch64-*-darwin*|aarch64-*-freebsd*|riscv64-*-linux*| \
     powerpc64-*-linux*|powerpc64le-*-linux*],
     [AS_CASE([$ocaml_cc_vendor],
        [clang-*|gcc-*],
         [common_cflags="$common_cflags -g  -fno-omit-frame-pointer"
         frame_pointers=true
         AC_DEFINE([WITH_FRAME_POINTERS], [1])
         AC_MSG_NOTICE([using frame pointers])],
         [AC_MSG_ERROR([frame pointers not supported on this platform])]
      )],
    [AC_MSG_ERROR([frame pointers not supported on this platform])]
  )],
  [AC_MSG_NOTICE([not using frame pointers])
  frame_pointers=false])

## Check for mmap support for huge pages and contiguous heap
OCAML_MMAP_SUPPORTS_HUGE_PAGES

AC_DEFINE_UNQUOTED([HEADER_RESERVED_BITS], [$reserved_header_bits])

AS_IF([test x"$enable_installing_bytecode_programs" = "xno"],
  [install_bytecode_programs=false],
  [install_bytecode_programs=true])

AS_IF([test x"$enable_installing_source_artifacts" = "xno"],
  [install_source_artifacts=false],
  [install_source_artifacts=true])

AS_IF([test x"$enable_stdlib_manpages" != "xno"],
  [build_libraries_manpages=true],[build_libraries_manpages=false])

documentation_tool_cmd=''
AC_ARG_WITH([odoc],
  [AS_HELP_STRING([--with-odoc])],
  [AS_CASE([$withval],
    [yes],[documentation_tool='odoc'],
    [no],[documentation_tool='ocamldoc'],
    [documentation_tool_cmd="$withval"
    documentation_tool='odoc'])],
  [documentation_tool='ocamldoc'])
AS_IF([test "x$documentation_tool_cmd" = 'x']
 [documentation_tool_cmd="$documentation_tool"])

AS_IF([test x"$enable_ocamlobjinfo" != 'xno'],
  [build_ocamlobjinfo=true],
  [build_ocamlobjinfo=false])

AS_CASE([$enable_ocamltest,OCAML__DEVELOPMENT_VERSION],
  [yes,*|,true],
    [build_ocamltest=true
    ocamltest_target=ocamltest
    ocamltest_opt_target=ocamltest.opt
    ocamltest='ocamltest'
    AS_IF([$native_compiler],
      [optional_native_tools="$optional_native_tools \
testsuite/tools/test_in_prefix.opt"],
      [optional_bytecode_tools="$optional_bytecode_tools \
testsuite/tools/test_in_prefix"])
    testsuite_tools='testsuite/tools/codegen testsuite/tools/expect'
    optional_bytecode_tools="$optional_bytecode_tools $testsuite_tools"
    OCAML_CXX_COMPILE_STDCXX_11],
  [build_ocamltest=false
  ocamltest=''])

# config.status needs the values of ocamltest_unix_mod and unix_or_win32
# for creating symlinks
AC_CONFIG_COMMANDS([links], [], [
  ocamltest_unix_mod='$ocamltest_unix_mod'
  unix_or_win32='$unix_or_win32'])

ocamltest_unix_mod="ocamltest/ocamltest_unix_${ocamltest_unix_impl}.ml"
AS_IF([$build_ocamltest],
  [optional_libraries="$optional_libraries testsuite/lib/testing"
  AC_CONFIG_FILES([ocamltest/ocamltest_config.ml])
  AC_CONFIG_LINKS([
    ocamltest/ocamltest_unix.ml:${ocamltest_unix_mod}
  ])
  AC_CHECK_PROGS([DIFF], [patdiff diff], [false])
  AS_IF([test x"$DIFF" = "xfalse"],
    [AC_MSG_ERROR([ocamltest requires a diff tool])])
  AS_CASE([$DIFF],
    [diff|*/diff], [flags_to_test='--strip-trailing-cr -u'],
    [patdiff|*/patdiff], [flags_to_test='-keep-whitespace'])
  AC_CACHE_CHECK([for extra $DIFF flags],
    [ocaml_cv_prog_diff_flags],
    [flags=""
    for flag in ${flags_to_test}; do
      "$DIFF" $flag /dev/null /dev/null >/dev/null 2>&1 && \
        flags="${flags:+$flags }$flag"
    done
    ocaml_cv_prog_diff_flags="$flags"])
  AC_CACHE_CHECK([whether $DIFF supports --color={auto,always,never}],
    [ocaml_cv_prog_diff_supports_color],
    [AS_IF([$DIFF --color=auto /dev/null /dev/null > /dev/null 2>&1],
      [ocaml_cv_prog_diff_supports_color=true])])])
AC_SUBST([DIFF_FLAGS], [$ocaml_cv_prog_diff_flags])
# Always assign a valid default OCaml value
: ${ocaml_cv_prog_diff_supports_color:=false}

AS_IF([test x"$enable_flambda" = "xyes"],
  [flambda=true
  AS_IF([test x"$enable_flambda_invariants" = "xyes"],
    [flambda_invariants=true],
    [flambda_invariants=false])],
  [flambda=false
  flambda_invariants=false])

AS_IF([$flambda],
  [CMX_MAGIC_NUMBER=CMX_FLAMBDA__MAGIC_NUMBER
  CMXA_MAGIC_NUMBER=CMXA_FLAMBDA__MAGIC_NUMBER],
  [CMX_MAGIC_NUMBER=CMX_CLAMBDA__MAGIC_NUMBER
  CMXA_MAGIC_NUMBER=CMXA_CLAMBDA__MAGIC_NUMBER])

AS_IF([test x"$enable_cmm_invariants" = "xyes"],
  [cmm_invariants=true],
  [cmm_invariants=false])

AS_IF([test x"$enable_flat_float_array" = "xno"],
  [flat_float_array=false],
  [AC_DEFINE([FLAT_FLOAT_ARRAY], [1])
  flat_float_array=true])

OCAML_MMAP_SUPPORTS_MAP_STACK
AS_IF([test "x$enable_mmap_map_stack" = xyes],
  [AS_IF([test "x$ocaml_cv_func_mmap_MAP_STACK" = xyes],
    [AS_CASE([$target],
       [*-freebsd*],
         [AC_MSG_ERROR([mmap MAP_STACK is not supported on FreeBSD])])],
    [AC_MSG_ERROR([mmap MAP_STACK requested but not found on $target])])],
  [AS_CASE([$target,$ocaml_cv_func_mmap_MAP_STACK,$enable_mmap_map_stack],
    [*-openbsd*,no,*|*-openbsd-*,*,no],
      [AC_MSG_ERROR([mmap MAP_STACK is required on OpenBSD])],
    [*-openbsd*,*,*],
      [enable_mmap_map_stack=yes
      AC_MSG_NOTICE([Using MAP_STACK on OpenBSD due to stack checking])])])
AS_IF([test x"$ocaml_cv_func_mmap_MAP_STACK$enable_mmap_map_stack" = xyesyes],
  [AC_DEFINE([USE_MMAP_MAP_STACK], [1], [Define to use mmap MAP_STACK.])])

oc_native_compflags=''

AS_IF([test x"$enable_function_sections" = "xno"],
  [function_sections=false],
  [AS_CASE([$arch],
    [amd64|arm64|power|riscv|s390x], # not supported on arm32, see issue #9124.
     [AS_CASE([$target],
        [*-*-cygwin|*-w64-mingw32*|*-pc-windows|*-apple-darwin*],
          [function_sections=false;
           AC_MSG_NOTICE([No support for function sections on $target.])],
        [AS_CASE([$ocaml_cc_vendor],
          [gcc-[0123]-*|gcc-4-[01234567]],
            [function_sections=false;
            AC_MSG_NOTICE([Function sections are not
            supported in GCC prior to version 4.8.])],
          [clang-[012]-*|clang-3-[01234]],
            [function_sections=false;
            AC_MSG_NOTICE([Function sections are not supported
            in Clang prior to version 3.5.])],
          [gcc-*|clang-*],
            [function_sections=true;
            oc_native_compflags='-function-sections'
            internal_cflags="$internal_cflags -ffunction-sections";
            AC_DEFINE([FUNCTION_SECTIONS], [1])],
          [function_sections=false;
          AC_MSG_NOTICE([Function sections are not supported by
          $ocaml_cc_vendor.])])])],
    [function_sections=false]);
  AS_IF([test x"$function_sections" = "xfalse"],
    [AS_IF([test x"$enable_function_sections" = "xyes"],
      [AC_MSG_ERROR([Function sections are not supported.])],
      [AC_MSG_NOTICE([Disabling function sections.])])],
    [])])

AS_IF([test x"$with_afl" = "xyes"],
  [afl=true],
  [afl=false])

# Enable debugging support
# TODO: add a --disable-debug-info configure option that disables debugging
# info for both C and OCaml
AS_IF([test "$ccomp_type" != "msvc"],
  [internal_cflags="-g $internal_cflags"])

# The mingw-w64 and MSVC versions of tmpheader.exe are linked with special flags
# to reduce their size (considerably). In particular, the entry point is
# overridden, which prevents the linking of crt0.
AS_CASE(["$toolchain"],
  [mingw],
    [# mingw-w64: optimise header.o for space and remove all unused sections
    # during linking.
    header_cflags='-Os'
    AS_IF([test "$system" = "mingw"],
      [entrypoint='_wmainCRTStartup'],
      [entrypoint='wmainCRTStartup'])
    # Certainly for GCC, -nostdlib automatically adds -nostartfiles (clang's
    # documentation is not explicit on this point, but it would be unusual for
    # clang and GCC to differ). --gc-sections removes unreferenced code and data
    # sections.
    header_ldflags=\
"-nostdlib -nostartfiles -Wl,--gc-sections -Wl,-e,$entrypoint"
    header_libs='-lkernel32'],
  [msvc],
    [# MSVC: Optimise header.obj for space. cl doesn't have an equivalent of
    # -nostdlib, however it also doesn't have default libraries in the same way
    # as GCC - the equivalent of crt0.o is linked because it provides the entry
    # point symbol, rather than by being explicitly added to the linking command
    # line.  /GS- disables compilation of runtime security checks and
    # /NOCOFFGRPINFO is an undocumented linker flag which removes the debug
    # directory from the PE+ image.
    # Prevent Clang 21 and later from synthesizing a call to wcslen when
    # building header.obj by passing -fno-builtin-wcslen. As tmpheader.exe is
    # solely linked with kernel32.lib but not with the CRT, wcslen isn't found
    # and the linker errors.
    header_cflags='/GS- /Os'
    AS_CASE([$ocaml_cc_vendor],
      [msvc-*-clang-*],
        [header_cflags="$header_cflags -fno-builtin-wcslen"])
    header_ldflags='/NOCOFFGRPINFO /subsystem:console'
    header_libs='kernel32.lib'],
  [header_cflags=''
  header_ldflags=''
  header_libs=''])

oc_cflags="$common_cflags $internal_cflags"
oc_cppflags="$common_cppflags $internal_cppflags"

oc_bytecode_cflags="$oc_cflags"
oc_bytecode_cppflags="$oc_cppflags"

oc_native_cflags="$oc_cflags $oc_native_cflags"
oc_native_cppflags="$oc_cppflags $oc_native_cppflags"

bytecode_cflags="$common_cflags $sharedlib_cflags $bytecode_cflags\
 $PTHREAD_CFLAGS $COMPILER_BYTECODE_CFLAGS"
native_cflags="$common_cflags $sharedlib_cflags $native_cflags\
 $PTHREAD_CFLAGS $COMPILER_NATIVE_CFLAGS"

bytecode_cppflags="$common_cppflags $COMPILER_BYTECODE_CPPFLAGS"
native_cppflags="$common_cppflags $COMPILER_NATIVE_CPPFLAGS"

AS_CASE([$target],
  [*-w64-mingw32*],
    [cclibs="$cclibs -lole32 -luuid -lversion -lshlwapi -lsynchronization"],
  [*-pc-windows],
    [# For whatever reason, flexlink includes -ladvapi32 and -lshell32 for
    # mingw-w64, but doesn't include advapi32.lib and shell32.lib for MSVC
    cclibs="$cclibs ole32.lib uuid.lib advapi32.lib shell32.lib version.lib \
shlwapi.lib synchronization.lib"])

AC_CONFIG_COMMANDS_PRE([cclibs="$cclibs $mathlib $DLLIBS $PTHREAD_LIBS"])

AS_IF([test x"$libdir_given" = 'xno'],
  [libdir="$libdir"/ocaml])

AS_IF([test x"$mandir_given" = 'xno'],
  [mandir='${prefix}/man'])

# Define default prefix correctly for the different Windows ports
AS_IF([test x"$prefix" = "xNONE"],
  [AS_CASE([$host],
    [i686-w64-mingw32*], [prefix='C:/ocamlmgw'],
    [x86_64-w64-mingw32*], [prefix='C:/ocamlmgw64'],
    [i686-pc-windows], [prefix='C:/ocamlms'],
    [x86_64-pc-windows], [prefix='C:/ocamlms64'])])

# Normalise $prefix, if necessary, on Windows. There are 9 variables to be
# considered:
# - $prefix and $exec_prefix. These are autoconf variables containing the values
#   specified for --prefix and --exec-prefix respectively, or NONE if these
#   flags were not given on the command line. These two variables are written to
#   Makefile.config and are in _build_ format. On native Windows, the values
#   must be suitable to pass to _both_ native Windows processes and Cygwin/MSYS2
#   commands. The values are ultimately converted to Windows paths using slashes
#   (i.e. C:/foo)
# - $bindir and $libdir. These similarly contain the values specified for
#   --bindir and --libdir, or defaults relative to $exec_prefix otherwise.
#   Unlike --prefix, values specified to configure for --bindir and --libdir are
#   assumed to be suitable for both native Windows processes and Cygwin/MSYS2.
#   These two variables ultimately end up in Makefile.config as $(BINDIR) and
#   $(LIBDIR) and are used for installation commands only.
# - $ocaml_prefix, $ocaml_bindir and $ocaml_libdir are the _expanded_ values of
#   $prefix, $bindir and $libdir so that the values can be inserted into OCaml
#   strings (typically in utils/config.generated.ml). On Windows, these preserve
#   the backslashes present in the value passed to --prefix.
# - $TARGET_BINDIR and $TARGET_LIBDIR. These are both precious environment
#   variables (meaning their value is recorded by configure) but they default to
#   $ocaml_bindir and $ocaml_libdir respectively.
ocaml_bindir="$bindir"
ocaml_libdir="$libdir"
ocaml_prefix="$prefix"
AS_CASE([$cygwin_build_env,$host],
  [true,*-w64-mingw32*|true,*-pc-windows],
    [prefix="$(LC_ALL=C.UTF-8 cygpath -m "$prefix")"
    AS_IF([test "x${ocaml_prefix%%/*}" != "x$ocaml_prefix"],
      # $prefix contained a slash - normalise it with cygpath. The rationale for
      # this allows both `./configure --prefix $PWD/install` (which will be a
      # Cygwin path) and also systems lazily using slashes instead of
      # backslashes (i.e. C:/Backslashes/Scare/Us) to work.
      [ocaml_prefix="$prefix"],
      # $prefix was using backslashes - preserve these in the build, but
      # continue to use slashes for the Makefile variables.
      [AS_IF([test "x$bindir" = 'x${exec_prefix}/bin'],
        [ocaml_bindir='${exec_prefix}\bin'],
        [ocaml_bindir="$bindir"])
      AS_IF([test "x$libdir" = 'x${exec_prefix}/lib/ocaml'],
        [ocaml_libdir='${exec_prefix}\lib\ocaml'],
        [ocaml_libdir="$libdir"])])])

AS_IF([test x"$libdir_given" = 'xno'],
  [AS_IF([test x"$bindir_to_libdir" != 'x'],
    [ocaml_libdir="$bindir_to_libdir"
    target_libdir_is_relative=true
    AS_CASE([$cygwin_build_env,$host],
      [true,*-w64-mingw32*|true,*-pc-windows],
        [build_bindir_to_libdir="$(LC_ALL=C.UTF-8 cygpath \
                                   "$bindir_to_libdir")"],
      [build_bindir_to_libdir="$bindir_to_libdir"])
    AS_CASE([$build_bindir_to_libdir],
      [./*],[libdir="$bindir${build_bindir_to_libdir[#].}"],
      [../*],[libdir="$bindir/$build_bindir_to_libdir"],
      [AC_MSG_ERROR(m4_normalize([--with-relative-libdir requires an explicit
        relative path]))])])],
  [AS_IF([test x"$bindir_to_libdir" != 'x'],
    [AC_MSG_ERROR(m4_normalize([--with-relative-libdir and --libdir cannot both
      be specified]))])])

AS_IF([test x"$bindir_to_libdir" != 'x' && test x"$TARGET_LIBDIR" != 'x'],
  [AC_MSG_ERROR(m4_normalize([--with-relative-libdir and TARGET_LIBDIR cannot
    both be specified]))])

# Define a few macros that were defined in config/m-nt.h
# but whose value is not guessed properly by configure
# (all this should be understood and fixed)
AS_CASE([$target],
  [*-w64-mingw32*|*-pc-windows],
    [AC_DEFINE([HAS_BROKEN_PRINTF], [1])
    AC_DEFINE([HAS_IPV6], [1])],
  [*-*-solaris*],
    # This is required as otherwise floats are printed
    # as "Infinity" and "Inf" instead of the expected "inf"
    [AC_DEFINE([HAS_BROKEN_PRINTF], [1])])

# Determine the three Runtime IDs (see runtime/Mangling.md)
m4_define([ALPHABET], [0123456789abcdefghijklmnopqrstuv])
AC_DEFUN([BASE32], ["$(echo 'ALPHABET' | cut -c $(expr \( $1 \) + 1))"])

m4_cond(OCAML__DEVELOPMENT_VERSION, [true],
  [m4_define([ID_VERSION], m4_eval((OCAML__RELEASE_NUMBER << 1) + 1))],
  [m4_define([ID_VERSION], m4_eval((OCAML__RELEASE_NUMBER << 1)))])

# Bits 0-4 (dev + low 4 bits of release)
m4_define([QUINTET0],
  [m4_substr(ALPHABET, m4_eval(ID_VERSION & 31), [1])])

# Bits 5-6 (high 2 bits of release)
m4_define([QUINTET1_ZINC],
  [m4_substr(ALPHABET, m4_eval(ID_VERSION >> 5), [1])])

# Bits 7-9 (low 3 bits of reserved)
quintet1="QUINTET1_ZINC + $(expr \( $reserved_header_bits \* 4 \) % 32)"
quintet1=BASE32([$quintet1])

# Bits 10-11 (high 2 bits of reserved)
quintet2_byte=BASE32([$reserved_header_bits / 8])

# Bit 12 (no-flat-float-array)
AS_IF([$flat_float_array],
  [quintet2_zinc='0'],
  [quintet2_byte="4 + $quintet2_byte"
  quintet2_zinc='4'])
# Bit 13 (fp)
AS_IF([$frame_pointers],
  [quintet2_native="8 + $quintet2_byte"],
  [quintet2_native="$quintet2_byte"])
# Bit 14 (tsan)
AS_IF([$tsan],
  [quintet2_native="16 + $quintet2_native"])

quintet2_zinc=BASE32([$quintet2_zinc])
quintet2_byte=BASE32([$quintet2_byte])
quintet2_native=BASE32([$quintet2_native])

# Bit 15 (int31)
AS_IF([$arch64],
  [quintet3_zinc='0'],
  [quintet3_zinc='1'])
# Bit 16 (static)
AS_IF([! $supports_shared_libraries],
  [quintet3_zinc="2 + $quintet3_zinc"])
# Bit 17 (no-compression)
AS_IF([test x"$zstd_status" != 'xok'],
  [quintet3_zinc="4 + $quintet3_zinc"])
# Bit 18 (ansi)
AS_CASE([$target,$windows_unicode],
  [*-*-mingw32,0|*-pc-windows,0],
    [quintet3="8 + $quintet3_zinc"],
  [quintet3="$quintet3_zinc"])
# Bit 19 (mutable-string) cannot be set since OCaml 5.0

quintet3_zinc=BASE32([$quintet3_zinc])
quintet3=BASE32([$quintet3])

zinc_runtime_id="QUINTET0[]QUINTET1_ZINC${quintet2_zinc}${quintet3_zinc}"
bytecode_runtime_id="QUINTET0${quintet1}${quintet2_byte}${quintet3}"
native_runtime_id="QUINTET0${quintet1}${quintet2_native}${quintet3}"

# Update the values for is_official_release and release_number in
# utils/config.common.ml.in (this is done when tools/autogen is run, not each
# time configure is run!)
m4_syscmd([sed -e '/^let is_official_release =/s/=.*/= ]'\
'm4_if(OCAML__DEVELOPMENT_VERSION,true,false,true)[/' \
    -e '/^let release_number =/s/=.*/= ]OCAML__RELEASE_NUMBER[/' \
    utils/config.common.ml.in > utils/config.common.ml.in.new
mv -f utils/config.common.ml.in.new utils/config.common.ml.in])

# Do not permanently cache the result of flexdll.h
unset ac_cv_header_flexdll_h

# Evaluate install directories
# (this is needed for the OCaml configuration module)
AC_CONFIG_COMMANDS_PRE([
  saved_exec_prefix="$exec_prefix"
  saved_prefix="$prefix"
  prefix="$ocaml_prefix"
  AS_IF([test "x$prefix" = "xNONE"],[prefix="$ac_default_prefix"])
  AS_IF([test "x$exec_prefix" = "xNONE"],[exec_prefix="$prefix"])
  eval "exec_prefix=\"$exec_prefix\""
  # Set variables necessary to create utils/config.generated.ml.
  # $HOST_BINDIR is always the absolute path to the binary directory, in host
  #   format (i.e. potentially with backslashes on Windows).
  # $TARGET_BINDIR can be specified by the caller when building cross-compilers,
  #   and the value then is used unaltered. Otherwise, $TARGET_BINDIR is set to
  #   '.' when the compiler is configured with --with-relative-libdir or the
  #   value of $HOST_BINDIR otherwise.
  # $ocaml_bindir is used in utils/config.generated.ml and is _empty_ if the
  #   compiler is configured with --with-relative-libdir (otherwise the path
  #   would be embedded in config.cmo)
  eval "HOST_BINDIR=\"$ocaml_bindir\""
  AS_IF([test "x$bindir_to_libdir" = 'x'],
    [ocaml_bindir="$HOST_BINDIR"],
    [ocaml_bindir=''])
  AS_IF([test x"$TARGET_BINDIR" = 'x'],
    [AS_IF([test "x$bindir_to_libdir" = 'x'],
      [TARGET_BINDIR="$HOST_BINDIR"],
      [TARGET_BINDIR='.'])])
  eval "ocaml_libdir=\"$ocaml_libdir\""
  AS_IF([test x"$TARGET_LIBDIR" = 'x'],
    [AS_IF([test "x$bindir_to_libdir" = 'x'],
      [TARGET_LIBDIR="$ocaml_libdir"],
      [TARGET_LIBDIR="$bindir_to_libdir"])])
  AS_IF([test x"$launch_method_target" = 'x'],
    [launch_method_target="$launch_method"])
  prefix="$saved_prefix"
  exec_prefix="$saved_exec_prefix"])

# Create ld.conf
AC_CONFIG_COMMANDS([runtime/ld.conf],
  [rm -f runtime/ld.conf
  test x"$ocaml_additional_stublibs_dir" = 'x' || \
    echo "$ocaml_additional_stublibs_dir" > runtime/ld.conf
  if $supports_shared_libraries; then
    echo ".${default_separator}stublibs" >> runtime/ld.conf
  fi
  echo "." >> runtime/ld.conf],
  [ocaml_additional_stublibs_dir=\
'$(echo "$ocaml_additional_stublibs_dir" | sed -e "s/'/'\"'\"'/g")'
  ocaml_libdir='$(echo "$ocaml_libdir" | sed -e "s/'/'\"'\"'/g")'
  default_separator='$default_separator'
  supports_shared_libraries='$supports_shared_libraries'])

# Just before config.status is generated, determine the final values for MKEXE,
# MKDLL, MKMAINDLL and MKEXE_VIA_CC. The final variables controlling these are:
# $mkexe - the linking command and munged CFLAGS + any extra flexlink flags
# $mkexe_exp: same as above but expanded
# $mkdll - the full linking command for DLLs
# $mkdll_exp: same as above but expanded
# $mkmaindll - the full linking command for main program in DLL
# $oc_ldflags $oc_dll_ldflags are handled as $(OC_LDFLAGS) and
# $(OC_DLL_LDFLAGS) and can be overridden in the build.
AC_CONFIG_COMMANDS_PRE([
  # Construct $mkexe
  mkexe="$mkexe_cmd"
  mkexe_exp="$mkexe_cmd_exp"
  AS_IF([test -n "$mkexe_extra_flags"],
    [mkexe="$mkexe $mkexe_extra_flags"
    mkexe_exp="$mkexe_exp $mkexe_extra_flags"])
  # If $mkexe_ldflags_prefix is given, apply it to $oc_ldflags and $oc_dllflags
  # and ensure that LDFLAGS is passed using it. This is used for flexlink. where
  # linker flags need to be prefixed with -link.
  AS_IF([test -n "$mkexe_ldflags_prefix"],[
    AS_IF([test -n "$mkexedebugflag"],
      [mkexedebugflag="${mkexe_ldflags_prefix}${mkexedebugflag}"])
    mkdll_ldflags=""
    AS_IF([test -n "${LDFLAGS}"],
      [for flag in ${LDFLAGS}; do
        mkdll_ldflags="${mkdll_ldflags} ${mkexe_ldflags_prefix}${flag}"
      done
      mkdll_ldflags_exp="$mkdll_ldflags"])
    tmp_oc_ldflags=""
    AS_IF([test -n "${oc_ldflags}"],
      [for flag in ${oc_ldflags}; do
        tmp_oc_ldflags="$tmp_oc_ldflags ${mkexe_ldflags_prefix}${flag}"
      done
      mkdll_ldflags_exp="$mkdll_ldflags_exp $tmp_oc_ldflags"])
    tmp_oc_dll_ldflags=""
    AS_IF([test -n "${oc_dll_ldflags}"],
      [for flag in ${oc_dll_ldflags}; do
        tmp_oc_dll_ldflags="$tmp_oc_dll_ldflags ${mkexe_ldflags_prefix}${flag}"
      done
      mkdll_ldflags_exp="$mkdll_ldflags_exp $tmp_oc_dll_ldflags"])
    mkexe_ldflags=\
"\$(addprefix ${mkexe_ldflags_prefix},\$(OC_LDFLAGS))${mkdll_ldflags}"
    mkexe_ldflags_exp=\
"${tmp_oc_ldflags} ${mkdll_ldflags}"

    mkdll_ldflags="\$(addprefix ${mkexe_ldflags_prefix},\$(OC_DLL_LDFLAGS)) \
${mkdll_ldflags}"
  ],[
    mkdll_ldflags='$(OC_DLL_LDFLAGS) $(LDFLAGS)'
    mkdll_ldflags_exp="${oc_dll_ldflags}"
    AS_IF([test -n "${LDFLAGS}"],
      [mkdll_ldflags_exp="$mkdll_ldflags_exp $LDFLAGS"])
    mkexe_ldflags="\$(OC_LDFLAGS) \$(LDFLAGS)"
    mkexe_ldflags_exp="${oc_ldflags} ${LDFLAGS}"
  ])
  mkexe="$mkexe $mkexe_ldflags"
  mkexe_exp="$mkexe_exp $mkexe_ldflags_exp"
  mkdll="$mkdll $mkdll_ldflags"
  mkdll_exp="$mkdll_exp $mkdll_ldflags_exp"
  mkmaindll="$mkmaindll $mkdll_ldflags_exp"
  mkmaindll_exp="$mkmaindll_exp $mkdll_ldflags_exp"
  mkexe_via_cc_ldflags="${mkexe_via_cc_ldflags_prefix}"
  AS_IF([test -n "${oc_exe_ldflags}"],
    [mkexe_via_cc_ldflags="${mkexe_via_cc_ldflags}${oc_exe_ldflags} "])
  mkexe_via_cc_ldflags="${mkexe_via_cc_ldflags}\$(OC_LDFLAGS) \$(LDFLAGS)"
  # cl requires linker flags after the objects.
  AS_IF([test "$ccomp_type" = 'msvc'],
    [mkexe_via_cc_ldflags=\
"/nologo \$(OUTPUTEXE)\$(1) \$(2) $mkexe_via_cc_ldflags"],
    [mkexe_via_cc_ldflags=\
"$mkexe_via_cc_ldflags \$(OUTPUTEXE)\$(1) \$(2)"])
])

AC_OUTPUT
