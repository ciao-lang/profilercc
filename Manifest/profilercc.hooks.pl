:- module(_, [], [ciaobld(bundlehooks)]).

:- doc(title,  "Bundle Hooks for profilercc").

:- use_module(ciaobld(ciaoc_aux), [clean_tree/1]).
:- use_module(library(pathnames), [path_dirname/2]).
:- use_module(ciaobld(builder_aux), [update_file_from_string/3]).
:- use_module(library(pathnames), [path_relative_to/3]).
:- use_module(library(bundle/bundle_paths), [bundle_path/3]).
:- use_module(library(llists), [flatten/2]).
:- use_module(engine(stream_basic), [absolute_file_name/3]).

% (hook)
lib('lib/profilercc').
% (hook)
prepare_build_bin :-
    gen_decl_auto.
% (hook)
clean_bin :- !,
    % TODO: Remove hook if lib/2 is treated by clean_bin
    clean_tree(~bundle_path(profilercc, 'lib/profilercc')).

% Directory of Spec, relative to the directory of profiler_c (where
% its C code is compiled), so that the options have no path of the tree
h_path(Spec, Path) :-
    absolute_file_name(Spec, File, [file_type(source), access(read)]),
    path_dirname(File, Dir),
    path_relative_to(~bundle_path(profilercc, 'lib/profilercc'), Dir, Path).

% TODO: generalize, share with other foreign code
% TODO: add wrappers for compiler opts instead (ala pp package)
gen_decl_auto :-
    h_path(library(hrtime/hrtime), Path1),
    h_path(library(hashtable/hashtable), Path2),
    flatten(["%Do not edit generated automatically\n\n",
             ":- extra_compiler_opts('-I", ~atom_codes(Path1), "').\n",
             ":- extra_compiler_opts('-I", ~atom_codes(Path2), "').\n"], T),
    % (its time kept when unchanged: profiler_c.pl includes it)
    update_file_from_string(T, ~bundle_path(profilercc, 'lib/profilercc/profilercc_decl_auto.pl'), _).
