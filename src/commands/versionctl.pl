:- module(vctl, [ vctl_cmd/3, vctl_focus/1, vctl_help/1, vctl_help/2,
                  vctl_help_internal/2,
                  % These are internal helpers for other modules to use:
                  vctl_subproj_remote_repo/3,
                  vctl_subproj_local_dir/2
                ]).

:- use_module(library(ansi_term)).
:- use_module(library(filesex)).
:- use_module(library(strings)).
:- use_module(library(http/http_client)).
:- use_module(library(http/http_json)).
:- use_module(library(ssl)).
:- use_module(library(url)).
:- use_module(library(yall)).
:- use_module('../englib').
:- use_module('../dependencies').
:- use_module('../datafmts/cabal_project').
:- use_module('../services/gitforge').
:- use_module('assist/vctl_subproj').
:- use_module(exec_subcmds).

vctl_focus("Version Control Engineering").

vctl_help(Info) :-
    engfile_dir(EngDirV),
    exec_subcmd_help("vctl", ExecHelpI),
    [EngDir, ExecHelp, SIBLING] = [EngDirV, ExecHelpI, 'SIBLING'],
    Info = {|string(EngDir, ExecHelp, SIBLING)||
| Perform an VERSION CONTROL engineering task.
|
| Version control is usually handled by a tool such as git.  However, there
| may be pre- or post-checks or other operations that should be performed in
| conjunction with version control, there may be sub-projects that might or
| might not need to be locally present, and there may be configuration that
| needs to be performed based on the version control operations.
|
| There are typically a number of tools and capabilities built around the
| version control practices and these may vary by individual and may be
| quite complex.  The eng-based version control operations are designed
| to handle the simple, straightforward needs, and should be considered
| supplemental to using the version control tooling directly.
|
| Version control information is specified in one or more .eng files
| in the {EngDir} directory of the project.  These files are typically in
| EQIL format (see the EQIL design document), and have the following structure
| (uppercase is user-specified input):
|
|    vctl =
|      darcs =
|        complement = COMPLEMENT_REPO_PATHS
|      git =
|        URL =
|          remote_CA = any_cert | file(FILENAME) | certificate(TEXT)
|      subproject =
|        NAME =
|          into = PATH
|          repo = REPO_URL
|          rev = BRANCH|TAG|REF
|          subdir = RELDIR
|      post clone = write_cabal_project, jj_init
|
| In normal operations, the vctl command uses the repository information in
| the current working directory and needs no additional configuration.  At
| present, eng supports git and darcs.
|
| The NAME should correspond to the dependency name of that subproject: some
| operations check for and/or order by dependencies, and the dependencies are
| against specific names.  If a subproject is locally cloned, the actual name
| can be used, but if it is not local, checking must fall back on the NAME,
| so they should be identical if possible.
|
| The darcs complement repo is optional. If the current project is using
| darcs for version control, the provided repository paths will automatically
| be supplied along with the --complement flag; this is useful for filtering
| out patches from the upstream repository that should not be considered for
| pulling into the local repository by moving them to the complement repository.
|
| The git URL setting is optional and can help specify certificate authorities
| if the target URL does not validate with a system-managed CA.  The "any_cert"
| setting bypasses verification of the SSL certificate; this is not generally
| adviseable but may be useful in situations where a private certificate is used.
|
| The optional "post clone" specifies zero or more comma-separated operations
| to perform after completing either an "eng vctl subproj clone x" or an
| "eng vctl subproj remove x" operation.  Note that a post-clone operation
| can be specified in project-specific eng specification files or in the
| personal user eng config in the ~/.config/eng directory.
|
| The known post clone operations are:
|
|    * write_cabal_project -- rewrites the cabal.project file in the top directory
|                             to specify either the local directory or the
|                             remote source_repository as the source for that
|                             component.
|
|    * jj_init -- Performs a "jj git init" after a "clone" sub-operation for
|                 a git cloned repository; ignored for other repository types.
|                 Does nothing for a "remove" sub-operation.
|
|
| Subprojects:
| ------------
|
| The subproject is used to specify one or more dependencies for the current
| project.  This information is used in various ways, including: checking out
| the subproject locally for building, tracking dependent versions, etc.  The
| repo is required, into should be a relative directory (default: subproj/NAME)
| and rev is a specific commit reference in the target repo:
|    git: plain tag, branch, or patch
|    darcs: the match pattern or tag:X, hash:X, patch:X, or match:X
|
| The REPO_URL should be in a format recognized by a VCS tool.  The special
| prefix syntax "{{SIBLING}}/" followed by a repo name indicates that the name
| should be found at the same location (i.e. next to) the current repository.
|
| The optional subdir specifies the subdirectory in the repo in which the
| NAME package exists.
|
| Managing cabal.project files:
| -----------------------------
|
| When "write_cabal_project" is specified in the "vctl.post_clone" configuration
| the cabal.project file in the top directory is updated.  The optional
| "cabal_project" section can specify additional configuration information
| to use when managing the cabal.project file:
|
|    cabal_project =
|      exclude = subproj1 subproj2 ...
|      main packages =
|        pkgname = cabal-packages-entry
|        ...
|      extra =
|        settings...
|
| The "exclude" specifies the list of subprojects that are *not* Haskell
| packages and which therefore should not be added to the top-level
| cabal.project file when rewriting it.
|
| The "extra" section specifies settings that are emitted into the
| cabal.project file, with the key as the first line and the value
| as lines indented beneath the key line.  This can be used to set
| flags (globally or package-specific), control building of tests, etc.
|
| Normally the "packages:" section of the cabal.project file contains "."
| to indicate that the top level project contains a package, but this can
| be overridden by a "main packages" setting, where each package specifies
| a directory to be added to the "packages:" section of the file in place
| of the default.
|
| Repository Access:
| ------------------
|
| Frequently, a Personal Access Token (PAT) is needed to access private
| repositories or to avoid rate limiting.  A PAT can be set in an EQIL
| input file (usually in your $HOME/.config/eng directory) as:
|
|    vctl =
|      access token =
|        HOSTNAME = PAT
|        ...
|
|}.

vctl_help("status", "show status of the project (workspace).").
vctl_help("local_status", ["show local-only status of workspace.",
                           "Only shows status of locally cloned repositories",
                           "without relating that status to their remote."
                          ]).
vctl_help("push", "push local changes upstream.").
vctl_help("pull", "pull changes from upstream to local.").
vctl_help("subproj", "display sub-projects (dependencies).") :-
    eng:key(vctl, subproject).
vctl_help("subproj clone", "clone a dependency to a local sub-project.") :-
    eng:key(vctl, subproject).
vctl_help("subproj remove", "remove a local copy of a dependency.") :-
    eng:key(vctl, subproject).
vctl_help("subproj local", "list local subproj clones and their remote.") :-
    eng:key(vctl, subproject).

vctl_help_internal("build_status", "show CI build status").
vctl_help_internal("dependencies", "show project dependencies").

vctl_cmd(Context, [status|Args], [MainSts|SubSts]) :-
    vctl_subcmd(Context, vctl_status, [full|Args], SubSts),
    vcs_tool(Context, VCTool), !,
    vctl_status(Context, VCTool, [full|Args], MainSts), !.
vctl_cmd(Context, [local_status|Args], [MainSts|SubSts]) :-
    vctl_subcmd(Context, vctl_status, [local|Args], SubSts),
    vcs_tool(Context, VCTool), !,
    vctl_status(Context, VCTool, [local|Args], MainSts), !.
vctl_cmd(Context, [push|Args], [Sts|SubSts]) :-
    vctl_subcmd(Context, vctl_push, [Args], SubSts),
    vcs_tool(Context, VCTool), !,
    vctl_push(Context, VCTool, Args, Sts), !.
vctl_cmd(Context, [pull|Args], [Sts|SubSts]) :-
    vctl_subcmd(Context, vctl_pull, [Args], SubSts),
    vcs_tool(Context, VCTool), !,
    vctl_pull(Context, VCTool, Args, Sts), !.

vctl_cmd(Context, ['_',build_status|Args], [Sts|SubSts]) :-
    vctl_subcmd(Context, vctl_build_status, Args, SubSts),
    vcs_tool(Context, VCTool), !,
    vctl_build_status(Context, VCTool, Args, Sts).

vctl_cmd(_Context, ['_',dependencies],
         sts(dependencies, please_specify_subproject('to show dependencies for'))).
vctl_cmd(Context, ['_',dependencies,SubProj|_], Sts) :-
    eng:key(vctl, subproject, SubProj)
    -> show_deps_subproj(Context, SubProj, Sts)
    ; context_engdir(Context, EngDir),
      Sts = unknown(dependencies, unknown_subproject(EngDir, SubProj)).

vctl_cmd(Context, [subproj], sts(subproj, 0)) :-
    vcs_tool(Context, VCTool),
    vctl_subprojects_and_lcldirs(Context, SL),
    !,
    maplist(vctl_subproj_show(Context, VCTool), SL, SP),
    sum_list(SP, TSP),
    length(SL, NSL),
    format('Subprojects: ~w known, ~w present locally~n', [ NSL, TSP ]),
    !.
vctl_cmd(Context, [subproj], unknown(subproj, no_subprojects(Here))) :-
    context_engdir(Context, Here).

vctl_cmd(Context, [subproj,clone], Sts) :-
    vctl_subprojects(Context, SS),  % <- this is expensive, do it only once
    vctl_subproj_cloner_(Context, SS, Sts).
vctl_cmd(Context, [subproj,clone,'ALL'], Sts) :-
    vcs_tool(Context, VCTool),
    !,
    findall(E, vctl_subproj_clone(Context, VCTool, _, E), Sts).
vctl_cmd(Context, [subproj,clone|Args], Sts) :-
    vcs_tool(Context, VCTool),
    !,
    findall(E, (member(N, Args), vctl_subproj_clone(Context, VCTool, N, E)), Sts).

vctl_cmd(Context, [subproj,remove], Sts) :-
    vctl_subprojects(Context, SubProjs), % <- this is expensive, do it only once
    vctl_subproj_remover_(Context, SubProjs, Sts).
vctl_cmd(Context, [subproj,remove,'ALL'], Sts) :-
    vcs_tool(Context, VCTool), !,
    findall(E, (vctl_subproj_remove(Context, VCTool, _, E)), Sts), !.
vctl_cmd(Context, [subproj,remove|Args], Sts) :-
    vcs_tool(Context, VCTool), !,
    findall(E, (member(N, Args), vctl_subproj_remove(Context, VCTool, N, E)), Sts).

vctl_cmd(Context, [subproj,local], Sts) :-
    vctl_subprojects_and_lcldirs(Context, SL),
    !,
    maplist(vctl_subproj_show_local(Context), SL, Sts).
vctl_cmd(Context, [subproj, local], unknown(subproj_local, no_subprojects(Here))) :-
    context_topdir(Context, Here), !.

vctl_cmd(Context, [Cmd|_], vcs_tool_undefined(TopDir)) :-
    member(Cmd, [ status, push ]), !, context_topdir(Context, TopDir).
vctl_cmd(Context, [Cmd|Args], Sts) :-
    exec_subcmd_do(Context, vctl, Cmd, Args, Sts).
vctl_cmd(Context, [Cmd|_], invalid_subcmd(vctl, Context, Cmd)).


vctl_subproj_cloner_(Context, [], unknown(subproj_clone, no_subprojects(Here))) :-
    context_topdir(Context, Here), !.
vctl_subproj_cloner_(_Context, SS, sts(subproj_clone, 1)) :-
    length(SS, NSS),
    format('Please specify one or more subprojects to clone of ~d:~n', [NSS]),
    maplist([S,O]>>format(atom(O), '  * ~w', [S]), SS, OS),
    intercalate(OS, '\n', OSS),
    writeln(OSS),
    writeln('  * ALL'), !.


vctl_subproj_remover_(Context, [], unknown(subproj_rmv, no_subprojects(Here))) :-
    context_topdir(Context, Here), !.
vctl_subproj_remover_(Context, SubProjs, sts(subproj_rmv, sts(subproj_rmv, 1))) :-
    vctl_local_subprojects(Context, SubProjs, SS),
    (SS == []
    -> writeln('No subprojects locally cloned; nothing to remove.')
    ; writeln('Please specify one or more subprojects to remove:'),
      maplist([(S,_),O]>>format(atom(O), '  * ~w', [S]), SS, OS),
      intercalate(OS, '\n', OSS),
      writeln(OSS),
      writeln('  * ALL')
    ), !.

vctl_subproj_show_local(Context, (Name, IntoDir), sts(subproj_local, 0)) :-
    exists_context_subdir(Context, IntoDir),
    !,
    eng:eng(vctl, subproject, Name, repo, Rmt),
    format('LCL:~w:RMT:~w~n', [IntoDir, Rmt]).
vctl_subproj_show_local(_, _, sts(subproj_local, 0)).

% ----------------------------------------------------------------------

jj_init(Context, _, clone, _, TgtDir) :-
    context_subdir(Context, TgtDir, InDir),
    exists_directory(InDir),
    directory_file_path(InDir, '.jj', JJDir),
    exists_directory(JJDir), !.  % Already jj, do nothing
jj_init(Context, _, clone, _, TgtDir) :-
    context_subdir(Context, TgtDir, InDir),
    exists_directory(InDir),
    directory_file_path(InDir, '.git', GITDir),
    exists_directory(GITDir),
    do_exec(Context, 'vcs jj git init', [],
            ["jj git init"], [], InDir, Sts),
    is_success(Sts), !,
    jj_track_remotes(Context, InDir),
    do_exec(Context, 'vcs jj misc accumulator', [],
            ["jj describe -m 'NOPUSH: accumulation of miscellany'"],
            [], InDir, _Sts).
jj_init(_, _, _, _, _).  % No jj init if not a git repo or jj init fails.

jj_track_remotes(Context, InDir) :-
    do_exec(Context, 'vcs jj get remotes', [],
            capture(["jj", "bookmark", "list", "--remote", "origin",
                     "-T", "name++\"@\"++remote++\"\\n\"" ]),
            [], InDir, Remotes),
    findall(R, (member(R, Remotes),
                do_exec(Context, 'vcs jj track git remote',
                        [ 'Rmt' = R ],
                        ["jj bookmark track {Rmt}"], [], InDir, _S)), _RS).

% ----------------------------------------------------------------------
%% Determine the VCS tool used for this project working directory.

% Find the VCS(s) applicable to the TopDir in the context.  Returns one of:
%
%   jj(DIR)                     % DIR contains the .jj directory
%   jj(DIR, forge(URL, Auth))   % Like above, but with git remote origin info
%   git(DIR)                    % DIR contains the .git directory
%   git(DIR, forge(URL, Auth))  % Like above, but with git remote origin info
%                               % where Auth is http_get options
%   darcs(DIR)                  % DIR contains the _darcs directory
%   darcs(DIR, git(..))         % Like above, but with the git backing dir (for dgsync)
%
% ref: VCSTool values

vcs_tool(Context, T) :-
    context_topdir(Context, TopDir),
    vcs_tool_in(Context, TopDir, T).

vcs_tool_in(Context, InDir, Tool) :- vcs_tool_jj(Context, InDir, Tool).
vcs_tool_in(Context, InDir, Tool) :- vcs_tool_git(Context, InDir, Tool).
vcs_tool_in(Context, InDir, Tool) :- vcs_tool_darcs(Context, InDir, Tool).

vcs_tool_jj(Context, InDir, jj(InDir, forge(URL, Auth))) :-
    directory_file_path(InDir, ".jj", VCSDir),
    exists_directory(VCSDir),
    vcs_tool_jj_with_remote(Context, InDir, URL, Auth).

vcs_tool_jj(_Context, InDir, jj(InDir)) :-
    directory_file_path(InDir, ".jj", VCSDir),
    exists_directory(VCSDir).

vcs_tool_jj_with_remote(Context, TgtDir, URL, Auth) :-
    context_subdir(Context, TgtDir, InDir),
    do_exec(Context, 'vcs jj remote',
            [ 'VCSDir' = InDir ],
            capture(["jj", "git", "remote", "list"]),
            [], InDir, Remotes),
    !,
    member(R, Remotes),
    string_concat("origin ", GitForgeURL, R),
    atom_string(URLAtom, GitForgeURL),
    git_remote_url(URLAtom, URL),
    git_repo_AUTH(URL, Auth).

vcs_tool_git(Context, InDir, git(InDir, forge(URL, Auth))) :-
    directory_file_path(InDir, ".git", VCSDir),
    exists_directory(VCSDir),
    vcs_tool_git_with_remote(Context, InDir, URL, Auth).

vcs_tool_git(Context, InDir, git(InDir, forge(URL, Auth))) :-
    directory_file_path(InDir, ".git", VCSFile),
    exists_file(VCSFile),
    read_file_to_string(VCSFile, VCSContents, []),
    string_concat("gitdir: ", _, VCSContents),
    vcs_tool_git_with_remote(Context, InDir, URL, Auth).

vcs_tool_git(_Context, InDir, git(InDir)) :-
    directory_file_path(InDir, ".git", VCSDir),
    exists_directory(VCSDir).

vcs_tool_git_with_remote(Context, InDir, URL, Auth) :-
    context_topdir(Context, TopDir),
    do_exec(Context, 'vcs git remote origin',
            [ 'VCSDir' = InDir ],
            capture(["git", "-C", "{VCSDir}", "remote", "get-url", "origin"]),
            [], TopDir, [GitForgeURL|_]),
    atom_string(URLAtom, GitForgeURL),
    git_remote_url(URLAtom, URL),
    git_repo_AUTH(URL, Auth).


vcs_tool_darcs(Context, InDir, darcs(InDir, GitTool)) :-
    directory_file_path(InDir, "_darcs", VCSDir),
    exists_directory(VCSDir),
    directory_file_path(VCSDir, "prefs", PrefsDir),
    directory_file_path(PrefsDir, "defaultrepo", ReposFile),
    exists_file(ReposFile),
    read_file_to_string(ReposFile, Contents, []),
    split_string(Contents, "\n", "", Repos),
    member(GitDir, Repos),
    vcs_tool_git(Context, GitDir, GitTool), !.

vcs_tool_darcs(_Context, InDir, darcs(InDir)) :-
    directory_file_path(InDir, "_darcs", VCSDir),
    exists_directory(VCSDir).

replace_url_path([], P, [path(P)]).
replace_url_path([path(_)|XS], P, URL) :- !, replace_url_path(XS, P, URL).
replace_url_path([X|XS], P, [X|URL]) :- replace_url_path(XS, P, URL).

replace_url_host([], H, [host(H)]).
replace_url_host([host(_)|XS], H, URL) :- !, replace_url_host(XS, H, URL).
replace_url_host([X|XS], H, [X|URL]) :- replace_url_host(XS, H, URL).


% ----------------------------------------------------------------------
%% VCTL status command

vctl_status(Context, jj(VCSDir), [Scope|_Args], Sts) :-
    !,
    context_topdir(Context, TopDir),
    vctl_subproj_preface(TopDir, Preface),
    writeln(Preface),
    vctl_jj_status(Context, VCSDir, Scope, Sts).
vctl_status(Context, git(VCSDir), [Scope|_Args], Sts) :-
    !,
    context_topdir(Context, TopDir),
    vctl_subproj_preface(TopDir, Preface),
    writeln(Preface),
    vctl_git_status(Context, VCSDir, Scope, Sts).
vctl_status(Context, jj(VCSDir, forge(URL, Auth)), Args, [Sts, BldSts]) :-
    !,
    vctl_status(Context, jj(VCSDir), Args, Sts),
    vctl_build_status(Context, jj(VCSDir, forge(URL, Auth)), Args, BldSts).
vctl_status(Context, git(VCSDir, forge(URL, Auth)), Args, [Sts, BldSts]) :-
    !,
    vctl_status(Context, git(VCSDir), Args, Sts),
    vctl_build_status(Context, git(VCSDir, forge(URL, Auth)), Args, BldSts).
vctl_status(Context, darcs(VCSDir), [Scope|_Args], Sts) :-
    !,
    context_topdir(Context, TopDir),
    vctl_subproj_preface(TopDir, Preface),
    writeln(Preface),
    vctl_darcs_status(Context, VCSDir, Scope, Sts).
vctl_status(Context, darcs(DarcsDir, GitTool), Args, Sts) :-
    !,
    vctl_status(Context, GitTool, Args, GSts),
    vctl_status(Context, darcs(DarcsDir), Args, DSts),
    Sts = [DSts, GSts].
vctl_status(_, Tool, _, 1) :-
    print_message(error, unknown_vcs_tool(Tool)).

% -------------------- jj

vctl_jj_status(Context, TgtDir, local, Sts) :-
    % This one is for the human
    context_subdir(Context, TgtDir, VCSDir),
    do_exec(Context, 'vcs jj status', [], [ 'jj status'], [], VCSDir, ExecSts),
    vctl_jj_status_finalmsg(Context, VCSDir, local, ExecSts, Sts).
vctl_jj_status(Context, VCSDir, full, Sts) :-
    do_exec(Context, 'vcs jj status', [],
            [ 'jj status',
              % jj git fetch will just pull... there is no dry-run option.
              % However, since jj doesn't corrupt current work (like git does) or
              % try to merge changes into a single thread like darcs, this is not
              % harmful, so go ahead.
              'jj git fetch --tracked'
            ],
            [], VCSDir, ExecSts),
    vctl_jj_status_finalmsg(Context, VCSDir, full, ExecSts, Sts).
vctl_jj_status(_, _, Scope, sts(status, 1)) :-
    \+ member(Scope, [ local, full ]),
    print_message(error, invalid_scope(Scope)).

vctl_jj_status_finalmsg(Context, VCSDir, _Any, ExecSts, Sts) :-
    do_exec(Context, 'vcs jj local changes?', [],
            capture([ jj, "log", "-r", "remote_bookmarks().. ~ empty()",
                      "--count" ]),
            [], VCSDir, Out),
    Out == ['0']
    -> Sts = ExecSts % there were no changes
    ; context_reltip(Context, RelTip),
      Sts = [sts(RelTip, end_msg('local changes')), ExecSts].

% -------------------- git

vctl_git_status(Context, VCSDir, local, Sts) :-
    context_topdir(Context, TopDir),
    % This one is for the human
    do_exec(Context, 'vcs git status', [ 'VCSDir' = VCSDir ],
            [ 'git -C {VCSDir} status -s'],
            [], TopDir, ExecSts),
    (is_success(ExecSts)
    -> vctl_git_status_finalmsg(Context, VCSDir, local, ExecSts, Sts)
    ; Sts = ExecSts
    ).
vctl_git_status(Context, VCSDir, full, Sts) :-
    context_topdir(Context, TopDir),
    do_exec(Context, 'vcs git status', [ 'VCSDir' = VCSDir ],
            [ 'git -C {VCSDir} status -s',
              'git -C {VCSDir} fetch --dry-run origin'
            ],
            [], TopDir, Sts).
vctl_git_status(_, _, Scope, sts(status, 1)) :-
    \+ member(Scope, [ local, full ]),
    print_message(error, invalid_scope(Scope)).

vctl_git_status_finalmsg(Context, VCSDir, local, ExecSts, Sts) :-
    context_topdir(Context, TopDir),
    % this one is for the machine
    do_exec(Context, 'vcs git endsts', [ 'VCSDir' = VCSDir ],
            capture(["git", "-C", "{VCSDir}", "diff", "--quiet"]),
            [], TopDir, _)
    -> (do_exec(Context, 'vcs git endsts', [ 'VCSDir' = VCSDir ],
                capture(["git", "-C", "{VCSDir}", "diff", "--quiet", "--cached"]),
                [], TopDir, _)
       -> Sts = ExecSts   % there were no changes
       ; context_reltip(Context, RelTip),
         Sts = [sts(RelTip, end_msg('local changes')), ExecSts]
       )
    ; context_reltip(Context, RelTip),
      Sts = [sts(RelTip, end_msg('local changes')), ExecSts].

% -------------------- darcs

vctl_darcs_status(Context, VCSDir, local, Sts) :-
    context_topdir(Context, TopDir),
    do_exec(Context, 'vcs darcs status', [ 'VCSDir' = VCSDir ],
            "darcs whatsnew --repodir={VCSDir} -l || if [ $? -eq 1 ] ; then true; fi",  % returns 1 if no unrecorded changes
            [], TopDir, ExecSts),
    (do_exec(Context, 'vcs darcs status', [ 'VCSDir' = VCSDir ],
             capture(["darcs", "whatsnew", "--repodir={VCSDir}", "-l"]),
             [], TopDir, _)
    -> (context_reltip(Context, RelTip),
        Sts = [sts(RelTip, end_msg('local changes')), ExecSts]
       )
    ; % completed with error: either no changes or a different problem (e.g. no
      % such dir).  Since we already ran an unadorned darcs command that would
      % have caught such errors, assume here we want to indicate there were no
      % changes
      Sts = ExecSts
    ).
vctl_darcs_status(Context, VCSDir, full, [Sts,PullSts,PushSts]) :-
    vctl_darcs_status(Context, VCSDir, local, Sts),
    % The remote checks are executed separately so that (a) the local changes
    % are still reported even if the remote is inaccessible and (b) local changes
    % determine the result value of this opration.
    context_topdir(Context, TopDir),
    darcs_pull_args(VCSDir, ExtraArgs),
    append(["darcs", "pull", "--repodir={VCSDir}", "-q", "--dry-run"],
           ExtraArgs, DarcsPullCmd),
    (do_exec(Context, 'vcs darcs pull dryrun', [ 'VCSDir' = VCSDir ],
             capture(DarcsPullCmd), [], TopDir, PullOut)
    -> format_lines("~w~n", PullOut),
       ( PullOut = []
       -> PullSts = 0
       ; context_reltip(Context, R),
         PullSts = sts(R, end_msg("pull from remote"))
       )
    ; PullSts = 1
    ),
    (do_exec(Context, 'vcs darcs status', [ 'VCSDir' = VCSDir ],
            capture([ "darcs", "push", "--repodir={VCSDir}", "-q", "--dry-run"]),
            [], TopDir, PushOut),
     format_lines("~w~n", PushOut),
     ( PushOut = []
     -> PushSts = 0
     ; context_reltip(Context, R),
       PushSts = sts(R, end_msg("push local changes"))
     )
    ; PushSts = 1
    ).
vctl_darcs_status(_, _, [Scope|_Args], sts(status, 1)) :-
    \+ member(Scope, [ local, full ]),
    print_message(error, invalid_scope(Scope)).


%% ------------------------------

vctl_build_status(_, _, [local|_Args], 0) :- !.
vctl_build_status(Context, jj(_VCSDir, forge(URL, Auth)), _Args, Sts) :-
    context_topdir(Context, TopDir),
    do_exec(Context, 'jj remote head', [],
            capture(["jj", "log",
                     "-r", "roots(::@ ~ (::tracked_remote_bookmarks()-))",
                     "-T", "commit_id", "-G"
                    ]),
            [], TopDir, [RmtRef]),
    % the forges are git, jj is only local
    git_build_status_url(URL, RmtRef, StatusURL),
    !,
    catch(http_get(StatusURL, RData, [json_object(dict)|Auth]),
          error(existence_error(url, _URL), context(_Message, status(404, _TextSts))),
          jj_build_status_404(URL, RmtRef, RData)
         ),
    !, % no retry of http request on failure in the following
    report_build_status(Context, URL, RData, Sts).
vctl_build_status(Context, git(VCSDir, forge(URL, Auth)), _Args, Sts) :-
    !,
    git_remote_head(Context, VCSDir, Fetch_SHA), % TODO if local git repo, doesn't get *current* remote head, just remote head from this revision!
    git_build_status_url(URL, Fetch_SHA, StatusURL),
    http_get(StatusURL, RData, [json_object(dict)|Auth]),
    !, % no retry of http request on failure in the following
    report_build_status(Context, URL, RData, Sts).
vctl_build_status(Context, darcs(_, Parent), Args, Sts) :-
    !, vctl_build_status(Context, Parent, Args, Sts).
vctl_build_status(_Context, _VCSTool, _Args, 0) :-
    writeln('No build status available').

jj_build_status_404(URL, RmtRef, _{}) :-
    print_message(error, jj_build_status_404(URL, RmtRef)).

report_build_status(_, _, [], []) :- !.
report_build_status(Context, URL, [Data|DS], S) :- % gitlab returns an array of dicts
    get_dict(status, Data, BldStatus),
    get_dict(name, Data, BldName),
    get_dict(ref, Data, BldRef),
    get_dict(allow_failure, Data, FailOK),
    format(string(Name), "~w [~w]", [BldName, BldRef]),
    !,
    show_build_status_(URL, Name, BldStatus, FailOK),
    report_build_status(Context, URL, DS, SS),
    build_final_status(Context, BldStatus, FailOK, SS, S).
report_build_status(_, URL, Rsp, []) :-
    get_dict(workflow_runs, Rsp, []),  % github, no CI
    !,
    show_build_status_(URL, "", "no CI", false).
report_build_status(Context, URL, Rsp, S) :-
    get_dict(workflow_runs, Rsp, Runs),  % github
    !,
    reverse(Runs, [LatestRun|_]),
    github_run_status(LatestRun, BldName, BldStatus),
    show_build_status_(URL, BldName, BldStatus, false),
    build_final_status(Context, BldStatus, false, [], S).
report_build_status(_, URL, _, []) :-
    !,
    show_build_status_(URL, "", "??bldsts??", false).


github_run_status(Run, Name, R) :- get_dict(status, Run, "completed"),
                                   get_dict(conclusion, Run, R),
                                   get_dict(name, Run, Name),
                                   !.
github_run_status(Run, Name, R) :- get_dict(status, Run, R),
                                   get_dict(name, Run, Name),
                                   !.
github_run_status(_, "?action?", "??github??").

show_build_status_(URL, BldName, BldStatus, FailOK) :-
    member(host(RH), URL),
    member(path(RP), URL),
    show_bld_status(RH, RP, BldName, BldStatus, FailOK).


show_bld_status(RH, RP, Name, "success", _) :- show_bld_status_(RH, RP, Name, [bold], "success"), !.
show_bld_status(RH, RP, Name, "running", _) :- show_bld_status_(RH, RP, Name, [bold, fg('#fcec03')], "running"), !.
show_bld_status(RH, RP, Name, "in_progress", _) :- show_bld_status_(RH, RP, Name, [bold, fg('#fcec03')], "running"), !.
show_bld_status(RH, RP, Name, "pending", _) :- show_bld_status_(RH, RP, Name, [bold, fg('#fc8403')], "pending"), !.
show_bld_status(RH, RP, Name, "created", _) :- show_bld_status_(RH, RP, Name, [bold, fg('#fc8403')], "created"), !.
show_bld_status(RH, RP, Name, "skipped", _) :- show_bld_status_(RH, RP, Name, [fg('#0084a3')], "skipped"), !.
show_bld_status(RH, RP, Name, "failed", true) :- show_bld_status_(RH, RP, Name, [fg('#0084a3')], "(failed)"), !.
show_bld_status(RH, RP, Name, "no CI", _) :- show_bld_status_(RH, RP, Name, [fg('#a0a0a0')], "no CI"), !.
show_bld_status(RH, RP, Name, S, true) :- show_bld_status_(RH, RP, Name, [bold, fg("#0084a3")], S), !.
show_bld_status(RH, RP, Name, S, _) :- show_bld_status_(RH, RP, Name, [bold, underline, fg(red)], S).

show_bld_status_(RH, RP, Name, F, S) :-
    ansi_format(F, '~w~t~12|', [S]),
    format('building ~w ~w ~w~n', [RH, RP, Name]).

build_final_status(_, _, true, S, S).
build_final_status(_, BS, _, [], 0) :- member(BS, ["success", "no CI"]), !.
build_final_status(_, BS, _, S, S) :- member(BS, ["success", "no CI"]), !.
build_final_status(Context, BS, _, S, [sts(R, end_msg(M))|S]) :-
    context_reltip(Context, R),
    format(atom(M), 'build ~w', [BS]).


%% --------------------

git_remote_head(_, VCSDir, RmtHeadSHA) :-
    directory_file_path(VCSDir, ".git", GitDir),
    directory_file_path(GitDir, "FETCH_HEAD", FHFile),
    exists_file(FHFile),
    read_file_to_string(FHFile, FHData, []),
    string_length(FHData, FHLen),
    FHLen > 0,
    !,
    split_string(FHData, "\t ", "", [RmtHeadSHA|_]).
git_remote_head(_, VCSDir, RmtHeadSHA) :-
    directory_file_path(VCSDir, ".git", GitDir),
    directory_file_path(GitDir, "HEAD", HRFile),
    exists_file(HRFile),
    read_file_to_string(HRFile, HRData, []),
    grh_(VCSDir, HRData, RmtHeadSHA).
git_remote_head(Context, VCSDir, RmtHead) :-
    % n.b. this is a fallback from the previous matching clause that is not
    % always reliable (the refs/remotes below does not always exist, and it's not
    % clear what a consistent ref would be); warn when using this method.
    print_message(informational, unreliable_git_remote_head(VCSDir)),
    do_exec(Context, 'vcs remote head', [ 'VCSDir' = VCSDir ],
            capture([git, '-C', VCSDir, 'show-ref' ]),
            [], curdir, StdOut),
    member(L, StdOut),
    best_git_remote_ref(VCSDir, L, RmtHead).
best_git_remote_ref(_, L, RmtHead) :-
    split_string(L, "\t ", "", [RmtHead, "refs/remotes/origin/HEAD"]), !.
best_git_remote_ref(_, L, RmtHead) :-
    split_string(L, "\t ", "", [RmtHead, Ref]),
    split_string(Ref, "/", "", ["refs","remotes","origin",_]).
grh_(VCSDir, HRData, RmtHeadSHA) :-
    string_concat("ref: ", RefTail, HRData),
    split_string(RefTail, "\n\r \t", "", [Ref|_]),
    directory_file_path(VCSDir, ".git", GitDir),
    directory_file_path(GitDir, Ref, FHFile),
    exists_file(FHFile),
    !,
    read_file_to_string(FHFile, FHData, []),
    string_length(FHData, FHLen),
    FHLen > 0,
    split_string(FHData, "\n\r\t ", "", [RmtHeadSHA|_]).
grh_(_VCSDir, HRData, RmtHeadSHA) :-
    \+ string_concat("ref: ", _, HRData),
    string_length(HRData, FHLen),
    FHLen > 0,
    split_string(HRData, "\n\r\t ", "", [RmtHeadSHA|_]).

prolog:message(unreliable_git_remote_head(VCSDir)) -->
    [ "Using unreliable fallback to get git remote head SHA from ~w" - [VCSDir]].

%% git_current_branch(Context, VCSDir, CurBranch) :-
%%     do_exec(Context, 'vcs remote head', [ 'VCSDir' = VCSDir ],
%%             capture([git, '-C', VCSDir, status ]),
%%             [], curdir, StdOut),
%%     member(L, StdOut),
%%     split_string(L, " ", "", ["On", "branch", CurBranch]).

git_build_status_url(_, '0000000000000000000000000000000000000000', _) :-
    % Special ref indicating no remote sync (typicall returned from jj)
    !, fail.
git_build_status_url(URL, Fetch_SHA, StatusURL) :-
    member(host(H), URL),
    sub_string(H, _, _, _, "gitlab"),  %% <--- selector
    git_repo_path(URL, PathParts),
    intercalate(PathParts, "%2F", Project),
    intercalate(["api", "v4", "projects", Project,
                 % "repository", "commits", "master" ],  % n.b. needs correct branch name, does not accept SHA
                 % "commits", Fetch_SHA, "status"],  % used to be "builds" instead of "commits";
                 "repository", "commits", Fetch_SHA, "statuses" ],
                "/", SPath),
    string_concat("/", SPath, SPath2),
    string_concat(SPath2, "/", StatusPath),
    replace_url_path(URL, StatusPath, StatusURLP),
    parse_url(StatusURLS, StatusURLP),
    change_252F_into_2F(StatusURLS, StatusURLR),
    atom_string(StatusURL, StatusURLR).

git_build_status_url(URL, Fetch_SHA, StatusURL) :-
    member(host(H), URL),
    sub_string(H, _, _, _, "github"),  %% <--- selector
    git_repo_path(URL, PathParts),
    intercalate(PathParts, "/", RepoPath),
    intercalate(["/repos", RepoPath, "actions", "runs"], "/", SPath),
    replace_url_path(URL, SPath, StatusURLP),
    intercalate(["api", H], ".", APIHost),
    replace_url_host(StatusURLP, APIHost, StatusURLH),
    StatusURLQ = [search([exclude_pull_requests=true,
                          head_sha=Fetch_SHA
                         ])|StatusURLH],
    parse_url(StatusURLS, StatusURLQ),
    atom_string(StatusURL, StatusURLS).

% % The %2F is turned into %252F by parse_url... undo that
change_252F_into_2F(Inp, Out) :-
    sub_string(Inp, SB, 5, SA, "%252F"),
    !,
    sub_string(Inp, 0, SB, _, SBS),
    sub_string(Inp, _, SA, 0, SAS),
    format(string(Nxt), '~w%2F~w', [SBS, SAS]),
    change_252F_into_2F(Nxt, Out).
change_252F_into_2F(Out, Out).

darcs_remote_repo(VCSDir, RepoAddr) :-
    directory_file_path(VCSDir, "_darcs", DarcsDir),
    directory_file_path(DarcsDir, "prefs", PrefsDir),
    directory_file_path(PrefsDir, "defaultrepo", DefRepoFile),
    exists_file(DefRepoFile),
    read_file_to_string(DefRepoFile, DefRepoStr, []),
    string_trim(DefRepoStr, RepoAddr).

darcs_pull_args(VCSDir, ["--complement", DefRepo, ComplRepo]) :-
    eng:key(vctl, darcs, complement),
    !,
    darcs_remote_repo(VCSDir, DefRepo),
    eng:eng(vctl, darcs, complement, ComplRepo).
darcs_pull_args(_, []).


% ----------------------------------------------------------------------

% -------------------- jj

vctl_push(Context, jj(VCSDir), _Args, Sts) :-
    context_subdir(Context, VCSDir, InDir),
    !,
    do_exec(Context, 'vcs jj push', [], [ 'jj git push'], [], InDir, Sts).
vctl_push(Context, jj(VCSDir, forge(_,_)), Args, Sts) :-
    !,
    vctl_push(Context, jj(VCSDir), Args, Sts).


% -------------------- git

vctl_push(Context, git(VCSDir), _Args, Sts) :-
    !,
    context_topdir(Context, TopDir),
    do_exec(Context, 'vcs git push', [ 'VCSDir' = VCSDir ],
            [ 'git -C {VCSDir} push origin'
            ],
            [], TopDir, Sts).
vctl_push(Context, git(VCSDir, forge(_,_)), Args, Sts) :-
    !,
    vctl_push(Context, git(VCSDir), Args, Sts).

%% -------------------- darcs

vctl_push(Context, darcs(VCSDir), _Args, Sts) :-
    !,
    context_topdir(Context, TopDir),
    do_exec(Context, 'vcs darcs push', [ 'VCSDir' = VCSDir ],
            [ 'darcs push --repodir={VCSDir}'
            ],
            [], TopDir, Sts).

vctl_push(Context, darcs(DarcsDir, GitTool), Args, Sts) :-
    !,
    vctl_push(Context, darcs(DarcsDir), Args, DSts),
    (DSts == 0
    -> dgsync(Context, GitTool, Sts), !
    ; Sts = DSts
    ).

%% --------------------

vctl_push(_Context, Tool, _Args, 1) :-
    print_message(error, unknown_vcs_tool(Tool)).

dgsync(Context, git(VCSDir), Sts) :- dgsync(Context, indir(VCSDir), Sts).
dgsync(Context, git(VCSDir, _), Sts) :- dgsync(Context, indir(VCSDir), Sts).
dgsync(Context, indir(VCSDir), Sts) :-
    (eng:eng(vctl, dgsync, signature, Sig)
    -> Cmd = [ "dgsync", '-s', Sig, VCSDir ]
    ; Cmd = [ "dgsync", VCSDir ]
    ),
    do_exec(Context, 'dgsync', [], [Cmd], [], curdir, Sts).

% ----------------------------------------------------------------------

% -------------------- jj

vctl_pull(Context, jj(VCSDir), _Args, Sts) :-
    context_subdir(Context, VCSDir, InDir),
    !,
    do_exec(Context, 'vcs jj pull', [], [ 'jj git fetch --tracked'], [], InDir, Sts).
vctl_pull(Context, jj(VCSDir, forge(_,_)), Args, Sts) :-
    !,
    vctl_pull(Context, jj(VCSDir), Args, Sts).


% -------------------- git

vctl_pull(Context, git(VCSDir), _Args, Sts) :-
    !,
    context_topdir(Context, TopDir),
    do_exec(Context, 'vcs git pull', [ 'VCSDir' = VCSDir ],
            [ 'git -C {VCSDir} pull origin'
            ],
            [], TopDir, Sts).
vctl_pull(Context, git(VCSDir, forge(_,_)), Args, Sts) :-
    !,
    vctl_pull(Context, git(VCSDir), Args, Sts).

% -------------------- darcs

vctl_pull(Context, darcs(VCSDir), _Args, Sts) :-
    !,
    context_topdir(Context, TopDir),
    darcs_pull_args(VCSDir, ExtraArgs),
    intercalate(ExtraArgs, " ", ExtraArgStr),
    format(atom(PullCmd), 'darcs pull --repodir=~w -q ~w',
           [VCSDir, ExtraArgStr]),
    do_exec(Context, 'vcs darcs pull', [ 'VCSDir' = VCSDir ],
            [ PullCmd ], [], TopDir, Sts).

vctl_pull(Context, darcs(DarcsDir, GitTool), Args, Sts) :-
    !,
    dgsync(Context, GitTool, GSts),
    vctl_pull(Context, darcs(DarcsDir), Args, DSts),
    Sts = [DSts, GSts].

% --------------------

vctl_pull(_Context, Tool, _Args, 1) :-
    print_message(error, unknown_vcs_tool(Tool)).

% ----------------------------------------------------------------------
% vctl subproj helpers


vctl_subcmd(Context, Op, Args, SubSts) :-
    context_topdir(Context, TopDir),
    working_directory(OldDir, TopDir),
    setof((S,D), (eng:key(vctl, subproject, S),
                  vctl_subproj_local_dir(S, D),
                  exists_directory(D)
                 ), SDS),
    !,
    vctl_subcmd_each(Context, Op, Args, SDS, SubSts),
    working_directory(_, OldDir).
vctl_subcmd(_, _, _, []).  % setof fails if there is nothing found, fall thru here
vctl_subcmd_each(_Context, _Op, _Args, [], [0]).
vctl_subcmd_each(Context, Op, Args, [(S,D)|SDS], [sts(S,Sts)|SubSts]) :-
    vctl_subproj_context(Context, D, SubContext),
    (vctl_subproj_context_has_engfiles(SubContext)
    -> Sts = 0  % will be handled by a separate ingest_engfiles processing run
    ; vcs_tool(SubContext, VCTool), !,
      call(Op, SubContext, VCTool, Args, Sts)
    ),
    vctl_subcmd_each(Context, Op, Args, SDS, SubSts).

% -------------------- jj

vctl_changes(Context, jj(VCSDir)) :-
    context_subdir(Context, VCSDir, InDir),
    do_exec(Context, 'vcs jj local changes?', [],
            capture([ "jj", "status" ]), [], InDir, Out),
    \+ member('The working copy has no changes.', Out),
    format('There are changes according to jj status: ~w~n', [Out]).
vctl_changes(Context, jj(VCSDir, _)) :-
    context_subdir(Context, VCSDir, InDir),
    do_exec(Context, 'vcs jj unpushed?', [],
            capture([ jj, "log", "-r", "remote_bookmarks().. ~ empty()",
                      "--count" ]),
            [], InDir, Out),
    Out \= ['0'],
    format('There are unpushed via jj log: ~w~n', [Out]).

% -------------------- git

vctl_changes(Context, git(VCSDir)) :-
    do_exec(Context, 'vcs git local changes?', [],
            capture([ "git","-C", VCSDir, "status", "-s" ]),
            [], curdir, Out),
    Out \= [].
vctl_changes(Context, git(VCSDir, _)) :-
    do_exec(Context, 'vcs git unpushed?', ['VCSDir' = VCSDir],
            capture([ git, "-C", VCSDir, "rev-list", "@{upstream}..HEAD" ]),
            [], curdir, Out),
    (Out \= []
    ; vctl_changes(Context, git(VCSDir))
    ).

% -------------------- darcs

vctl_changes(Context, darcs(VCSDir)) :-
    catch(do_exec(Context, 'vcs darcs changes?', [],
                  capture(["darcs", "status", "-s", "-q"]),
                  [], VCSDir, Out),
          _, fail),
    Out \= [].
vctl_changes(Context, darcs(VCSDir)) :-
    do_exec(Context, 'vcs darcs unpushed?', [],
            capture([ "darcs", "push", "--dry-run", "-q" ]),
            [], VCSDir, Out),
    Out \= [].
% --------------------

vctl_changes(Context, darcs(VCSDir, _)) :-
    vctl_changes(Context, darcs(VCSDir)).

% Returns remote address: darcsremote(String), gitremote_http(parse_http URL, Auth), gitremote_ssh(String),
% miscremote(String), or rmtNotSpecified.
vctl_subproj_remote_repo(VCTool, Name, Rmt) :-
    % First, if there is a {SIBLING} entry, try to determine the sibling
    eng:eng(vctl, subproject, Name, repo, Repo),
    string_concat("{SIBLING}/", RepoName, Repo),
    vctl_repo_remote_addr(VCTool, RepoRemote),
    vctl_repo_addr_new_repo(RepoRemote, RepoName, Rmt),
    % If the remote is a directory (i.e. another local checkout), see if that
    % exists... otherwise, this fails an another repo setting for this Name is
    % checked.
    vctl_repo_check_remote_exists_if_dir(Rmt),
    !.
vctl_subproj_remote_repo(_, Name, gitremote_ssh(Rmt)) :-
    % Next, see if there is a remote GIT SSH reference
    eng:eng(vctl, subproject, Name, repo, Rmt),
    string_concat("git@", _, Rmt),
    !.
vctl_subproj_remote_repo(VCTool, Name, Remote) :-
    eng:eng(vctl, subproject, Name, repo, Rmt),
    parse_url(Rmt, URL),
    string_contains(Rmt, "git"),
    !,
    git_rmt_with_auth(VCTool, URL, Remote).
vctl_subproj_remote_repo(darcs(_), Name, darcsremote(Rmt)) :-
    eng:eng(vctl, subproject, Name, repo, Rmt),
    %% Looks like rmtsys:rmtpath ?
    split_string(Rmt, ":", "", Split),
    length(Split, SL),
    SL > 1,
    %% Cannot query for remote _darcs dir, and may not have a local checkout, so
    %% assume this is darcs.
    !.
vctl_subproj_remote_repo(darcs(_), Name, darcsremote(Rmt)) :-
    eng:eng(vctl, subproject, Name, repo, Rmt),
    split_string(Rmt, ":", "", Split),
    length(Split, SL),
    SL = 1,  %% Just a directory reference; is remote dir darcs?
    directory_file_path(Rmt, "_darcs", RDir),
    exists_directory(RDir),
    !.
vctl_subproj_remote_repo(_VCTool, Name, miscremote(Rmt)) :-
    eng:eng(vctl, subproject, Name, repo, Rmt),
    !.
vctl_subproj_remote_repo(_VCTool, _Name, rmtNotSpecified).

git_rmt_with_auth(jj(_, forge(_, Auth)), URL, gitremote(URL, Auth)).
git_rmt_with_auth(git(_, forge(_, Auth)), URL, gitremote(URL, Auth)).
git_rmt_with_auth(_, URL, gitremote(URL, noAuth)).

vctl_repo_remote_addr(jj(_, forge(URL, Auth)), gitremote(URL, Auth)) :- !.
vctl_repo_remote_addr(git(_, forge(URL, Auth)), gitremote(URL, Auth)) :- !.
vctl_repo_remote_addr(darcs(VCSDir, _), darcsremote(Remote)) :-
    darcs_remote_repo(VCSDir, Remote), !.
vctl_repo_remote_addr(darcs(VCSDir), darcsremote(Remote)) :-
    darcs_remote_repo(VCSDir, Remote), !.
vctl_repo_remote_addr(VCTool, _) :-
    print_message(error, no_repo_remote(VCTool)),
    fail.

vctl_repo_check_remote_exists_if_dir(gitremote(_, _)). % just assumes
vctl_repo_check_remote_exists_if_dir(darcsremote(Remote)) :-
    parse_url(Remote, URL),
    member(host(H), URL),
    H \= '',
    !.  % if remote, assume it exists
vctl_repo_check_remote_exists_if_dir(darcsremote(Remote)) :-
    % Not sure the previous clause works, but this should match a Remote like:
    % umbriel:work/SYNC/reponame
    split_string(Remote, ":", "", Split),
    length(Split, 2),
    !. % a darcs SSH remote: assume it exists
vctl_repo_check_remote_exists_if_dir(darcsremote(Remote)) :-
    exists_directory(Remote),
    !.  % local dir, must exist

vctl_repo_addr_new_repo(gitremote(URL, Auth), RepoName, gitremote(NewURL, Auth)) :-
    member(path(Path), URL),
    split_string(Path, "/", "", [Project, _OldRepoName]),
    intercalate([Project, RepoName], "/", NewPath),
    replace_url_path(URL, NewPath, NewURL).
vctl_repo_addr_new_repo(darcsremote(URL), RepoName, darcsremote(NewURL)) :-
    split_string(URL, "/", "", Parts),
    reverse(Parts, [_|RBase]),
    reverse([RepoName|RBase], NewParts),
    intercalate(NewParts, "/", NewURL).

% Convert a vctl_subproj_remote_repo return into a printable string
vctl_subproj_remote_repo_str(rmtNotSpecified, "UNKNOWN") :- !.
vctl_subproj_remote_repo_str(darcsremote(S), R) :-
    string_concat("darcs ", S, R), !.
vctl_subproj_remote_repo_str(gitremote(URL, _), R) :-
    parse_url(R, URL),
    string_contains(R, "git"),
    !.
vctl_subproj_remote_repo_str(gitremote(URL, _), R) :-
    parse_url(S, URL),
    string_concat("git ", S, R),
    !.
vctl_subproj_remote_repo_str(gitremote_ssh(S), S) :-
    string_contains(S, "git"),
    !.
vctl_subproj_remote_repo_str(gitremote_ssh(S), R) :-
    string_concat("git ", S, R), !.
vctl_subproj_remote_repo_str(miscremote(S), S) :- !.
vctl_subproj_remote_repo_str(Rmt, R) :- format(atom(R), '?? ~w', [Rmt]).

% Get the remote revision.  This may be specified via EQIL or may come from some
% other source (e.g. cabal.project, flake.lock, etc.).
vctl_subproj_remote_rev(Name, Rev) :-
    eng:eng(vctl, subproject, Name, rev, Rev).

% ----------------------------------------------------------------------

vctl_subproj_show(Context, VCTool, (Name, IntoDir), IsPresent) :-
    vctl_subproj_preface(Name, Pfc),
    (exists_context_subdir(Context, IntoDir)
    -> IsPresent = 1,
       ansi_format([bold], '~w~`-t> ~w~78|~n', [ Pfc, IntoDir ])
    ; IsPresent = 0,
      vctl_subproj_remote_repo(VCTool, Name, RmtAddr),
      vctl_subproj_remote_repo_str(RmtAddr, Rmt),
      (vctl_subproj_remote_rev(Name, Rev) ; Rev = ""),
      ansi_format([], "~w~` t~w ~w~78|~n", [Pfc, Rmt, Rev])
    ).

% ----------------------------------------------------------------------

vctl_subproj_clone(Context, VCTool, DepName, CloneSts) :-
    eng:key(vctl, subproject, DepName),
    !,
    context_topdir(Context, TopDir),
    working_directory(OldDir, TopDir),
    vctl_subproj_local_dir(DepName, TgtDir),
    file_directory_name(TgtDir, TgtParentDir),
    ensure_context_subdir(Context, TgtParentDir),
    vctl_subproj_clone_into(Context, VCTool, DepName, TgtDir, CloneSts),
    working_directory(_, OldDir).
vctl_subproj_clone(Context, _, DepName,
                   unknown(subproj_clone, unknown_subproject(EngDir, DepName))) :-
        context_engdir(Context, EngDir).

vctl_subproj_clone_into(Context, VCTool, DepName, TgtDir, sts(subproj_clone, 0)) :-
    exists_context_subdir(Context, TgtDir),
    empty_directory(TgtDir),
    !,
    print_message(warning, clone_target_exists(TgtDir, DepName)),
    % Still perform post-clone operation to keep things synchronized: the subproj
    % might have been checked out manually.
    vctl_post_clone(Context, VCTool, clone, TgtDir).
vctl_subproj_clone_into(Context, VCTool, DepName, TgtDir, sts(subproj_clone, CloneSts)) :-
    vctl_subproj_remote_repo(VCTool, DepName, RmtRepo),
    (vctl_subproj_remote_rev(DepName, Rev), ! ; Rev = head),
    vctl_clone(Context, RmtRepo, Rev, TgtDir, CloneSts),
    (CloneSts == 0
    -> vctl_post_clone(Context, VCTool, clone, TgtDir), !
    ; true).

vctl_post_clone(Context, ParentVCTool, VCOp, TgtDir) :-
    context_topdir(Context, TopDir),
    findall(PostClone, (eng:eng(vctl, 'post clone', PostClone),
                        split_string(PostClone, ",", "\t \n", Ops),
                        vctl_post_clone_ops(Context, ParentVCTool, VCOp,
                                            TopDir, TgtDir, Ops)), _).

vctl_post_clone_ops(_, _, _, _, _, []).
vctl_post_clone_ops(Context, ParentVCTool, VCOp, TopDir, TgtDir, [OpStr|Ops]) :-
    atom_string(Op, OpStr),
    % Post clone arguments:
    %  * Context: standard context argument
    %  * ParentVCTool: see "ref: VCSTool values"
    %  * VCOp is an atom: clone, remove
    %  * TopDir is the top-level for the entire eng tree
    %  * TgtDir is the newly cloned (or removed) directory
    call(Op, Context, ParentVCTool, VCOp, TopDir, TgtDir),
    vctl_post_clone_ops(Context, ParentVCTool, VCOp, TopDir, TgtDir, Ops).

vctl_clone(Context, darcsremote(Repo), head, TgtDir, 0) :-
    context_topdir(Context, TopDir),
    do_exec(Context, 'vcs clone',
            [ 'TgtDir' = TgtDir, 'RepoAddr' = Repo ],
            [ 'darcs clone {RepoAddr} {TgtDir}' ],
            [], TopDir, 0), !.
vctl_clone(Context, darcsremote(Repo), Rev, TgtDir, Sts) :-
    split_string(Rev, ":", "", [T,V]),
    !,
    darcs_clone(Context, Repo, T, V, TgtDir, Sts).
vctl_clone(Context, darcsremote(Repo), Rev, TgtDir, Sts) :-
    !,
    darcs_clone(Context, Repo, "match", Rev, TgtDir, Sts).
vctl_clone(Context, gitremote(URL, _), head, TgtDir, 0) :-
    parse_url(Repo, URL),
    context_topdir(Context, TopDir),
    do_exec(Context, 'vcs clone',
            [ 'TgtDir' = TgtDir, 'RepoAddr' = Repo ],
            [ 'git clone {RepoAddr} {TgtDir}' ],
            [], TopDir, 0), !.
vctl_clone(Context, gitremote(URL, _), Rev, TgtDir, 0) :-
    parse_url(Repo, URL),
    context_topdir(Context, TopDir),
    do_exec(Context, 'vcs clone',
            [ 'TgtDir' = TgtDir, 'RepoAddr' = Repo, 'Ref' = Rev ],
            [ 'git clone {RepoAddr} {TgtDir}',
              'git -C {TgtDir} checkout {Ref}'
            ],
            [], TopDir, 0), !.
vctl_clone(Context, gitremote_ssh(URL), head, TgtDir, 0) :-
    context_topdir(Context, TopDir),
    do_exec(Context, 'vcs clone',
            [ 'TgtDir' = TgtDir, 'RepoAddr' = URL ],
            [ 'git clone {RepoAddr} {TgtDir}' ],
            [], TopDir, 0), !.
vctl_clone(Context, gitremote_ssh(URL), Rev, TgtDir, 0) :-
    context_topdir(Context, TopDir),
    do_exec(Context, 'vcs clone',
            [ 'TgtDir' = TgtDir, 'RepoAddr' = URL, 'Ref' = Rev ],
            [ 'git clone {RepoAddr} {TgtDir}',
              'git -C {TgtDir} checkout {Ref}'
            ],
            [], TopDir, 0), !.
vctl_clone(_, Repo, _, TgtDir, 1) :-
    print_message(error, cannot_clone(Repo, TgtDir)).


darcs_clone(Context, Repo, "tag", SelVal, TgtDir, Sts) :-
    !,
    format(atom(X), '-t ~w', [SelVal]),
    context_topdir(Context, TopDir),
    do_exec(Context, 'vcs clone',
            [ 'TgtDir' = TgtDir, 'RepoAddr' = Repo, 'Ref' = X ],
            [ 'darcs clone {Ref} {RepoAddr} {TgtDir}' ],
            [], TopDir, Sts).
darcs_clone(Context, Repo, "hash", SelVal, TgtDir, Sts) :-
    !,
    format(atom(X), '--to-hash=~w', [SelVal]),
    context_topdir(Context, TopDir),
    do_exec(Context, 'vcs clone',
            [ 'TgtDir' = TgtDir, 'RepoAddr' = Repo, 'Ref' = X ],
            [ 'darcs clone {Ref} {RepoAddr} {TgtDir}' ],
            [], TopDir, Sts).
darcs_clone(Context, Repo, "patch", SelVal, TgtDir, Sts) :-
    !,
    format(atom(X), '--to-patch=~w', [SelVal]),
    context_topdir(Context, TopDir),
    do_exec(Context, 'vcs clone',
            [ 'TgtDir' = TgtDir, 'RepoAddr' = Repo, 'Ref' = X ],
            [ 'darcs clone {Ref} {RepoAddr} {TgtDir}' ],
            [], TopDir, Sts).
darcs_clone(Context, Repo, "match", head, TgtDir, Sts) :-
    !,
    context_topdir(Context, TopDir),
    do_exec(Context, 'vcs clone',
            [ 'TgtDir' = TgtDir, 'RepoAddr' = Repo ],
            [ 'darcs clone {RepoAddr} {TgtDir}' ],
            [], TopDir, Sts).
darcs_clone(Context, Repo, "match", SelVal, TgtDir, Sts) :-
    !,
    format(atom(X), '--to-match=~w', [SelVal]),
    context_topdir(Context, TopDir),
    do_exec(Context, 'vcs clone',
            [ 'TgtDir' = TgtDir, 'RepoAddr' = Repo, 'Ref' = X ],
            [ 'darcs clone {Ref} {RepoAddr} {TgtDir}' ],
            [], TopDir, Sts).
darcs_clone(_, _, Sel, SelVal, _, 1) :-
    print_message(error, unknown_darcs_revtype(Sel, SelVal)).

% ----------------------------------------------------------------------

vctl_subproj_remove(Context, VCTool, DepName, Sts) :-
    eng:key(vctl, subproject, DepName),
    !,
    remove_subproj(Context, VCTool, DepName, Sts).
vctl_subproj_remove(Context, _, DepName,
                    unknown(subproj_rmv, unknown_subproject(EngDir, DepName))) :-
    context_engdir(Context, EngDir).

remove_subproj(Context, VCTool, DepName, Sts) :-
    context_topdir(Context, TopDir),
    working_directory(OldDir, TopDir),
    vctl_subproj_local_dir(DepName, TgtDir),
    exists_directory(TgtDir),
    \+ empty_directory(TgtDir),
    !,
    remove_subproj_if_clean(Context, VCTool, DepName, TgtDir, Sts),
    working_directory(_, OldDir).
remove_subproj(_, _, DepName, sts(subproj_rmv, 0)) :-
    vctl_subproj_local_dir(DepName, TgtDir),
    print_message(info, subproj_not_cloned(DepName, TgtDir)).

remove_subproj_if_clean(Context, _VCTool, DepName, TgtDir, sts(subproj_rmv, 1)) :-
    vctl_subproj_context(Context, TgtDir, SPContext),
    vcs_tool(SPContext, TgtDirVCTool),
    vctl_changes(Context, TgtDirVCTool),
    !,
    print_message(error, subproj_not_clean(DepName, TgtDir)).
remove_subproj_if_clean(Context, VCTool, DepName, TgtDir, sts(subproj_rmv, 0)) :-
    vctl_subproj_preface(DepName, Pfc),
    format('~w~w~n', [ Pfc, TgtDir ]),
    delete_directory_and_contents(TgtDir),
    format('Local copy (~w) removed.~n', [TgtDir]),
    vctl_post_clone(Context, VCTool, remove, TgtDir).


% ----------------------------------------------------------------------

show_deps_subproj(Context, SubProj, sts(dependencies, subproj_not_cloned(SubProj, TgtDir))) :-
    context_topdir(Context, TopDir),
    working_directory(OldDir, TopDir),
    vctl_subproj_local_dir(SubProj, TgtDir),
    \+ exists_context_subdir(Context, TgtDir),
    working_directory(_, OldDir).
show_deps_subproj(Context, SubProj, sts(dependencies, 0)) :-
    context_topdir(Context, TopDir),
    working_directory(OldDir, TopDir),
    vctl_subproj_local_dir(SubProj, TgtDir),
    get_dependency_checker(Context, TgtDir, _Name, DepChecker),
    findall(K, mk_subdep(Context, SubProj, DepChecker, K), KnownSubs),
    sort_subprojects(KnownSubs, DepEntries,
                     entry{ entMyDepName: vctl:checksub_name,
                            entDepChecker: vctl:checksub_checker
                          }),
    !,
    maplist(checksub_entry, DepEntries, Deps),
    length(Deps, NDeps),
    format('~w Local Dependencies: ~w~nTotal = ~w~n', [SubProj, Deps, NDeps]),
    working_directory(_, OldDir).

mk_subdep(Context, E, C, R) :-
    eng:key(vctl, subproject, K),
    \+ K = E,
    mk_subdep_(Context, C, K, R).
mk_subdep_(Context, C, K, checksub(K, KN, KC)) :-
    vctl_subproj_local_dir(K, KDir),
    get_dependency_checker(Context, KDir, KN, KC),
    call(C, KN),
    !.
mk_subdep_(_, C, E, plainsub(E)) :-
    % This checks the dependency against the vctl_subproj name, not the internal
    % name.  This isn't quite right, but since the subproj is not checked out to
    % get the actual name, this is as close as we can come.
    call(C, E).

checksub_name(checksub(_, N, _), N).
checksub_name(plainsub(N), N).

checksub_checker(checksub(_, _, C), C).

checksub_entry(checksub(E, _, _), E).
checksub_entry(plainsub(E), E).

% ----------------------------------------------------------------------

prolog:message(unknown_vcs_tool(Tool)) -->
    [ 'Unknown VCS tool: ~w.  Unable to perform action' - [ Tool ] ].
prolog:message(vcs_tool_undefined(TopDir)) -->
    [ 'Unable to determine the VCS tool to use (e.g. git, darcs) in ~w'-[TopDir]
    ].
prolog:message(please_specify_subproject(For)) -->
    [ 'Please specify a subproject ~w.' - [For] ].
prolog:message(unknown_subproject(EngDir, ProjName)) -->
    [ 'VCTL sub-project "~w" not defined in ~w files.' - [ ProjName, EngDir ] ].
prolog:message(clone_target_exists(TgtDir, FromLoc)) -->
    [ 'Cannot clone ~w into ~w: target directory already exists' - [ FromLoc, TgtDir ] ].
prolog:message(cannot_clone(Repo, TgtDir)) -->
    [ 'Failed to clone ~w into ~w' - [ Repo, TgtDir ] ].
prolog:message(no_repo_remote(VCTool)) --> ['No remote repo for ~w' - [VCTool]].
prolog:message(no_subprojects(In)) --> ['No known subprojects for ~w' - [In]].
prolog:message(unknown_darcs_revtype(Spec, Val)) -->
    [ 'Unknown revision specification type "~w" for: ~w' - [ Spec, Val ]].
prolog:message(subproj_not_cloned(DepName, TgtDir)) -->
    [ 'Subproject ~w is not currently locally cloned (into ~w)' - [ DepName, TgtDir ]].
prolog:message(subproj_not_clean(DepName, TgtDir)) -->
    [ 'Local changes to subproject ~w in ~w; not removing!' - [ DepName, TgtDir ]].
prolog:message(invalid_scope(Scope)) -->
    [ 'Implementation error: unrecognized scope: ~w' - [ Scope ]].
prolog:message(jj_build_status_404(URL, RmtRef)) -->
    { member(host(RH), URL),
      member(path(RP), URL)
    },
    [ 'Remote at ~w ~w returned 404 for ref ~w:~n  ?? Is jj @ on the same branch as the remote bookmark?'
      - [ RH, RP, RmtRef ]].
