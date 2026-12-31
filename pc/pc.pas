{******************************************************************************
                                                                             
PC - PASCAL COMPILER SHELL                           
                                                                             
Copyright (C) 2001 S. A. Moore                        
                                                                             
Written 4/01                                   
                                                                             
PC is a Pascal compilation shell. It examines the file given it, and forms  
a dependency tree by looking at all the files that appear in "uses" or      
"joins" statements. Then, the dates and times are checked against the       
object files, and components rebuilt as required.                           
The command line is:                                                        
                                                                             
pc program [-option]...                                                     
                                                                             
Options:                                                                    
                                                                             
    -t or -tree - List the dependency tree.                                     
                                                                             
    -a or -action - List the actions taken (commands performed)                 
                                                                             
    -d or -dry - Do not actually perform anything. Used with -action to get a   
                 list of what is going to happen before actually running the
                 operation.      
                                                                             
    -r or -rebuild - Treat all files as needing to be rebuilt.                  
                                                                             
    -el or -errorlimit=n - Passthrough option to limit errors.                  
                                                                             
    -nrf or -noreference - Passthrough option to remove reference checking.     
                                                                             
    -u or -uses=path - Direct specification of uses path.                       
                                                                             
 Currently contains some Windows dependencies, which need to be removed:     
                                                                             
    1. Relys on directly outputting windows commands.                           
                                                                             
    2. Relys on windows mode paths.                                             
                                                                             
 Remaining "to do" items:                                                    
                                                                             
    1. Implement packages.                                                      
                                                                             
    2. Have pc check what type the target file is, and if a module, perform     
       a compile without a link.                                                   
                                                                             
******************************************************************************}

program pc(output, command);

joins

{ parser library }  parse,
{ os extentions }   services,
{ pascal scanner }  scanner;

uses

{ version numbers } version,
{ string library }  strings;


{ abort program }
label 99;

const

{ name of base libary }            serlib = 'psystem';
{ name of terminal library }       terminallib = 'terminal';
{ name of graphical library }      graphicslib = 'graphics';
{ libs that can be substituted for standard serial library }
                                   iolibnams = 'terminal graphics windowc';
{ libs that run in a separate window }
                                   windowlibs  = 'graphics';
{ name of sound library }          soundlib = 'sound';
{ name of network library }        networklib = 'network';
{ name of services library }       serviceslib = 'services';
{ maximum length of command line } cmdmax = 250;
{ maximum length of filename }     filmax = 1000;
{ maximum size of input line }     maxlin = 2000;
{ default windows executable stack reserve in bytes. The PE default is 2mb,
  a quarter of the linux 8mb default, too small for the recursive descent
  compiler on a large source. Set to the linux default so deep recursion that
  fits on linux also fits on windows. Overridable with -stacksize= or the
  'stacksize' instruction file command. }
                                   stacksizedef = 8388608;

type

{ index for filename }             filinx = 1..filmax;
{ filename }                       filnam = packed array [filinx] of char;
{ index for text line }            lininx = 1..maxlin;
{ a text line }                    linbuf = packed array [lininx] of char;
{ pointer to file entry }          filept = ^filety;
{ pointer to file linkage entry }  fllptr = ^fillet;
{ file information entry }
filety = record

   { filename }                    name:   filnam;
   { time of last modification }   modify: integer;
   { requires rebuilding }         rebld:  boolean;
   { file is excluded or exists in an excluded directory }
                                   excl:   boolean;
   { file contains code }          code:   boolean;
   { next stack entry }            stack:  filept;
   { linkage list }                link:   fllptr;
   { placed in link list }         list:   boolean;
   { is program/module }           pgm:    boolean;
   { intermediate file entry }     inte:   filept;
   { assembly file entry }         asme:   filept;
   { object file entry }           obje:   filept;
   { archive file entry }          arce:   filept;
   { executable file entry }       exec:   filept;
   { packaged within this module } pkg:    filept

end;
{ file linkage entry }
fillet = record

   { link to used entry }          ref:  filept;
   { next entry link }             next: fllptr

end;
{ pointer to file list entry }     lstptr = ^lstety;
{ file list entry }
lstety = record

   { filename }                    name: pstring;
   { next link }                   next: lstptr

end;
{ packaging entry }                pkgptr = ^pkgety;
{ library packing spec }
pkgety = record

   { name of root package }        name: pstring;
   { list of contained packages }  lst:  lstptr;
   { next entry in list }          next: pkgptr

end;
{ hosts tree copy entry }          cpyptr = ^cpyety;
{ hosts tree copy }
cpyety = record

   { source file }                 src:  pstring;
   { destination file }            dst:  pstring;
   { next link }                   next: cpyptr

end;
{ filename extention }             ext = packed array [1..3] of char;

var

{ handle for command parsing }              cmdhan:  parse.parhan;
{ error holder }                           err:     boolean;
{ valid file characters }                  valfch:  schar;
{ file information stack }                 filstk:  filept;
{ target program name }                    prgnam:  filnam;
{ path components }                        p, n, e: filnam;
{ path of module files }                   modpth:  filnam;
{ path to place generated components }      bldpth:  filnam;
{ these are pc internal flags }
{ verbose flag (also gets passed through) }
                                           fverb:   boolean;
{ list dependency tree }                   ftree:   boolean;
{ list actions }                           fact:    boolean;
{ do not perform actions }                 fdry:    boolean;
{ rebuild all }                            frebld:  boolean;
{ generate documentation }                 fdoc:    boolean;
{ generate html documentation }            fhtml:   boolean;
{ print help }                             fhelp:   boolean;
{ no graphical windows mode }              fngwin:  boolean;
{ link the executable statically }         fstatic, sstatic: boolean;
{ default to terminal mode }               fdeftrm: boolean;
{ default to graphical mode }              fdefgra: boolean;
{ compile for pint (interpreter) }         fpint, spint:   boolean;
{ compile for pmach (interpreter) }        fpmach, spmach:  boolean;
{ compile for cmach (interpreter) }         fcmach, scmach:  boolean;
{ compile for package mode }               fpack, spack:   boolean;
{ compile for pgen mode (executable) }     fpgen, spgen:   boolean;
{ pgen mode through the LLVM IR target }   fllvm, sllvm:   boolean;
{ an output mode came from the command line } smode:          boolean;
{ target machine: the architecture and the bit size, the two knobs of a
  cross build through the LLVM target (the deck's calling convention is the
  other, native generators' knob). Defaults to the build host. }
fx86, sx86:     boolean;
farm, sarm:     boolean;
friscv, sriscv: boolean;
fbit32, sbit32: boolean;
fbit64, sbit64: boolean;
{ these are "pass through" options, options meant for programs we execute }
{ generate coff symbols }                  fsymcof: boolean;
{ passthrough options: these have "set/not set indicators }
fprtlab,     sprtlab:     boolean;
flstcod,     slstcod:     boolean;
fchk,        schk:        boolean;
fprtlabdef,  sprtlabdef:  boolean;
fsourceset,  ssourceset:  boolean;
fvarblk,     svarblk:     boolean;
fexperror,   sexperror:   boolean;
fecholine,   secholine:   boolean;
flist,       slist:       boolean;
fbreakheap,  sbreakheap:  boolean;
frecycle,    srecycle:    boolean;
fchkoverflo, schkoverflo: boolean;
fchkreuse,   schkreuse:   boolean;
fchkundef,   schkundef:   boolean;
freference,  sreference:  boolean;
fiso7185,    siso7185:    boolean;
fprttables,  sprttables:  boolean;
fundestag,   sundestag:   boolean;
fchkvar,     schkvar:     boolean;
fdebug,      sdebug:      boolean;
fdebugflt,   sdebugflt:   boolean;
fdebugsrc,   sdebugsrc:   boolean;
fprtlex,     sprtlex:     boolean;
fprtdisplay, sprtdisplay: boolean;
flineinfo,   slineinfo:   boolean;
fmrklin,     smrklin:     boolean;
famd64sysv,  samd64sysv:  boolean;
fwindows,    swindows:    boolean;
{ win64 came from the host, not the user } dwindows: boolean;
farm64sysv,  sarm64sysv:  boolean;
{ host selection overrides }
fhlinux,     shlinux:     boolean;
fhbsd,       shbsd:       boolean;
fhwindows,   shwindows:   boolean;
fhmac,       shmac:       boolean;
{ tool executable selection: run the toolchain programs from a host cell's
  bin directory in the hosts tree instead of the regular bin directory }
flinuxexe,   slinuxexe:   boolean;
fbsdexe,     sbsdexe:     boolean;
fwindowsexe, swindowsexe: boolean;
fmacexe,     smacexe:     boolean;
{ error file passthrough }
errfil:      filnam;
serrfil:     boolean;
{ listing file passthrough (--list=<file>) }
listfil:     filnam;
slistfil:    boolean;

{ head entry pointer }                     hp:      filept;
{ link order list }                        lnklst:  filnam;
{ files to process count }                 filcnt:  integer;
{ file actions list }                      filact:  fllptr;
{ actions count }                          actcnt:  integer;
{ executive needs rebuilding }             excrbl:  boolean;
{ program path }                           pgmpath: filnam;
{ user path }                              usrpath: filnam;
{ current path }                           curpath: filnam;
{ target path }                            tarpath: filnam;
{ temp filename holding }                  tmpnam:  filnam;
{ exclude list }                           exclude: lstptr;
{ packaging list }                         package: pkgptr;
{ hosts tree copy list }                   copies:  cpyptr;
{ host identifier (psystem_host code) }    hostid:  integer;
{ C compiler/linker driver command }       ccname:  filnam;
{ code generator command }                 cgname:  filnam;
{ compiler command }                       cpname:  filnam;
{ executable file extension }              exeext:  filnam;
{ windows executable stack reserve, bytes } stksiz:  integer;
{ stack reserve was set on the command line } sstksiz: boolean;
{ a graphical window library exists }      windowed:  boolean;
{ the terminal library is the I/O library } terminaled: boolean;
{ the sound library is used }              sounded:   boolean;
{ the network library is used }            networked: boolean;
{ the services library is used }           serviced:  boolean;
{ an alternate standard I/O library exists }
                                           siolib:  boolean;
{ exit has error }                         errexit: boolean;

procedure logfil(view fn: string; var hp: filept); forward;

{******************************************************************************

Flag program error

Outputs an error message, flags an error on exit, and exits the program.
Takes from one to 5 parameters, which are embedded with '%' markers. Each
parameters corresponds to the position of the mark in the first string.

******************************************************************************}

{ host and calling convention queries from psystem: the world this pc was
  built for. See cross_compile.md for the codes. }
function psystem_host: integer; cexternal;
function psystem_callcon: integer; cexternal;

procedure error(view es, s1, s2, s3, s4, s5: string);

var i: integer; { string index }
    c: integer; { parameter count }

begin

    write('*** pc: Error: '); { output preamble }
    i := 1; { set 1st string position }
    c := 1; { set 1st parameter }
    while i <= max(es) do begin

        if es[i] = '%' then begin

            case c of { parameter }

                1: write(s1:*);
                2: write(s2:*);
                3: write(s3:*);
                4: write(s4:*);
                5: write(s5:*)

            end;
            c := c+1 { next parameter }

        end else write(es[i]);
        i := i+1 { next string character }

    end;
    writeln;
    errexit := true; { flag exit error }
    goto 99

end;
 
overload procedure error(view es: string); 
begin error(es, '', '', '', '', '') end;
overload procedure error(view es, s1: string); 
begin error(es, s1, '', '', '', '') end;
overload procedure error(view es, s1, s2: string); 
begin error(es, s1, s2, '', '', '') end;
overload procedure error(view es, s1, s2, s3: string); 
begin error(es, s1, s2, s3, '', '') end;
overload procedure error(view es, s1, s2, s3, s4: string); 
begin error(es, s1, s2, s3, s4, '') end;

{******************************************************************************

Check options

Checks if a sequence of options is present in the input, and if so, parses and
processes them. An option is a '-' followed by the option identifier.
The identifier must be one of the valid options. Further processing may occur,
on input after the option, depending on the option specified (see the
handlers). Consult the operator's manual for full option details.

******************************************************************************}

procedure paropt;

var w:      filnam; { word holder }
    err:    boolean; { error flag holding }
    optfnd: boolean; { option found }
    setpos: boolean; { option had a '+' suffix }
    setneg: boolean; { option had a '-' suffix }

{ set true/false flag }

procedure setflg(view a, n: string; var f, s: boolean);

var ts: packed array [1..40] of char; { string holder }

begin

   if compp(w, n) or compp(w, a) then begin

      f := true; { perform true }
      s := true; { set this option found }
      optfnd := true; { set option found }
      if setpos then f := true; { honor a +/- suffix }
      if setneg then f := false

   end else begin { try false cases }

      copy(ts, 'n'); { form negative }
      cat(ts, n);
      if compp(w, ts) then begin

         f := false; { perform false }
         s := true; { set this option found }
         optfnd := true { set option found }

      end else begin

         copy(ts, 'n'); { form negative }
         cat(ts, a);
         if compp(w, ts) then begin

            f := false; { perform false }
            s := true; { set this option found }
            optfnd := true { set option found }

         end

      end

   end

end;

overload procedure setflg(view n: string; var f, s: boolean);

begin

   setflg('', n, f, s)

end;

overload procedure setflg(view a, n: string; var f: boolean);

var s: boolean;

begin

   setflg(a, n, f, s)

end;

overload procedure setflg(view n: string; var f: boolean);

begin

   setflg('', n, f)

end;

begin

   parse.skpspc(cmdhan); { skip spaces }
   { options lead with '-' on every platform, matching the parcmd convention
     used by the rest of the toolchain. The windows option character '/'
     would collide with unix style paths when the windows tools are driven
     under an exe emulator. }
   while parse.chkchr(cmdhan) = '-' do begin { parse option }

      optfnd := false; { set no option found }
      parse.getchr(cmdhan); { skip option marker }
      { allow double option character }
      if parse.chkchr(cmdhan) = '-' then parse.getchr(cmdhan);
      parse.parlab(cmdhan, w, err); { parse option label }
      if err then error('Invalid option "%"', w);
      { allow +/- suffix on option, honoring its polarity }
      setpos := false; setneg := false;
      if (parse.chkchr(cmdhan) = '+') or
         (parse.chkchr(cmdhan) = '-') then begin
         if parse.chkchr(cmdhan) = '-' then setneg := true else setpos := true;
         parse.getchr(cmdhan)
      end;
      setflg('v',  'verbose',  fverb); { verbose mode }
      setflg('t',  'tree',     ftree); { list dependency tree }
      setflg('a',  'action',   fact); { list actions }
      setflg('d',  'dry',      fdry); { don't perform actions }
      setflg('r',  'rebuild',  frebld); { rebuild everything }
      setflg('doc', 'document', fdoc); { generate documentation }
      setflg('html', fhtml); { generate html documentation }
      setflg('h', 'help', fhelp); { print help }
      { set output modes }
      spint := false; spmach := false; scmach := false; spack := false; 
      spgen := false;
      setflg('pint', fpint, spint); { compile for pint (interpreter) }
      setflg('pmach', fpmach, spmach); { compile for pmach (interpreter) }
      setflg('cmach', fcmach, scmach); { compile for cmach (interpreter) }
      setflg('package', fpack, spack); { compile for package mode }
      setflg('pgen', fpgen, spgen); { compile for pgen mode (executable) }
      setflg('llvm', fllvm, sllvm); { pgen mode through the LLVM IR target }
      { output modes need to be exclusive. The llvm mode is the executable
        (pgen) mode with the LLVM code generator and clang in place of pgen
        and gcc, so it sets pgen mode as well. }
      if spint then begin fpint := true; fpmach := false; fcmach := false; 
                          fpack := false; fpgen := false end;
      if spmach then begin fpint := false; fpmach := true; fcmach := false; 
                           fpack := false; fpgen := false end;
      if scmach then begin fpint := false; fpmach := false; fcmach := true; 
                           fpack := false; fpgen := false end;
      if spack then begin fpint := false; fpmach := false; fcmach := false; 
                          fpack := true; fpgen := false end;
      if spgen then begin fpint := false; fpmach := false; fcmach := false; 
                          fpack := false; fpgen := true; fllvm := false end;
      if sllvm then begin fpint := false; fpmach := false; fcmach := false; 
                          fpack := false; fpgen := true; fllvm := true end;
      { the command line outranks the instruction files: an llvm or nllvm
        instruction there applies only when no mode came from here }
      if spint or spmach or scmach or spack or spgen or sllvm then smode := true;
      spint := false; spmach := false; scmach := false; spack := false; 
      spgen := false; sllvm := false;
      { keep terminal window for graphical window application }
      setflg('ktw', 'keepterminalwindow', fngwin);
      setflg('sc', 'symcoff', fsymcof); { generate coff symbols }
      setflg('static', fstatic, sstatic); { -static or -nstatic }
      setflg('dt', 'defaultterminal', fdeftrm); { default to terminal mode }
      setflg('dg', 'defaultgraphical', fdefgra); { default to graphical mode }
      { passthrough options for the compiler. Note most of these are the long
        options so they don't conflict with pc short options. }
      setflg('prtlab',          fprtlab,     sprtlab);
      setflg('lstcod',          flstcod,     slstcod);
      setflg('chk',             fchk,        schk);
      setflg('prtlabdef',       fprtlabdef,  sprtlabdef);
      setflg('sourceset',       fsourceset,  ssourceset);
      setflg('varblk',          fvarblk,     svarblk);
      setflg('experror',        fexperror,   sexperror);
      setflg('echoline',        fecholine,   secholine);
      setflg('l', 'list',       flist,       slist);
      setflg('breakheap',       fbreakheap,  sbreakheap);
      setflg('recycle',         frecycle,    srecycle);
      setflg('o', 'chkoverflo', fchkoverflo, schkoverflo);
      setflg('chkreuse',        fchkreuse,   schkreuse);
      setflg('chkundef',        fchkundef,   schkundef);
      setflg('reference',       freference,  sreference);
      setflg('s', 'iso7185',    fiso7185,    siso7185);
      setflg('prttables',       fprttables,  sprttables);
      setflg('undestag',        fundestag,   sundestag);
      setflg('chkvar',          fchkvar,     schkvar);
      setflg('debug',           fdebug,      sdebug);
      setflg('a', 'debugflt',   fdebugflt,   sdebugflt);
      setflg('f', 'debugsrc',   fdebugsrc,   sdebugsrc);
      setflg('prtlex',          fprtlex,     sprtlex);
      setflg('prtdisplay',      fprtdisplay, sprtdisplay);
      setflg('lineinfo',        flineinfo,   slineinfo);
      setflg('mrkasslin',       fmrklin,     smrklin);
      setflg('amd64_sysv',      famd64sysv,  samd64sysv);
      setflg('win64',           fwindows,    swindows);
      setflg('arm64_sysv',      farm64sysv,  sarm64sysv);
      { target machine selection: the architecture and the bit size, each
        group exclusive }
      sx86 := false; sarm := false; sriscv := false;
      sbit32 := false; sbit64 := false;
      setflg('x86',             fx86,        sx86);
      setflg('arm',             farm,        sarm);
      setflg('riscv',           friscv,      sriscv);
      setflg('bit32',           fbit32,      sbit32);
      setflg('bit64',           fbit64,      sbit64);
      if sx86 then begin fx86 := true; farm := false; friscv := false end;
      if sarm then begin fx86 := false; farm := true; friscv := false end;
      if sriscv then begin fx86 := false; farm := false; friscv := true end;
      if sbit32 then begin fbit32 := true; fbit64 := false end;
      if sbit64 then begin fbit32 := false; fbit64 := true end;
      { host selection (overrides the runtime detection) }
      setflg('linux',           fhlinux,     shlinux);
      setflg('bsd',             fhbsd,       shbsd);
      setflg('windows',         fhwindows,   shwindows);
      setflg('mac',             fhmac,       shmac);
      { tool executable selection: run the toolchain programs (pcom, pgen,
        genobj, pint) from the given host cell's bin directory in the hosts
        tree instead of the regular bin directory. Independent of the host
        and target selections: a linux pcom can build with cross compiled
        libraries, and the windows executables (under an exe emulator) can
        deliver linux products. }
      slinuxexe := false; sbsdexe := false; swindowsexe := false;
      smacexe := false;
      setflg('linuxexe',        flinuxexe,   slinuxexe);
      setflg('bsdexe',          fbsdexe,     sbsdexe);
      setflg('windowsexe',      fwindowsexe, swindowsexe);
      setflg('macexe',          fmacexe,     smacexe);
      { the executable selections are exclusive }
      if slinuxexe then begin flinuxexe := true; fbsdexe := false;
                              fwindowsexe := false; fmacexe := false end;
      if sbsdexe then begin flinuxexe := false; fbsdexe := true;
                            fwindowsexe := false; fmacexe := false end;
      if swindowsexe then begin flinuxexe := false; fbsdexe := false;
                                fwindowsexe := true; fmacexe := false end;
      if smacexe then begin flinuxexe := false; fbsdexe := false;
                            fwindowsexe := false; fmacexe := true end;
      { non-flag options }
      if compp(w, 'modulepath') or
         compp(w, 'mp') then begin

         optfnd := true;
         parse.skpspc(cmdhan); { skip spaces }
         if parse.chkchr(cmdhan) <> '=' then { should have '=' }
            error('missing "="');
         parse.getchr(cmdhan); { skip '=' }
         parse.parwrd(cmdhan, modpth, err); { get path }
         if err then error('Invalid module path "%"', modpth)

      end;
      { build path: where generated components are placed }
      if compp(w, 'buildpath') or
         compp(w, 'bp') then begin

         optfnd := true;
         parse.skpspc(cmdhan); { skip spaces }
         if parse.chkchr(cmdhan) <> '=' then { should have '=' }
            error('missing "="');
         parse.getchr(cmdhan); { skip '=' }
         parse.parwrd(cmdhan, bldpth, err); { get path }
         if err then error('Invalid build path "%"', bldpth)

      end;
      { stack size: the windows executable stack reserve in bytes (accepts a
        decimal, or a $/&/% radix prefixed, number) }
      if compp(w, 'stacksize') then begin

         optfnd := true;
         parse.skpspc(cmdhan); { skip spaces }
         if parse.chkchr(cmdhan) <> '=' then { should have '=' }
            error('missing "="');
         parse.getchr(cmdhan); { skip '=' }
         parse.parnum(cmdhan, stksiz, 10, err); { get size }
         if err then error('Invalid stack size');
         sstksiz := true { a command line size wins over an instruction file }

      end;
      { error file: passthrough to pcom only }
      if compp(w, 'errfile') or compp(w, 'ef') then begin

         optfnd := true;
         parse.skpspc(cmdhan); { skip spaces }
         if parse.chkchr(cmdhan) <> '=' then { should have '=' }
            error('missing "="');
         parse.getchr(cmdhan); { skip '=' }
         if parse.chkchr(cmdhan) = '"' then
            parse.parstr(cmdhan, errfil, err)
         else
            parse.parfil(cmdhan, errfil, false, err);
         if err then error('Invalid error filename "%"', errfil);
         serrfil := true

      end;
      { listing to file: --list=<file> (or -l=<file>) is passed through to pcom,
        which writes the full source listing there instead of standard output.
        The = form supersedes the plain -list+ flag. }
      if (compp(w, 'list') or compp(w, 'l')) and (parse.chkchr(cmdhan) = '=') then
      begin

         optfnd := true;
         parse.getchr(cmdhan); { skip '=' }
         if parse.chkchr(cmdhan) = '"' then
            parse.parstr(cmdhan, listfil, err)
         else
            parse.parfil(cmdhan, listfil, false, err);
         if err then error('Invalid list filename "%"', listfil);
         slistfil := true; slist := false

      end;
      if not optfnd then error('No option found'); { no option found }
      parse.skpspc(cmdhan) { skip spaces }

   end

end;

{******************************************************************************

Search file

Searches for an existing file in the files stack. The extentions and path
are stripped for the comparision, which means that the first of duplicates is
used. This rule is based on the idea that like name files must be either
duplicates or errors, which with the requirement that file bodies match
their filenames is true.

Returns the head entry pointer that is found.

******************************************************************************}

function schfil(view fn: string) { filename }
                : filept;       { found status }

var fnd:     boolean; { return status holder }
    fp:      filept;  { stack pointer }
    p, n, e: filnam;  { filespec components }
    ns:      filnam;  { filename save }
    hp:      filept;  { head entry pointer }

begin

   fnd := false; { set not found }
   services.brknam(fn, p, n, e); { break out name only }
   copy(ns, n); { save }
   fp := filstk; { index top of stack }
   hp := nil; { set head not found }
   while fp <> nil do begin { search stack }

      services.brknam(fp^.name, p, n, e); { break name }
      if compp(ns, n) then hp := fp; { set filename found }
      fp := fp^.stack { next stack entry }

   end;

   schfil := hp { return result }

end;

{******************************************************************************

Check file excluded

Checks if the given file is a file in the exclude list, or is in an excluded
directory.

******************************************************************************}

function chkexcl(view fn: string): boolean;

var f:  boolean; { match flag }
    tn: filnam;  { filename holder }
    l:  integer;

function schexc(view fn: string): boolean;

var fp: lstptr; { pointer for exclude list }
    f:  boolean; { found flag }

begin

   f := false; { set not found }
   fp := exclude; { index top of exclude list }
   while fp <> nil do begin

      if compp(fp^.name^, fn) then begin { found name }

         f := true; { set found }
         fp := nil { indicate stop }

      end else fp := fp^.next { next in list }

   end;

   schexc := f { return result }
                                
end;

begin

   services.brknam(fn, p, n, e); { break down }
   services.maknam(tn, p, n, ''); { remove extention }
   f := schexc(tn); { search for the filename }
   l := len(p); { check path ends in '/' }
   if l > 0 then if p[l] = services.pthchr then p[l] := ' ';
   if not f then f := schexc(p); { try search directory }

   chkexcl := f { return result }

end;

{******************************************************************************

Do list file

Gets a file entry corresponding to the filename. Gets a filptr entry for the
indicated file, then reformats it into our entry type. Does not handle
wildcards. If there is no such file, nil is returned.

******************************************************************************}

procedure dolist(view fn: string;  { filename to look up }
                 var  fp: filept); { entry to return }

var l: services.filptr; { file entry pointer }

begin

   fp := nil; { set no file }
   services.list(fn, l); { get files list }
   if l <> nil then begin { there is a file }

      if l^.next <> nil then 
        error('System fault'); { should not be more than one entry }
      { translate entry }
      new(fp); { get a new entry }
      with fp^ do begin

         copy(fp^.name, fn); { place name }
         modify := l^.modify; { place date }
         rebld := false; { set no rebuild }
         excl := false; { clear exclude }
         code := false; { set no code }
         stack := nil; { clear stack link }
         link := nil; { clear link list }
         list := false; { set not in link list }  
         pgm := false; { set not program file }
         inte := nil; { set no intermediate file }
         asme := nil; { set no assembly file }
         obje := nil; { set no object file }
         arce := nil; { set no archive file }
         exec := nil; { set no exective }  
         pkg := nil { set no package file }

      end

   end

end;

{******************************************************************************

Find file in module path

Finds the given file by the module path. If a module path name is found, that 
name is returned with full path. If it is not found, or there is no module 
path, the original name is returned.

******************************************************************************}

procedure fndfilmod(var fn: string);

var p, n, e: filnam; { path components }
    pt:      filnam; { uses path holder }
    w:       filnam; { single path holder }
    fns:     filnam; { trial filespec }
    m:       boolean; { match flag }
    i:       integer;

begin

   services.brknam(fn, p, n, e); { break down filespec }
   if modpth[1] <> ' ' then begin { module path is not empty }

      copy(pt, modpth); { copy module path }
      m := false; { set no match }
      repeat { try path components }

         { extract a single path from the module path }
         i := indexp(pt, ';'); { find location of path divider }
         if i = 0 then begin { only one path left, use the whole thing }

            copy(w, pt); { place }
            clears(pt) { clear out the rest }

         end else begin { extract single path }

            extract(w, pt, 1, i-1); { get the path }
            extract(pt, pt, i+1, len(pt)) { remove from module path }

         end;
         services.maknam(fns, w, n, e); { try that path }
         if exists(fns) then begin

            copy(fn, fns); { copy winning spec }
            m := true { set match }

         end

      until (pt[1] = ' ') or m { until path is empty or matched }

   end

end;


{******************************************************************************

Find file

Finds the given file by the module path. If a module path name is found, that 
name is returned with full path. If it is not found, or there is no module 
path, the original name is returned.

******************************************************************************}

procedure fndfil(var fn: string; obj: boolean);

var p, n, e: filnam; { path components }
    pt:      filnam; { uses path holder }
    w:       filnam; { single path holder }
    fns:     filnam; { trial filespec }
    m:       boolean; { match flag }
    i:       integer;

procedure makpth(view pn, ext: string);

begin

   services.maknam(fns, pn, n, ext); { construct a name }
   { A directory of the module path need not exist: a user distribution has
     no source directory. The name is rationalized only when found, since
     that fails on a directory that is not there. }
   if exists(fns) then begin

      services.fulnam(fns); { rationalize }
      copy(fn, fns); { copy winning spec }
      m := true { set found }

   end

end;

procedure trypths(view ext: string);

begin

   makpth(tarpath, ext); { try target path }
   if not m and (modpth[1] <> ' ') then begin { module path is not empty }

      copy(pt, modpth); { copy module path }
      repeat { try path components }

         { extract a single path from the module path }
         i := indexp(pt, ';'); { find location of path divider }
         if i = 0 then begin { only one path left, use the whole thing }

            copy(w, pt); { place }
            clears(pt) { clear out the rest }

         end else begin { extract single path }

            extract(w, pt, 1, i-1); { get the path }
            extract(pt, pt, i+1, len(pt)) { remove from module path }

         end;
         makpth(w, ext) { try that path }

      until (pt[1] = ' ') or m { until path is empty or matched }

   end

end;

begin

   { search all paths for a source before considering binary forms, so that
     a path entry carrying only a flavored archive (the link override) does
     not capture the module registration }
   services.brknam(fn, p, n, e); { break down filespec }
   m := false; { set no match }
   if not obj then trypths('pas'); { sources across all paths first }
   if not m then trypths('a'); { then archives }
   if not m then trypths('o') { then objects }

end;

{******************************************************************************

Do uses/joins file

Accepts the name of a Pascal file, complete with extention. searches for a
uses or joins statement in the source, then processes a log operation on each 
file. Since this is a recursive call, all of the uses files downwards from the
file will be registered. We perform a search for each file being already in the
tree in order to prevent loops.

The entries are chained to the current head entry.

Also now checks if the file contains code. Code is classified as any variables,
fixed, procedures or functions. If a file contains none of these, then it can
be assumed to be a define only file, and can be skipped from the link order.

******************************************************************************}

procedure douses(view fn: string;  { filename to process }
                      fp: filept); { head entry }

var f:  scanner.fcbptr; { file control block }
    t:  scanner.tolken; { next tolken save }
    w:  filnam; { path holder }
    hp: filept; { head entry pointer }
    p:  fllptr; { file linkage pointer }

{ skip forward to interesting tolken, while tracking in-code status }

procedure skpsrc(view s: scanner.tlkset);

var blkcnt: integer; { block nesting tracker }

begin

   blkcnt := 0; { set no block level }
   { skip }
   while not (f^.nxttlk in s) do begin

      { perform block nest/unnest }
      if f^.nxttlk = scanner.c_begin then blkcnt := blkcnt+1 { nest blocks }
      { 'begin' is unambiguous, but 'end' has multiple uses, it can also appear
        in a record. However, these are never declared inside a block. So we
        just ignore attempts to go negative on block nesting. }
      else if (f^.nxttlk = scanner.c_end) and (blkcnt > 0) then 
         blkcnt := blkcnt-1 { denest }
      { now, ANYTHING within an active begin..end block can be considered code.
        We only have to do this because an empty block is required on a 
        module. }
      else if blkcnt > 0 then fp^.code := true;
      { Note that "var" can appear in two places, but they both imply code is
        generated. }
      if f^.nxttlk in [scanner.c_var, scanner.c_fixed] then
         fp^.code := true; { coding structure found }
      scanner.gettlk(f) { get next tolken }

   end

end;

begin

   scanner.fansi := fiso7185; { set standard mode for scan }
   scanner.opnscn(f, fn); { open scan instance }
   { if it is a program, indicate }
   if f^.nxttlk = scanner.c_program then fp^.pgm := true;
   { skip until file end or "uses" or "joins" }
   skpsrc([scanner.c_uses, scanner.c_joins, scanner.c_eof]); 
   while (f^.nxttlk = scanner.c_uses) or (f^.nxttlk = scanner.c_joins) do begin

      { we found it }
      scanner.gettlk(f); { skip 'uses'/'joins' }
      repeat { process 'uses' files }

         if f^.nxttlk <> scanner.c_identifier then { bad syntax }
            error('Bad ''uses''/''joins'' syntax in %', fn);
         copy(w, f^.nxtlab); { copy name }
         fndfil(w, false); { find it }
         logfil(w, hp); { log that }
         { chain it to caller head entry }
         new(p); { get a new link entry  }
         p^.ref := hp; { place link }
         p^.next := fp^.link; { insert to link list }
         fp^.link := p;
         scanner.gettlk(f); { get next tolken }
         t := f^.nxttlk; { save next tolken }
         if f^.nxttlk = scanner.c_cma then scanner.gettlk(f) { skip ',' }

      until t <> scanner.c_cma; { until no more }
      if f^.nxttlk <> scanner.c_scn then { bad syntax }
         error('Bad ''uses'' syntax in %', fn);
      { find next file end or "uses" or "joins" }
      skpsrc([scanner.c_uses, scanner.c_joins, scanner.c_eof])
     
   end;
   skpsrc([scanner.c_eof]); { skip until file end }
   scanner.clsscn(f) { close scan instance }

end;

{******************************************************************************

Log source file

Creates a file entry for the given file, and stacks that. The following
components are found and logged for the given filename:

file.pas - The Pascal source.
file.asm - The assembly language source.
file.obj - The object.
file.sym - The symbols.

The Pascal source must be found, or an error results. This is because even an
assembly file requires a "front end" description file.
This becomes the "head" file. Then, the other components are serached for,
and chained to the head entry as found.
Finally, the Pascal source file is examined for any "uses" files (using our
portable scanner), and each of the uses files are logged as well.

******************************************************************************}

procedure logfil(view fn: string;  { filename to process }
                 var  hp: filept); { head entry found }

var p, n, e: filnam; { path components }
    op:      filnam; { output path for generated components }
    fp:      filept; { file entry pointer }
    fns:     filnam; { holder for filename }

begin

   copy(fns, fn); { create modifable copy of name }
   { check we have already logged this file }
   hp := schfil(fn);
   if hp = nil then begin { nope, process }

      { do the four component files }
      services.brknam(fns, p, n, e); { add Pascal extention }
      services.maknam(fns, p, n, 'pas');
      dolist(fns, hp);
      if hp = nil then{ missing source }
         error('missing source file %', fns);
      hp^.excl := chkexcl(fn); { check exists in exclude }
      { #169 item 4: generated components go to the build path when set and the
        file is not an excluded prebuilt library; source and prebuilt libraries
        stay in place }
      if (bldpth[1] <> ' ') and not hp^.excl then copy(op, bldpth)
      else copy(op, p);
      services.maknam(fns, op, n, 'p6'); { add intermediate extention }
      dolist(fns, fp);
      hp^.inte := fp; { place link }
      services.maknam(fns, op, n, 'asm'); { add assembly extention }
      dolist(fns, fp);
      hp^.asme := fp; { place link }
      services.maknam(fns, op, n, 'o'); { add object extention }
      dolist(fns, fp);
      hp^.obje := fp; { place link }
      services.maknam(fns, op, n, 'a'); { add archive extention }
      dolist(fns, fp);
      hp^.arce := fp; { place link }
      services.maknam(fns, op, n, ''); { add exec extention (none) }
      dolist(fns, fp);
      hp^.arce := fp; { place link }
      { place head on stack }
      hp^.stack := filstk;
      filstk := hp;
      { p is still the source path (op held the build path); rebuild the source
        name for the uses/joins scan }
      services.maknam(fns, p, n, 'pas');
      filcnt := filcnt+1; { count head files }
      douses(fns, hp) { process any uses files under }

   end

end;

{******************************************************************************

Write file entry

Writes out the file name entry, followed by the time of modification and 
rebuild status. 

******************************************************************************}

procedure wrtfil(fp: filept); { entry to write }

begin

   { should find max length of filenames }
   write(fp^.name:*); { output filename }
   write(' '); { separate }
   services.writedate(services.local(fp^.modify)); { output date/time of modification }
   write('  '); { separate }
   services.writetime(services.local(fp^.modify));
   write('  '); { separate }
   if fp^.rebld then write(' Rebuild')
   else write(' No rebuild');
   if fp^.excl then write(' Exclude')
   else write(' No exclude');
   if fp^.pgm then write(' Is a program')
   else write(' Is a module');
   if fp^.code then write(' Contains code')
   else write(' Contains no code');
   writeln

end;

{******************************************************************************

Print discovered file tree

Prints the complete and formatted contents of the dependency tree.

******************************************************************************}

procedure prtree;

var fp:      filept; { pointers for file elements }
    rp:      fllptr; { reference pointer }
    p, n, e: filnam; { path components }
    fn:      filnam; { filename holder }

begin

   writeln;
   write('Dependency tree for ');
   write(prgnam:*);
   writeln;
   fp := filstk; { index top of stack }
   while fp <> nil do begin { print entries }

      writeln;
      writeln('Pascal module:');
      writeln;
      wrtfil(fp); { output head entry }
      if (fp^.inte <> nil) or (fp^.asme <> nil) or (fp^.obje <> nil) or 
         (fp^.arce <> nil) then begin

         writeln;
         writeln('   Components:');
         writeln;
         if fp^.inte <> nil then begin

            write('   (intermediate) '); { tab out }
            wrtfil(fp^.inte) { print entry }

         end;
         if fp^.asme <> nil then begin

            write('   (assembly)     '); { tab out }
            wrtfil(fp^.asme) { print entry }

         end;
         if fp^.obje <> nil then begin

            write('   (object)       '); { tab out }
            wrtfil(fp^.obje) { print entry }

         end;
         if fp^.arce <> nil then begin

            write('   (archive)      '); { tab out }
            wrtfil(fp^.arce) { print entry }

         end;
         if fp^.exec <> nil then begin

            write('   (executive)    '); { tab out }
            wrtfil(fp^.exec) { print entry }

         end

      end;
      rp := fp^.link; { index top linkage }
      if rp <> nil then begin { announce }

         writeln;
         writeln('   References:');
         writeln;
         write('   ');
         while rp <> nil do begin { traverse references }

            copy(fn, rp^.ref^.name); { copy name }
            services.brknam(fn, p, n, e); { remake without path or extention }
            services.maknam(fn, '', n, '');
            write(output, fn:*);
            if rp^.next <> nil then write(',');
            rp := rp^.next { next entry }
         
         end;
         writeln

      end;
      if fp^.pkg <> nil then begin { its a packed file }

         writeln;
         writeln('   Is a component of package: ');
         writeln;
         write('   ');
         wrtfil(fp^.pkg)

      end;
      fp := fp^.stack { next in stack }

   end;
   writeln

end;

{******************************************************************************

Dump package list

Dumps the contents of the package list. A diagnostic.

******************************************************************************}

procedure dmppkg;

var pp: pkgptr; { pointer for packages }
    lp: lstptr; { pointer for file entries }

begin

   writeln('Packages:');
   writeln;
   pp := package; { index top of package list }
   while pp <> nil do begin { traverse package list }

      writeln('Package: ', pp^.name^, ' Contents: ');
      lp := pp^.lst; { index top of file list }
      while lp <> nil do begin { traverse files list }

         writeln('   ', lp^.name^);
         lp := lp^.next { link next item in list }

      end;
      pp := pp^.next { next item in package list }

   end

end;

{******************************************************************************

Find or insert standard library

Because every completed binary must have a standard library at the front,
we check if one exists. If not, then we choose a default, as determined by the
options set.

******************************************************************************}

procedure stdlib;

var defnam: filnam; { name for default library }
    fp:     filept; { file pointer }

{ find if files list contains any i/o standard lib }

procedure schsio;

var w:  integer; { total number of libraries }
    l:  filnam;  { library name }
    i:  integer; { index }

begin

   siolib := false; { set no standard I/O libraries }
   w := words(iolibnams); { find the number of standard I/O libraries to find }
   for i := 1 to w do begin { search libraries }

      extwords(l, iolibnams, i, i); { get library name }
      { search for that and set true if found }
      if schfil(l) <> nil then siolib := true

   end

end;

{ find if files list contains any graphics windowing lib }

procedure schgwn;

var w:  integer; { total number of libraries }
    l:  filnam;  { library name }
    i:  integer; { index }

begin

   windowed := false; { set no graphical windowed I/O libraries }
   { find the number of graphical windowed I/O libraries to find }
   w := words(windowlibs);
   for i := 1 to w do begin { search libraries }

      extwords(l, windowlibs, i, i); { get library name }
      { search for that and set true if found }
      if schfil(l) <> nil then windowed := true

   end

end;

begin

   schsio; { find if target already specifies a standard library }
   schgwn; { find if target specifies a graphical windowed library }
   { find if the target uses the sound or network libraries (these are
     independent device libraries, not I/O models; they only add their
     external system libraries to the link) }
   sounded := schfil(soundlib) <> nil;
   networked := schfil(networklib) <> nil;
   serviced := schfil(serviceslib) <> nil;
   terminaled := false; { set terminal is not the I/O library }
   if not siolib then begin { no standard library specified }

      { find default library }
      if fdefgra then begin copy(defnam, graphicslib); windowed := true end
      else if fdeftrm then begin copy(defnam, terminallib); terminaled := true end
      else copy(defnam, serlib);
      fndfil(defnam, false);
      if not exists(defnam) then { not found }
         error('Support module not found %', defnam);
      logfil(defnam, fp) { log the library }

   end else if not windowed then terminaled := true
   { an I/O library is present and it is not the windowed one, so terminal }

end;

{******************************************************************************

Find package lists

Finds the package links in the file list. Each file in the files stack is
checked against the package list. If a referenced file is found inside a
package, then then we check if the package file exists in the files list.
If not, we then copy the package file from the package list to the files
list. Then, we place a package link from the referencing file to the package
file in the list.

******************************************************************************}

procedure fndpkg;

{ check if name is contained in a package in the files list }

function inpkg(view s: string): boolean;

var m: boolean; { found flag }
    pp: pkgptr; { pointer for packages }

function schpkg(lp: lstptr; view s: string): boolean;

var m:  boolean; { match flag }

begin

   m := false; { set no match }
   while lp <> nil do begin

      if compp(lp^.name^, s) then m := true; { found }
      lp := lp^.next { next entry }

   end;

   schpkg := m { return result }

end;

begin

   m := false; { set no match }
   pp := package; { index top of package list }
   while pp <> nil do begin { traverse package list }

      if schpkg(pp^.lst, s) then if schfil(pp^.name^) <> nil then m := true;
      pp := pp^.next { next package }

   end;

   inpkg := m { return match }

end;
   
{ add any required missing packages by reference }

procedure addpkg;

var pp:      pkgptr;  { pointer for packages }
    lp:      lstptr;  { pointer for file entries }
    fp:      filept;  { pointer to found entry }
    pf:      filept;  { package file found }
    p, n, e: filnam;  { path components }
    fn:      filnam;  { extended name }
    logged:  boolean; { a new file was logged in this relaxation pass }

begin

   repeat { relaxation }

      logged := false; { set no log occurred }
      pp := package; { index top of package list }
      while pp <> nil do begin { traverse package list }

         lp := pp^.lst; { index top of file list }
         while lp <> nil do begin { traverse files list }

            fp := schfil(lp^.name^); { find matching entry in files list }
            if fp <> nil then begin { found a match }

               if not inpkg(lp^.name^) then 
                  begin { File does not already exist in another, or the same
                          package. }

                  { We have extend this with .pas. I don't think that any other
                    extention would work downstream in any case. }
                  services.brknam(pp^.name^, p, n, e); { break down filespec }
                  services.maknam(fn, p, n, 'pas');
                  logfil(fn, pf); { log that }
                  logged := true { set new log }

               end

            end;
            lp := lp^.next { link next item in list }

         end;
         pp := pp^.next { next item in package list }

      end

   until not logged { until no new entries }

end;

{ link package references to their packages }

procedure lnkpkg;

var pp:            pkgptr; { pointer for packages }
    lp:            lstptr; { pointer for file entries }
    fp:            filept; { pointer to found entry }
    pnp, pnn, pne: filnam; { path components for package element }
    fnp, fnn, fne: filnam; { path components for package element }
    cp:            filept; { containing package in files list }

begin

   fp := filstk; { index top of files list }
   while fp <> nil do begin { traverse }

      services.brknam(fp^.name, fnp, fnn, fne); { break filename to components }
      pp := package; { index top of package list }
      while pp <> nil do begin { traverse package list }

         cp := schfil(pp^.name^); { find this package name in files list }
         if cp <> nil then begin { package is in files list }

            lp := pp^.lst; { index top of file list }
            while lp <> nil do begin { traverse files list }

               { break filename to components }
               services.brknam(lp^.name^, pnp, pnn, pne);
               if compp(pnn, fnn) then { file contained in package }
                  fp^.pkg := cp; { link file to containing package file }
               lp := lp^.next { link next item in list }

            end

         end;
         pp := pp^.next { next item in package list }

      end;
      fp := fp^.stack { next in stack }

   end

end;

begin { fndpkg }

   addpkg; { add required packages }
   lnkpkg { link to used packages }

end;

{******************************************************************************

Find link order

Discovers the link order. First, we search for all entries that don't reference
other modules (the leaf modules). These are placed in the link list, in stack
order, and marked as in the list. The stack is upside down from the root
program, so this tends to, but does not allways, result in the bottom most
references appearing first.

Second, we successively sweep for entries whose referenced modules are
themselves listed. These are also marked listed, so N passes can output the
entire tree.

When a pass is performed that does not result in any new files becoming listed,
then either the stack is empty, or the entries remaining form a cycle, or 
loop of mutual references. Since this is not at the present an error, we output
an information message, then we output the top of the list and continue the
entire algorithim until the stack is empty.

We treat .o and .a files differently. .o files are assumed to be Pascaline
startup compliant. .a files are assumed to be C/assembly compliant. The .a
files appear after the .o files for that reason. If .a files containing
Pascaline code appear, we must establish a method to indicate that they are
also Pascaline compliant.

******************************************************************************}

procedure fndlnk;

var rescnt:  integer; { resolved file count }
    ressav:  integer; { resolved count save }
    cycwrn:  boolean; { cyclic warning output }
    filacts: fllptr;  { file action list save }
    p:       fllptr;  { file action pointer }
    lnklsto: filnam;  { .o objects list }
    loi:     integer; { .o output index }
    lnklsta: filnam;  { .a objects list }
    lai:     integer; { .a output index }

{ place output character }

procedure putchr(var l: string; var i: integer; c: char);

begin

   if i > filmax then { overflow }
      error('link list too long');
   l[i] := c; { place character }
   i := i+1

end;

{ place filename in list. A name with a space in it is placed in quotes, as
  putfil in doact and dolink does it, since the list goes onto the link
  command as it is. }

procedure plcnam(var l: string; var x: integer; view s: string);

var i: integer; { index for name }
    q: boolean; { name needs quotes }

begin

   q := false;
   for i := 1 to len(s) do if s[i] = ' ' then q := true;
   if q then putchr(l, x, '"');
   for i := 1 to len(s) do putchr(l, x, s[i]);
   if q then begin

      i := len(s);
      while i >= 1 do
         if s[i] = '\\' then begin putchr(l, x, '\\'); i := i-1 end else i := 0;
      putchr(l, x, '"')

   end

end;

{ place filename in list }

procedure plcfil(view fn: string; ispgm, excl: boolean);

var p, n, e: filnam;  { path components }
    fns:     filnam;  { save for name }
    i:       integer; { index for name }

begin

   { if interpreting, insert .intermediate extension}
   if fpint or fpmach or fcmach or fpack then begin

      services.brknam(fn, p, n, e); { break down name }
      services.maknam(fns, p, n, 'p6'); { remake }
      { place name in link list }
      plcnam(lnklsto, loi, fns);
      putchr(lnklsto, loi, ' ') { place separator }

   end else begin

      { try .a extension; the module path may carry an override for the
        archive (a flavored archive placed ahead of the standard one) }
      services.brknam(fn, p, n, e); { break down name }
      services.maknam(fns, p, n, 'a'); { remake }
      fndfilmod(fns); { allow module path override }
      if exists(fns) then begin

         { place name in link list }
         plcnam(lnklsta, lai, fns);
         putchr(lnklsta, lai, ' ') { place separator }
         
      end else begin

         { place .o extension }
         services.brknam(fn, p, n, e); { break down name }
         services.maknam(fns, p, n, 'o'); { remake }
         { allow module path override, the same as the archive above: a cross
           target links a prebuilt module's object from the host tree (which
           the module path places ahead of the local libs), not the local
           host's object. Only for a PREBUILT (excluded) module: the program's
           own object, and any module built from source in this run, is the
           freshly built object (already redirected to the build path by
           plcety) and must not be overridden to a same named object that
           happens to sit in the module path -- that is exactly how a cross
           built module (e.g. pgen's independent) would otherwise pick up the
           local host's object and fail to link against the target's. }
         if not ispgm and excl then fndfilmod(fns);
         { place name in link list }
         plcnam(lnklsto, loi, fns);
         putchr(lnklsto, loi, ' ') { place separator }

      end

   end

end;

{ place file entry to list }

procedure plcety(fp: filept); { file entry to place }

var p:           fllptr;
    sp, dp, n, e: filnam; { for build-path redirection of the placed name }

begin

   if fp^.code and (fp^.pkg = nil) then begin { contains code, not in a package }
      copy(sp, fp^.name);
      { #169 item 4: generated code is placed at the build path }
      if (bldpth[1] <> ' ') and not fp^.excl then begin
         services.brknam(fp^.name, dp, n, e);
         services.maknam(sp, bldpth, n, e)
      end;
      plcfil(sp, fp^.pgm, fp^.excl) { place name in list }
   end;
   fp^.list := true; { set listed }
   new(p); { get list entry }
   p^.ref := fp; { index head file }
   p^.next := filact; { push to list }
   filact := p;
   rescnt := rescnt+1 { count listed entry }

end;

{ search for standard I/O modules }

procedure schstdio;

var fp: filept; { pointer for files stack }

{ find name is in list }

function inlist(view m, l: string): boolean;

var i:       integer; { list index }
    f:       boolean; { match flag }
    w:       filnam;  { word from list }
    p, n, e: filnam; { filename components }

begin

   services.brknam(m, p, n, e); { strip name off }
   f := false; { set no match }
   for i := 1 to words(l) do begin { for each list word }

      extwords(w, l, i, i); { get the current word }
      if compp(n, w) then f := true { set found }

   end;

   inlist := f { return result }

end;

begin

   fp := filstk; { index the top of stack }
   while fp <> nil do begin { traverse }

      { look for entries with no references and not listed }
      if inlist(fp^.name, iolibnams) and not fp^.list then plcety(fp); { found }
      fp := fp^.stack { next on stack }

   end

end;

{ search for leaves }

procedure schleaf;

var fp: filept; { pointer for files stack }

begin

   fp := filstk; { index the top of stack }
   while fp <> nil do begin { traverse }

      { look for entries with no references and not listed }
      if (fp^.link = nil) and not fp^.list then plcety(fp); { found }
      fp := fp^.stack { next on stack }

   end

end;

{ check entry is resolved }

function resvd(p: fllptr) { entry to check resolved }
               : boolean; { resolved status }

var r: boolean; { resolved flag }

begin

   r := true; { set resolved }
   while p <> nil do begin { traverse }

      if not p^.ref^.list then r := false; { not resolved }
      p := p^.next { link next }

   end;
   resvd := r { return result }

end;

{ search for resolved entries }

procedure schres; { entry was listed }

var fp: filept; { pointer for files stack }

begin

   fp := filstk; { index the top of stack }
   while fp <> nil do begin { traverse }

      { look for entries that are resolved and not listed }
      if resvd(fp^.link) and not fp^.list then plcety(fp); { found }
      fp := fp^.stack { next on stack }

   end

end;

{ search for any unlisted entry }

procedure schnls; { entry was listed }

var fp: filept; { pointer for files stack }

begin

   fp := filstk; { index the top of stack }
   while fp <> nil do begin { traverse }

      { look for entries that are resolved and not listed }
      if not fp^.list then plcety(fp); { found }
      fp := fp^.stack { next on stack }

   end

end;

begin

   clears(lnklsto); { clear the output lists }
   clears(lnklsta);
   loi := 1; { index 1st character }
   lai := 1;
   rescnt := 0; { set no files resolved }
   cycwrn := false; { set no cyclic warning output }
   schstdio; { put standard I/O at the head of the list }
   schleaf; { toss in the leaves }
   while rescnt < filcnt do begin { while files remain unresolved }

      ressav := rescnt; { save counter for change check }
      schres; { search for resolved entries }
      if ressav = rescnt then begin { stuck on cyclic entries }

         if fverb and not cycwrn then begin { announce }

            writeln;
            writeln('Cycle was found in ''uses'' declarations');
            writeln;
            cycwrn := true { set we warned of cyclic }

         end;
         schnls { throw out the first unlisted entry }

      end

   end;
   if len(lnklsto)+len(lnklsta)+1 > filmax then { overflow }
      error('link list too long');
   copy(lnklst, lnklsto); { place .o files }
   insert(lnklst, lnklsta, len(lnklsto)+2); { place .a files at end }
   { now we need to reverse the order of the action list }
   filacts := filact; { get the list }
   filact := nil; { clear }
   while filacts <> nil do begin { entire list }

      p := filacts; { save top }
      filacts := filacts^.next; { gap }
      p^.next := filact; { push to destination }
      filact := p

   end

end;

{******************************************************************************

Execute build action

Executes a command line for building. If the list actions flag is true, the
action will be printed. If the dry flag is true, then no execution is done.

******************************************************************************}

procedure excact(view cs: string); { command string }

var r: integer; { command result code }

begin

   { print command if requested }
   if fact then writeln(output, cs:*);
   if not fdry then begin { execute command }

      services.execw(cs, r); { execute }
      if r <> 0 then { error }
         error('Build has errors, terminating')
      
   end

end;

{******************************************************************************

Form toolchain command name

Forms the command name for a toolchain program (pcom, pgen, genobj, pint).
The tools normally come from the regular bin directory, resolved through the
search path. A tool executable selection (-linuxexe, -bsdexe, -windowsexe,
-macexe) runs them from that host cell's bin directory in the hosts tree
instead, located relative to this pc's own directory. The windows tools carry
their .exe extension and run through the system's exe emulation (e.g. wine).
Independent of the host and target selections: the tool set only determines
what machine the tools themselves run on, not what they build.

******************************************************************************}

procedure toolnam(out fn: string; view tool: string);

var nm: filnam; { relative tool name holder }

begin

   if not (flinuxexe or fbsdexe or fwindowsexe or fmacexe) then
      copy(fn, tool) { no selection, tool resolves through the search path }
   else begin

      copy(nm, '../hosts/');
      if flinuxexe then cat(nm, 'linux')
      else if fbsdexe then cat(nm, 'bsd')
      else if fwindowsexe then cat(nm, 'windows')
      else cat(nm, 'mac');
      cat(nm, '/x86/bit64/bin/');
      cat(nm, tool);
      if fwindowsexe then services.maknam(fn, pgmpath, nm, 'exe')
      else services.maknam(fn, pgmpath, nm, '');
      services.fulnam(fn) { normalize }

   end

end;

{******************************************************************************

Perform file action

Performs the required action on each file entry. We check if the rebuild flag
is on, which indicates the file is to be rebuilt. If that flag is not on, we
do nothing.
Then, we recompile the Pascal source. If there is an assembly file, this is
simply done for error checking purposes.
Then, if there is an assembly source, this is compiled, replacing the results
of the Pascal compile.

******************************************************************************}

procedure doact(fp: filept);

var p, n, e: filnam;    { path components }
    fns:     filnam;    { save for name }
    cmdbuf:  linbuf;    { command buffer }
    w:       filnam;    { single path holder }
    pt:      filnam;    { uses path holder }
    i:       lininx;    { index for that }
    x:       0..maxlin; { index for path }

{ place output character }

procedure putchr(c: char);

begin

   if i > maxlin then { overflow }
      error('Action command too long');
   cmdbuf[i] := c; { place character }
   i := i+1

end;

{ place string in output }

procedure putstr(view s: string);

var i: integer; { index for name }

begin

   { place name in link list }
   for i := 1 to len(s) do putchr(s[i])

end;

{ place filename in output. A name with a space in it is placed in quotes, so
  that it reaches the tool as one parameter; the tools take a quoted name the
  same way (see getcommandline and assignexternal in psystem). The C runtime
  on windows takes a quote after a backslash as a literal quote, so the
  backslashes ending a quoted name are doubled. }

procedure putfil(view s: string);

var x: integer; { index for name }
    q: boolean; { name needs quotes }

begin

   q := false;
   for x := 1 to len(s) do if s[x] = ' ' then q := true;
   if q then putchr('"');
   for x := 1 to len(s) do putchr(s[x]);
   if q then begin

      x := len(s);
      while x >= 1 do
         if s[x] = '\\' then begin putchr('\\'); x := x-1 end else x := 0;
      putchr('"')

   end

end;

procedure putflg(view s: string; e, f: boolean; prefix: boolean);

begin

   if e then begin
  
      putstr(' -');
      if prefix and not f then putchr('n');
      putstr(s);
      if not prefix then
         if f then putchr('+') else putchr('-');
      putchr(' ')

   end

end;

procedure plcpass(prefix: boolean);

begin

      putflg('prtlab', sprtlab, fprtlab, prefix);
      putflg('prtlabdef', sprtlabdef, fprtlabdef, prefix);
      putflg('lstcod', slstcod, flstcod, prefix);
      putflg('chk', schk, fchk, prefix);
      putflg('sourceset', ssourceset, fsourceset, prefix);
      putflg('varblk', svarblk, fvarblk, prefix);
      putflg('experror', sexperror, fexperror, prefix);
      putflg('echoline', secholine, fecholine, prefix);
      putflg('list', slist, flist, prefix);
      putflg('breakheap', sbreakheap, fbreakheap, prefix);
      putflg('recycle', srecycle, frecycle, prefix);
      putflg('chkoverflo', schkoverflo, fchkoverflo, prefix);
      putflg('chkreuse', schkreuse, fchkreuse, prefix);
      putflg('chkundef', schkundef, fchkundef, prefix);
      putflg('reference', sreference, freference, prefix);
      putflg('iso7185', siso7185, fiso7185, prefix);
      putflg('prttables', sprttables, fprttables, prefix);
      putflg('undestag', sundestag, fundestag, prefix);
      putflg('chkvar', schkvar, fchkvar, prefix);
      putflg('debug', sdebug, fdebug, prefix);
      putflg('debugflt', sdebugflt, fdebugflt, prefix);
      putflg('debugsrc', sdebugsrc, fdebugsrc, prefix);
      putflg('prtlex', sprtlex, fprtlex, prefix);
      putflg('prtdisplay', sprtdisplay, fprtdisplay, prefix);
      putflg('lineinfo', slineinfo, flineinfo, prefix);
      putflg('mrkasslin', smrklin, fmrklin, prefix);
      putflg('amd64_sysv', samd64sysv, famd64sysv, prefix);
      putflg('win64', swindows, fwindows, prefix);
      putflg('arm64_sysv', sarm64sysv, farm64sysv, prefix);
      { error file: pcom only }
      if prefix and serrfil then begin
         putstr(' -errfile=');
         putfil(errfil);
         putchr(' ')
      end;
      if prefix and slistfil then begin
         putstr(' --list=');
         putfil(listfil);
         putchr(' ')
      end;

end;

begin

   if fp^.rebld and (fp^.code or fp^.pgm) then begin { this section is to be rebuilt }

      copy(fns, fp^.name); { make a copy of the name }
      services.brknam(fns, p, n, e); { remove the extention and place .pas }
      services.maknam(fns, p, n, 'pas');
      services.fulnam(fns); { normalize it }
      { do information }
      if fverb then begin

         writeln('Building ', fns:*);
         if not fact then writeln

      end;

      { build pcom x x command }
      i := 1; { set 1st command filename }
      clears(cmdbuf); { clear command buffer }
      toolnam(w, cpname); { form compiler command }
      putstr(w);
      putchr(' ');
      putfil(fns);
      putchr(' ');
      services.brknam(fns, p, n, e); { remove the extention and place .p6 }
      if bldpth[1] <> ' ' then copy(p, bldpth); { #169 item 4: .p6 to build path }
      services.maknam(fns, p, n, 'p6');
      services.fulnam(fns); { normalize it }
      putfil(fns);
      putchr(' ');
      { place target path }
      putstr(' --modules=');
      if len(tarpath) = 0 then putstr('.') else putfil(tarpath);
      putchr(' ');
      { place module path, if defined here }
      if len(modpth) > 0 then begin

         copy(pt, modpth); { copy module path }
         repeat { try path components }

            { extract a single path from the module path }
            x := indexp(pt, ';'); { find location of path divider }
            if x = 0 then begin { only one path left, use the whole thing }

               copy(w, pt); { place }
               clears(pt) { clear out the rest }

            end else begin { extract single path }

               extract(w, pt, 1, x-1); { get the path }
               extract(pt, pt, x+1, len(pt)) { remove from module path }

            end;
            { output this path }
            putstr(' --modules=');
            putfil(w);
            putchr(' ')

         until pt[1] = ' ' { until path is empty }         
       
      end;
      plcpass(true); { place pass through options }
      excact(cmdbuf); { execute command buffer action }

      { build to assembly and generate object only if not interpreting }
      if not (fpint or fpmach or fcmach or fpack) then begin

         { build pgen x x command }
         i := 1; { set 1st command filename }
         clears(cmdbuf); { clear command buffer }
         toolnam(w, cgname); { form code generator command }
         putstr(w);
         putchr(' ');
         services.brknam(fns, p, n, e); { remove the extention and place .p6 }
         if bldpth[1] <> ' ' then copy(p, bldpth); { #169 item 4 }
         services.maknam(fns, p, n, 'p6');
         services.fulnam(fns); { normalize it }
         putfil(fns);
         putchr(' ');
         services.brknam(fns, p, n, e); { remove the extention and place .s }
         if bldpth[1] <> ' ' then copy(p, bldpth); { #169 item 4 }
         { the LLVM code generator writes IR (.ll), which clang assembles }
         if fllvm then services.maknam(fns, p, n, 'll')
         else services.maknam(fns, p, n, 's');
         services.fulnam(fns); { normalize it }
         putfil(fns);
         plcpass(false); { place pass through options }
         { the LLVM code generator takes the amd64_sysv deck on every
           machine; for a windows target it is told so with the win64
           option, which there selects the machine and not the deck }
         if fllvm and (hostid = 3) then putstr(' -win64+');
         { and for a Mac host, an Apple arm64 machine, with its own option }
         if fllvm and (hostid = 4) then putstr(' -arm64_mac+');
         excact(cmdbuf); { execute command buffer action }

         i := 1; { set 1st command filename }
         clears(cmdbuf); { clear command buffer }
         putstr(ccname);
         if fstatic then putstr(' -static -g3') else putstr(' -g3');
         { the IR carries no target triple (it is the host's), which clang
           notes as an override: silence that. The IR keeps every Pascal
           variable in the frame and every expression value in a fresh SSA
           value, which is what LLVM's optimizer is for: unoptimized it runs
           slower than pgen's code, at -O2 about twice as fast. }
         if fllvm then putstr(' -O2 -Wno-override-module');
         { clang adds an address significance section to each object, which
           the GNU linker of a windows target does not know and can carry
           into the executable, where the loader rejects it }
         if fllvm and (hostid = 3) then putstr(' -fno-addrsig');
         putchr(' ');
         putstr('-c');
         putchr(' ');
         services.brknam(fns, p, n, e); { remove the extention and place .s }
         if bldpth[1] <> ' ' then copy(p, bldpth); { #169 item 4 }
         if fllvm then services.maknam(fns, p, n, 'll')
         else services.maknam(fns, p, n, 's');
         services.fulnam(fns); { normalize it }
         putfil(fns);
         putchr(' ');
         putstr('-o');
         putchr(' ');
         services.brknam(fns, p, n, e); { remove the extention and place .s }
         if bldpth[1] <> ' ' then copy(p, bldpth); { #169 item 4 }
         services.maknam(fns, p, n, 'o');
         services.fulnam(fns); { normalize it }
         putfil(fns);
         excact(cmdbuf); { execute command buffer action }

      end;

      { generate documentation if requested }
      if fdoc then begin

         i := 1; { set 1st command filename }
         clears(cmdbuf); { clear command buffer }
         putstr('pasdoc');
         if fhtml then putstr(' -html');
         putchr(' ');
         { reconstruct .pas filename }
         services.brknam(fns, p, n, e);
         services.maknam(fns, p, n, 'pas');
         services.fulnam(fns);
         putfil(fns);
         putchr(' ');
         { place target path }
         putstr(' --modules=');
         if len(tarpath) = 0 then putstr('.') else putfil(tarpath);
         putchr(' ');
         { place module paths, if defined here }
         if len(modpth) > 0 then begin

            copy(pt, modpth); { copy module path }
            repeat { try path components }

               { extract a single path from the module path }
               x := indexp(pt, ';'); { find location of path divider }
               if x = 0 then begin { only one path left, use the whole thing }

                  copy(w, pt); { place }
                  clears(pt) { clear out the rest }

               end else begin { extract single path }

                  extract(w, pt, 1, x-1); { get the path }
                  extract(pt, pt, x+1, len(pt)) { remove from module path }

               end;
               { output this path }
               putstr(' --modules=');
               putfil(w);
               putchr(' ')

            until pt[1] = ' ' { until path is empty }

         end;
         excact(cmdbuf) { execute command buffer action }

      end;

      actcnt := actcnt+1 { count actions }

   end

end;

{******************************************************************************

Perform file actions on list

Performs actions on each of the files in the action list.

******************************************************************************}

procedure doacts;

begin

   while filact <> nil do begin { until list is empty }

      doact(filact^.ref); { perform file action }
      filact := filact^.next { gap list top }

   end

end;

{******************************************************************************

Perform linkage and generate pass

Links and generates the final executable. In gcc, both the compile phase and
the link phase is done via gcc, but not really. It actually passes it on to
ld. The difference is the compile phase converts .c or .s files into .o files,
whereas ld links .o files

For pint interpretation, linkage consists of concatenating all of the
intermediate files into a combined file under the name of the target (which
will overwrite the target intermediate).

******************************************************************************}

procedure dolink;

var p, n, e: filnam;  { path components }
    fns:     filnam;  { save for name }
    fnc:     filnam;  { name of cmach.c }
    fni:     filnam;  { name of intermediate }
    cmdbuf:  linbuf;  { command buffer }
    i:       lininx;  { index for that }
    main:    filnam;  { name for main module }
    psystem: filnam;  { name for psystem module }
    widgets: filnam;  { name for the widgets module }
    servarch: filnam; { services archive (package externals) }
    sndarch: filnam;  { sound archive (package externals) }
    netarch: filnam;  { network archive (package externals) }
    psstdio: filnam;  { psystem bypass stdio object (package externals) }
    cmstdio: filnam;  { win64 cmach Ami stdio object (windows package) }
    toolfn:  filnam;  { toolchain command holder }
    numstr:  filnam;  { number to string conversion holder }

{ place output character }

procedure putchr(c: char);

begin

   if i > maxlin then { overflow }
      error('Action command too long');
   cmdbuf[i] := c; { place character }
   i := i+1

end;

{ place string in output }

procedure putstr(view s: string);

var i: integer; { index for name }

begin

   { place name in link list }
   for i := 1 to len(s) do putchr(s[i])

end;

{ place filename in output. A name with a space in it is placed in quotes, so
  that it reaches the tool as one parameter; the tools take a quoted name the
  same way (see getcommandline and assignexternal in psystem). The C runtime
  on windows takes a quote after a backslash as a literal quote, so the
  backslashes ending a quoted name are doubled. }

procedure putfil(view s: string);

var x: integer; { index for name }
    q: boolean; { name needs quotes }

begin

   q := false;
   for x := 1 to len(s) do if s[x] = ' ' then q := true;
   if q then putchr('"');
   for x := 1 to len(s) do putchr(s[x]);
   if q then begin

      x := len(s);
      while x >= 1 do
         if s[x] = '\\' then begin putchr('\\'); x := x-1 end else x := 0;
      putchr('"')

   end

end;

{ place filename with an addition (an extension) in output, as one name }

procedure putfilx(view s, e: string);

var t: filnam; { name holder }

begin

   copy(t, s);
   cat(t, e);
   putfil(t)

end;

{ Place the OpenSSL libraries of a native linux link. OpenSSL is linked
  statically, so a program does not depend on the OpenSSL soname of the host
  it runs on (#661). The static archives need a dependency set that differs
  between OpenSSL builds, so configure and the build script find it for this
  host (tools/openssllink.sh) and write it to libs/openssl.link. Without that
  file, link the shared libraries as before. }
procedure putssl;

var f:    text;    { link file }
    fn:   filnam;  { link file name }
    c:    char;    { character holder }
    done: boolean; { end of line found }
    any:  boolean; { anything placed }

begin

   any := false;
   services.maknam(fn, pgmpath, '../libs/openssl', 'link');
   services.fulnam(fn);
   if exists(fn) then begin

      assign(f, fn);
      reset(f);
      { eof is tested apart from eoln, as eoln at the end of the file is an
        error }
      done := eof(f);
      while not done do
         if eoln(f) then done := true
         else begin read(f, c); putchr(c); any := true; done := eof(f) end;
      close(f)

   end;
   if not any then putstr('-lssl -lcrypto')

end;

{ concatenate list of files to output file }
procedure catfils(view sfl, dfn: string);

var df, sf: text;
    sn: filnam;
    i:  integer;
    c:  char;
    p, n, e: filnam;  { path components }
    tn: filnam;

{ get next filename from the list. The names are separated by spaces, and one
  with spaces in it is in quotes (see plcnam). Returns false at the end of
  the list. }

function nxtfil(view l: string; var x: integer; var n: string): boolean;

var y: integer; { index for name }

begin

   clears(n);
   y := 1;
   while (x <= len(l)) and (l[x] = ' ') do x := x+1; { skip spaces }
   nxtfil := x <= len(l);
   if x <= len(l) then begin

      if l[x] = '"' then begin { quoted name }

         x := x+1;
         while (x <= len(l)) and (l[x] <> '"') do begin

            n[y] := l[x]; y := y+1; x := x+1

         end;
         x := x+1 { skip end quote }

      end else while (x <= len(l)) and (l[x] <> ' ') do begin

         n[y] := l[x]; y := y+1; x := x+1

      end

   end

end;

begin

   services.brknam(dfn, p, n, e);
   services.maknam(tn, p, n, 'tmp');
   assign(df, tn);
   rewrite(df);
   i := 1; { index the list }
   while nxtfil(sfl, i, sn) do begin { for each file }

      if not exists(sn) then error('File not found %', sn);
      assign(sf, sn); { open input file }
      reset(sf);
      { copy input to output file }
      while not eof(sf) do begin

         while not eoln(sf) do begin

            read(sf, c);
            write(df, c);

         end;
         readln(sf);
         writeln(df)

      end;
      close(sf);

   end;
   close(df);
   change(dfn, tn)

end;

begin { dolink }

   if fpint or fpmach or fcmach or fpack then begin { interpret }

      { remove extention from target }
      services.brknam(prgnam, p, n, e);
      services.maknam(fns, p, n, '');
      if fverb then begin

         write('Building collected intermediate');
         writeln

      end;
      if fact then begin

         { the shell can do a cat, but we can't. Print the command if asked, but
           we don't do it. }
         clears(cmdbuf); { clear command buffer }
         i := 1; { set 1st char }
         putstr('cat');
         putchr(' ');
         putstr(lnklst);
         putchr(' ');
         putstr('>');
         putchr(' ');
         putfilx(fns, '.p6');
         writeln(cmdbuf:*)

      end;
      { for pint, just cat the files }
      if fpint then begin

         services.brknam(prgnam, p, n, e);
         services.maknam(fni, p, n, 'p6');
         catfils(lnklst, fni)

      end;
      if fpmach or fcmach or fpack then begin

         { concatenate file }
         services.brknam(prgnam, p, n, e);
         services.maknam(fni, p, n, 'p6');
         catfils(lnklst, fni);
         { prepare machine binary }
         clears(cmdbuf); { clear command buffer }
         i := 1; { set 1st char }
         toolnam(toolfn, 'pint'); { form interpreter command }
         putstr(toolfn);
         putstr(' --machdeck');
         putchr(' ');
         putfilx(fns, '.p6');
         putchr(' ');
         putfilx(fns, '.p6o');
         putchr(' ');
         excact(cmdbuf) { execute command buffer action }

      end;
      if fpack then begin

         { Package mode links a PREBUILT cmach object (compiled -DPACKAGE) against
           the per-program deck program_code.c -- no cmach source is shipped or
           needed. The deck is generated first; then the appropriate prebuilt
           object is linked: the externals-hosting build (cmach_package.o) or the
           minimal glibc build (cmach_package_min.o), both under build/cmach. }
         clears(cmdbuf); { clear command buffer }
         i := 1; { set 1st char }
         toolnam(toolfn, 'genobj'); { form deck-to-C command }
         putstr(toolfn);
         putchr(' ');
         putfilx(fns, '.p6o');
         putstr(' program_code.c');
         excact(cmdbuf); { execute command buffer action }
         clears(cmdbuf); { clear command buffer }
         i := 1; { set 1st char }
         if sounded or networked or serviced then begin

            { The program uses the Ami externals, so the embedded cmach must
              host them: build it like the standalone cmach (Makefile CMACHEXT/
              CMACHEXTLIBS) -- -DEXTERNALS, the bypass stdio, and the external
              archives with their deps. -DEXTERNALS pulls in all three external
              models (services, sound, network), so all three archives are
              linked unconditionally, exactly as the standalone cmach does. pc
              bridges its build config to the C define flags here. }
            if hostid = 3 then begin { windows host }

               { Windows package: mirror the standalone win64 cmach.exe -- the
                 win64 -DEXTERNALS -DPACKAGE object, the per-program deck, the
                 Ami non-bypass stdio object, and the win64 external archives
                 with their windows dependency stack (WINCMACHLIBS). No ALSA/
                 fluidsynth/glib: the windows externals resolve to winmm and the
                 socket libraries. }
               services.maknam(fnc, pgmpath, '../build/win64/cmach_package', 'o');
               services.fulnam(fnc);
               if not exists(fnc) then error('win64 cmach_package.o not found');
               services.maknam(cmstdio, pgmpath, '../build/win64/cmach_stdio', 'o');
               services.fulnam(cmstdio);
               services.maknam(servarch, pgmpath, '../libs/win64/services', 'a');
               services.fulnam(servarch);
               services.maknam(sndarch, pgmpath, '../libs/win64/sound', 'a');
               services.fulnam(sndarch);
               services.maknam(netarch, pgmpath, '../libs/win64/network', 'a');
               services.fulnam(netarch);
               putstr(ccname);
               putstr(' -static -g3 -o '); putfil(fns); putchr(' ');
               putfil(fnc); putchr(' ');
               putstr('program_code.c'); putchr(' ');
               putfil(cmstdio); putchr(' ');
               putfil(servarch); putchr(' ');
               putfil(sndarch); putchr(' ');
               putfil(netarch); putchr(' ');
               putstr('-lssl -lcrypto -lwinmm -lwsock32 -lws2_32');
               putstr(' -lcrypt32 -lm -lpthread');
               excact(cmdbuf) { execute command buffer action }

            end else begin

            services.maknam(fnc, pgmpath, '../build/cmach/cmach_package', 'o');
            services.fulnam(fnc);
            if not exists(fnc) then error('cmach_package.o not found');
            services.maknam(servarch, pgmpath, '../libs/services', 'a');
            services.fulnam(servarch);
            services.maknam(sndarch, pgmpath, '../libs/sound', 'a');
            services.fulnam(sndarch);
            services.maknam(netarch, pgmpath, '../libs/network', 'a');
            services.fulnam(netarch);
            { a Mac host builds its runtime, and the stdio with it, apart (the
              makefile's mac target) }
            if hostid = 4 then
               services.maknam(psstdio, pgmpath, '../build/mac/psystem_stdio', 'o')
            else
               services.maknam(psstdio, pgmpath, '../build/pgen/psystem_stdio', 'o');
            services.fulnam(psstdio);
            { link the prebuilt externals cmach object with the per-program deck
              (program_code.c, a plain byte array compiled here) and the external
              archives plus their dependency stack. }
            putstr(ccname);
            if fstatic then putstr(' -static -g3 -o ') else putstr(' -g3 -o ');
            putfil(fns); putchr(' ');
            putfil(fnc); putchr(' ');
            putstr('program_code.c'); putchr(' ');
            if hostid <> 4 then begin
               putstr('-Wl,-u,getparamfluid -Wl,-u,getparamdump'); putchr(' ')
            end;
            putfil(servarch); putchr(' ');
            putfil(sndarch); putchr(' ');
            putfil(netarch); putchr(' ');
            putfil(psstdio); putchr(' ');
            putssl; { OpenSSL, static }
            if hostid = 4 then begin
               { the Mac sound model: the system frameworks, no plugins }
               putstr(' -framework CoreMIDI -framework AudioToolbox');
               putstr(' -framework CoreFoundation -lpthread -lm')
            end else begin
               putstr(' -Wl,--whole-archive -lasound');
               putstr(' -Wl,--no-whole-archive -L/usr/local/lib -lfluidsynth');
               putstr(' -lglib-2.0 -lpcre2-8 -lstdc++ -lpthread -ldl -lm')
            end;
            excact(cmdbuf) { execute command buffer action }

            end

         end else begin

            { No Ami externals: a minimal package (cmach plus the embedded
              deck) that builds without the external dependency stack. }
            if hostid = 3 then begin { windows host }

               { Windows minimal package: the win64 -DPACKAGE object (built with
                 the Ami non-bypass stdio, no -DEXTERNALS) plus the deck and the
                 shared cmach_stdio.o object. File I/O then matches the standalone
                 win64 cmach.exe; no external dependency stack is needed. }
               services.maknam(fnc, pgmpath, '../build/win64/cmach_package_min', 'o');
               services.fulnam(fnc);
               if not exists(fnc) then error('win64 cmach_package_min.o not found');
               services.maknam(cmstdio, pgmpath, '../build/win64/cmach_stdio', 'o');
               services.fulnam(cmstdio);
               putstr(ccname);
               putstr(' -static -g3 -o '); putfil(fns); putchr(' ');
               putfil(fnc); putchr(' ');
               putstr('program_code.c'); putchr(' ');
               putfil(cmstdio); putchr(' ');
               putstr('-lm');
               excact(cmdbuf) { execute command buffer action }

            end else begin

            services.maknam(fnc, pgmpath, '../build/cmach/cmach_package_min', 'o');
            services.fulnam(fnc);
            if not exists(fnc) then error('cmach_package_min.o not found');
            putstr(ccname);
            putstr(' -o '); putfil(fns); putchr(' ');
            putfil(fnc); putchr(' ');
            putstr('program_code.c'); putchr(' ');
            putstr('-lm');
            excact(cmdbuf) { execute command buffer action }

            end

         end

      end

   end else begin { build }

      { remove extention from target, and place the target's executable
        extension (windows targets set exe) }
      services.brknam(prgnam, p, n, e);
      services.maknam(fns, p, n, exeext);
      i := 1; { set 1st command filename }
      clears(cmdbuf); { clear command buffer }
      { find main }
      copy(main, 'main');
      fndfil(main, true);
      if not exists(main) then { not found }
         error('Support module "%" not found', main);
      { find psystem }
      { undefined checking needs the runtime that keeps track of the defined
        locations, and has the heap manager for that (doc/undefined.md) }
      if fchkundef then copy(psystem, 'psystem_chk')
      else copy(psystem, 'psystem');
      fndfil(psystem, true);
      if not exists(psystem) then { not found }
         writeln('*** pc: Error: support module "%"', psystem);
      if windowed and (hostid <> 3) then begin

         { find the widgets module. It overrides the graphics widget stubs from
           a constructor and exports no symbols, so it cannot be force-linked
           from an archive; it is linked as an explicit object. Windows is
           excluded: its graphics model carries a native widget set, so the
           portable widget package is not used there. }
         copy(widgets, 'gnome_widgets');
         fndfil(widgets, true);
         if not exists(widgets) then { not found }
            error('Support module "%" not found', widgets)

      end;
      if fverb then begin

         write('Building executable');
         writeln

      end;
      { build gcc command }
      clears(cmdbuf); { clear command buffer }
      i := 1; { set 1st char }
      putstr(ccname);
      if fstatic then putstr(' -static -g3') else putstr(' -g3');
      putchr(' ');
      { The PE default stack reserve (2mb) is a quarter of the linux default
        (8mb). Deep recursion that fits on linux (the recursive descent
        compiler compiling itself, deviant sources, user recursion) would
        overflow the windows stack, so reserve the linux default explicitly.
        The full reserve is also COMMITTED: windows grows the stack through a
        single guard page, and pgen generated code allocates large and
        variable sized frames with plain rsp adjustments (no stack probes),
        which fault when they skip past the guard page. Committing the whole
        stack up front removes the guard mechanism. -Xlinker is used because
        -Wl, would split the reserve,commit pair at the comma. }
      if hostid = 3 then begin putstr('-Xlinker --stack=');
         ints(numstr, stksiz); putstr(numstr);
         putchr(','); putstr(numstr); putchr(' ') end;
      { An I/O library (terminal or graphics) installs its I/O overrides from a
        constructor in its module object. A program that does not call any of
        its functions (e.g. promoted serial code) would leave that object out
        of the link, so force a reference to pull it in: ami_cursor anchors the
        terminal module, ami_cursorg the graphics module (graphics-only, so it
        unambiguously selects graphics.o). A Mach-O object (a Mac host) names
        a C symbol with a leading underscore. }
      if windowed then begin
         if hostid = 4 then putstr('-Wl,-u,_ami_cursorg')
         else putstr('-Wl,-u,ami_cursorg');
         putchr(' ') end
      else if terminaled then begin
         if hostid = 4 then putstr('-Wl,-u,_ami_cursor')
         else putstr('-Wl,-u,ami_cursor');
         putchr(' ') end;
      { The synthesizer plugins register from constructors and export nothing
        the program references, so force their archive members into the link
        (the same anchoring as the I/O models). The Mac sound model has no
        plugins. }
      if sounded and (hostid <> 4) then begin
         putstr('-Wl,-u,setparamfluid -Wl,-u,setparamdump'); putchr(' ') end;
      putstr('-o');
      putchr(' ');
      putfil(fns);
      putchr(' ');
      putfil(main);
      putchr(' ');
      putstr(lnklst);
      putchr(' ');
      { The widgets object follows the Pascal modules: main falls through into
        the module chain, so a foreign object between main and the modules
        breaks the chain. Its graphics references resolve from the graphics.a
        members the -u anchor has already extracted, and its stdio from
        psystem, later on the line. Not linked on windows (native widgets). }
      if windowed and (hostid <> 3) then begin putfil(widgets); putchr(' ') end;
      putfil(psystem);
      putchr(' ');
      putstr('-lm -lpthread');
      { The Windows services library finds the locale by an HTTP fetch, through
        Winsock, and every program links services, so ws2_32 goes on every
        Windows link and not only the networked ones. It is an import library:
        nothing is pulled in unless referenced. }
      if hostid = 3 then putstr(' -lws2_32');
      { The Mac services library finds the clock setting through
        CoreFoundation, and every program links services. }
      if hostid = 4 then putstr(' -framework CoreFoundation');
      { The graphics window library renders through X11/FreeType/FontConfig
        (Linux). A fully static link needs their entire transitive closure;
        the set below is 'pkg-config --static --libs x11 xext xtst freetype2
        fontconfig' plus -ldl. These must follow the archives that use them.
        The X11 graphics model injects synthetic input through XTest (which
        brings Xi and Xfixes); newer FreeType decompresses through bzip2 and
        brotli. }
      if windowed then begin putchr(' ');
         if hostid = 3 then
            { The Windows graphics model renders through GDI and picks files
              and colors through the common dialogs; user32/kernel32 link
              implicitly. No X11/FreeType/FontConfig closure. winmm supplies
              the joystick calls and the multimedia frame timer. }
            putstr('-lgdi32 -lcomdlg32 -lwinmm')
         else if hostid = 4 then begin
            { The Mac graphics model draws through Cocoa and CoreGraphics,
              with text by CoreText and pictures by ImageIO, and reads
              joysticks through IOKit. }
            putstr('-framework Cocoa -framework CoreGraphics');
            putstr(' -framework CoreText -framework CoreFoundation');
            putstr(' -framework ImageIO -framework QuartzCore');
            putstr(' -framework IOKit')
         end else begin
            putstr('-lXtst -lXi -lXfixes -lXext -lX11 -lpthread -lxcb -lXau -lXdmcp');
            putchr(' ');
            putstr('-lfontconfig -luuid -lexpat -lfreetype -lpng16 -lbz2');
            putchr(' ');
            putstr('-lbrotlidec -lbrotlicommon -lm -lz -ldl')
         end end;
      { The Windows terminal model draws its console window through GDI, so it
        needs gdi32 (the linux terminal is self contained), and winmm for the
        joystick calls and the multimedia frame timer. Harmless for a
        non-terminal program: they are import libraries with nothing pulled in
        unless referenced. The graphics case already carries both above. }
      if terminaled and (hostid = 3) and not windowed then begin putchr(' ');
         putstr('-lgdi32 -lwinmm') end;
      { The Mac terminal model reads joysticks through the HID manager of
        IOKit. }
      if terminaled and (hostid = 4) and not windowed then begin putchr(' ');
         putstr('-framework IOKit -framework CoreFoundation') end;
      { The sound library plays through ALSA and synthesizes through
        fluidsynth (whose closure adds glib and pcre2). The static libasound
        and libfluidsynth are locally built and installed in /usr/local/lib
        by tools/staticdeps/build.sh (the distribution carries only the
        shared libraries). libasound links whole-archive: its device plugins
        resolve through a registry populated by per-member constructors, and
        a member nothing references statically would otherwise be left out
        of the link, losing its registration (e.g. the virtual rawmidi
        plugin on a system with virmidi devices). }
      if sounded then begin putchr(' ');
         if hostid = 3 then
            { The Windows sound model drives the multimedia MIDI/wave API. }
            putstr('-lwinmm')
         else if hostid = 4 then begin
            { The Mac sound model drives CoreMIDI and the AudioToolbox
              synthesizer and players. }
            putstr('-framework CoreMIDI -framework AudioToolbox');
            putstr(' -framework CoreFoundation')
         end else begin
            { glib 2.73 and on (Ubuntu 24.04's 2.80) use pcre2; the earlier
              glib of 20.04 carries its own pcre as a shared library, so
              pcre (pcre1, gone in 26.04) is never named. fluidsynth 2.3
              has C++ members, hence the C++ runtime. }
            putstr('-L/usr/local/lib -lfluidsynth -lglib-2.0 -lpcre2-8');
            putchr(' ');
            putstr('-Wl,--whole-archive -lasound -Wl,--no-whole-archive');
            putchr(' ');
            putstr('-lstdc++ -lm -lpthread -ldl')
         end end;
      { The network library secures connections through OpenSSL. }
      if networked then begin putchr(' ');
         if hostid = 3 then
            { The Windows network model secures connections through the win64
              build of OpenSSL, whose static libraries pull in Winsock (ws2_32)
              and the certificate/crypto system libraries (crypt32, gdi32). }
            putstr('-lssl -lcrypto -lws2_32 -lcrypt32 -lgdi32')
         else if farm64sysv then
            { the arm64 cross link uses the cross toolchain's OpenSSL, which
              libs/openssl.link (found for the host) does not describe }
            putstr('-lssl -lcrypto -lpthread -ldl')
         else begin putssl; putstr(' -lpthread -ldl') end
         end;
      excact(cmdbuf) { execute command buffer action }

   end

end;

{******************************************************************************

Register file

Performs various registration tasks on the file stack. We check if both .obj 
and .sym files are both present, and flag rebuild if not. Then, we check
the time/date of both .obj and .sym files against the .pas and .asm file
(if it exists), and see if the .pas or .asm file is newer than the output
files. If so, it is marked rebuild.
We don't compare the .obj and .sym files against each other. Although they
should be nearly identical, I don't want to get into the situations (like
pausing the linker) that could cause them to be radically different.

******************************************************************************}

{ The intermediate products carry no target identity in their names: the same
  .p6, .s, .o and executable names are used for every build target. The
  products themselves identify their target, however: objects and executables
  by their format magic and machine type, and intermediates by the calling
  convention flags on their option line. These are compared against the
  current target so that a target or mode switch treats the old target's
  products as stale, instead of carrying them into the new build (for example
  linking a native object against the windows runtime). }

{ find the target code an object or executable file was built for:
  0 = unknown, 1 = ELF x86-64, 2 = COFF x86-64, 3 = ELF aarch64 }

function objtgt(view fn: string): integer;

var f: file of char; { object file }
    b: array [1..20] of integer; { header bytes }
    i: integer; { index }
    c: char;    { byte holder }
    r: integer; { result holder }

begin

   r := 0; { set unknown }
   if exists(fn) then begin

      assign(f, fn); { open the file bytewise }
      reset(f);
      i := 1; { read the header }
      while (i <= 20) and not eof(f) do
         begin read(f, c); b[i] := ord(c); i := i+1 end;
      close(f);
      if i > 20 then begin

         if (b[1] = 127) and (b[2] = 69) and (b[3] = 76) and (b[4] = 70) then
            begin { ELF; the machine type is at offset 18 }

            if (b[19] = 62) and (b[20] = 0) then r := 1 { x86-64 }
            else if (b[19] = 183) and (b[20] = 0) then r := 3 { aarch64 }

         end else if (b[1] = 100) and (b[2] = 134) then
            r := 2 { COFF x86-64 }

      end

   end;
   objtgt := r

end;

{ find whether an object was built by the LLVM code generator: the generator
  leaves its IR (.ll) beside the object, pgen its assembly (.s), and the
  object came from whichever was written last. Neither present reads as a
  pgen object (a prebuilt object without its generator output). }

function llvmobj(view fn: string): boolean;

var p, n, e: filnam;          { path components }
    fl, fs:  filnam;          { the IR and assembly names }
    ll, ls:  services.filptr; { their directory entries }
    r:       boolean;

begin

   r := false;
   services.brknam(fn, p, n, e);
   services.maknam(fl, p, n, 'll');
   services.maknam(fs, p, n, 's');
   services.list(fl, ll);
   if ll <> nil then begin

      r := true;
      services.list(fs, ls);
      if ls <> nil then r := ll^.modify >= ls^.modify

   end;
   llvmobj := r

end;

{ find the target code for the current build target }

function tgtcode: integer;

begin

   tgtcode := 1; { ELF x86-64 }
   if hostid = 3 then tgtcode := 2 { COFF x86-64 }
   else if farm64sysv then tgtcode := 3 { ELF aarch64 }

end;

{ find a string within a string }

function fndstr(view s, p: string): boolean;

var i, j: integer; { indexes }
    m: boolean;    { match flag }

begin

   fndstr := false;
   if len(p) <= len(s) then
      for i := 1 to len(s)-len(p)+1 do begin

      m := true;
      for j := 1 to len(p) do if s[i+j-1] <> p[j] then m := false;
      if m then fndstr := true

   end

end;

{ find whether an object was compiled for undefined checking (the chkundef
  option, doc/undefined.md). Such an object carries the marker symbol of its
  module, which ends in a sequence no other name holds. Checked and unchecked
  code is different code from the same source, so an object of the other kind
  is stale whatever its date. }

function chkobj(view fn: string): boolean;

const mrklen = 10; { length of marker ending }

var f:   file of char; { object file }
    mrk: packed array [1..mrklen] of char; { marker ending }
    i:   integer; { number of characters matched }
    c:   char;    { byte holder }
    r:   boolean; { result holder }

begin

   r := false; { set not found }
   mrk := '.chkundef$';
   if exists(fn) then begin

      assign(f, fn); { open the object }
      reset(f);
      i := 0; { none matched }
      while not eof(f) and not r do begin

         read(f, c);
         if c = mrk[i+1] then i := i+1 { next matches }
         else if c = mrk[1] then i := 1 { starts over }
         else i := 0;
         if i = mrklen then r := true { found }

      end;
      close(f)

   end;
   chkobj := r

end;

{ find the calling convention an intermediate was compiled with, from the
  flags on its option line: 0 = none (interpreter/package modes),
  1 = amd64_sysv, 2 = win64, 3 = arm64_sysv, -1 = cannot tell }

function p6conv(view fn: string): integer;

var f: text;    { intermediate file }
    b: linbuf;  { line buffer }
    i: integer; { line counter }
    j: integer; { buffer index }
    c: char;    { character holder }
    r: integer; { result holder }

begin

   r := -1; { set cannot tell }
   if exists(fn) then begin

      assign(f, fn); { open the intermediate }
      reset(f);
      i := 1; { scan the header for the option line }
      while (i <= 20) and not eof(f) and (r < 0) do begin

         for j := 1 to maxlin do b[j] := ' '; { clear the buffer }
         j := 1; { read the line }
         while not eoln(f) and (j <= maxlin) do
            begin read(f, c); b[j] := c; j := j+1 end;
         readln(f);
         if (b[1] = 'o') and (b[2] = ' ') then begin

            { the option line carries the convention when set }
            if fndstr(b, 'win64+') then r := 2
            else if fndstr(b, 'arm64_sysv+') then r := 3
            else if fndstr(b, 'amd64_sysv+') then r := 1
            else r := 0 { no convention: interpreter or package deck }

         end;
         i := i+1

      end;
      close(f)

   end;
   p6conv := r

end;

{ find the convention code for the current build target }

function cnvcode: integer;

begin

   cnvcode := 0; { no convention (interpreter/package modes) }
   if fpgen then begin

      cnvcode := 1; { amd64_sysv }
      if fwindows then cnvcode := 2 { win64 }
      else if farm64sysv then cnvcode := 3 { arm64_sysv }

   end

end;

procedure regfil(fp: filept); { file head }

begin

   { check both .obj and .sym files exist }
   if fp^.obje = nil then fp^.rebld := true { set rebuild }
   else begin { both outputs exist }
  
      { check times on source }
      if fp^.modify > fp^.obje^.modify then
            fp^.rebld := true; { old, set rebuild }
      if fp^.asme <> nil then { assembly exists }
         if fp^.asme^.modify > fp^.obje^.modify then
               fp^.rebld := true { old, set rebuild }

   end;
   { products of another build target are stale regardless of dates }
   if not fp^.rebld and not fp^.excl then begin

      if fp^.obje <> nil then
         if not (fpint or fpmach or fcmach or fpack) then begin

         { the object must match the target format and machine. The object is
           the one this build links, which is in the build path when one is
           set, not beside the source: an object left beside the source by
           another build says nothing about the one in the build path. }
         if objtgt(fp^.obje^.name) <> tgtcode then fp^.rebld := true;
         { an LLVM built object and a pgen built one do not interoperate
           (frame layout, call conventions), so the object must come from the
           selected code generator }
         if llvmobj(fp^.obje^.name) <> fllvm then fp^.rebld := true;
         { the object must be compiled for undefined checking if that is
           selected, and not if it is not }
         if not fp^.rebld then
            if chkobj(fp^.obje^.name) <> fchkundef then fp^.rebld := true

      end;
      if fp^.inte <> nil then begin

         { the intermediate must match the target calling convention }
         if p6conv(fp^.inte^.name) <> cnvcode then fp^.rebld := true

      end

   end;
   { if global rebuild is set, set this rebuild flag }
   if frebld then fp^.rebld := true;
   { If the exclusion flag is on, then no rebuild is ever done. This can go
     ahead and cause an error if an essential file is missing. }
   if fp^.excl then fp^.rebld := false;
   { if the file contains no code, then also exclude from a rebuild }
   if not fp^.code and not compp(fp^.name, prgnam) then fp^.rebld := false
   
end;

{******************************************************************************

Check executive rebuild

Checks if the executive needs to be rebuilt. This would occur if the .obj or
.sym files for the target are newer than the .exe file, or the .exe file does
not exist. Both of these files must have been rebuilt by this point in the
code.

Its possible that the .obj or .sym files could get deleted by another task, so
we output a special error message for that.

******************************************************************************}

procedure chkexc;

var op, sp, ip, ep: filept; { file pointers }
    p, n, e:        filnam; { path components }
    fn:             filnam; { file name save }

begin

   if fpint then begin { executive is an intermediate }

      services.brknam(prgnam, p, n, e); { break program name to components }
      { find the intermediate file }
      services.maknam(fn, p, n, 'p6');
      dolist(fn, ip);
      if ip = nil then excrbl := true; { does not exist }
      if ip <> nil then dispose(ip) { release objects }

   end else if fpmach or fcmach or fpack then begin { executive is a p-machine binary }

      services.brknam(prgnam, p, n, e); { break program name to components }
      { find the pmachine binary file }
      services.maknam(fn, p, n, 'p6o');
      dolist(fn, ip);
      if ip = nil then excrbl := true; { does not exist }
      if fpack then begin

         services.brknam(prgnam, p, n, e); { break program name to components }
         { find the executive file }
         services.maknam(fn, p, n, exeext);
         dolist(fn, ep);
         if ep = nil then excrbl := true { does not exist }
         else if ip <> nil then if ep^.modify < ip^.modify then
            { exec date/time is older than .p6 execute rebuild }
            excrbl := true;
         if ep <> nil then dispose(ep); { release objects }

      end;
      if ip <> nil then dispose(ip); { release objects }

   end else begin { executive is a binary executable }

      services.brknam(prgnam, p, n, e); { break program name to components }
      { find each of .o, .s and executive files }
      services.maknam(fn, p, n, 'o');
      dolist(fn, op);
      services.maknam(fn, p, n, 's');
      dolist(fn, sp);
      services.maknam(fn, p, n, exeext);
      dolist(fn, ep);
      { A missing .o, .s or executable means the executable must be (re)built;
        e.g. a partial clean that removed the intermediates but left the .o and
        executable. (The intermediates the link does not consume are not
        regenerated.) Otherwise rebuild if the executable is older than its .o
        or .s inputs. The compile-stage rebuild check (regfil) independently
        handles a stale or missing object from an edited source. }
      if (op = nil) or (sp = nil) or (ep = nil) then excrbl := true
      else if (ep^.modify < op^.modify) or
              (ep^.modify < sp^.modify) then
         { exec date/time is older than .o or .s, execute rebuild }
         excrbl := true;
      { an executable of another build target is stale regardless of dates }
      if not excrbl then begin

         services.maknam(fn, p, n, exeext);
         if objtgt(fn) <> tgtcode then excrbl := true

      end;
      if ep <> nil then dispose(ep); { release objects }
      if op <> nil then dispose(op);
      if sp <> nil then dispose(sp)

   end

end;

{******************************************************************************

Register files

Registers all of the files in the stack.

******************************************************************************}

procedure regfils;

var fp: filept; { pointer for files stack }

begin

   fp := filstk; { index top of stack }
   while fp <> nil do begin { traverse }

      regfil(fp); { register single file }
      fp := fp^.stack { next }

   end

end;

{*******************************************************************************

Parse and load instruction file

Parses and loads a list of instructions from the instruction file. The format
of the instruction file is:

! comment

command param param...param

Implemented instructions

exclude <path>/<file>

Causes the given path or file to be excluded from actions. Instead of adding a
missing file there to a compile list, for example, an error will be produced
instead. This command is used to protect library areas from recompilation.

package <name> [<name>]...

Indicates the given interface names are contained within the package file,
which is a standard object that was multiply linked.

usespath <path>

Sets the uses path. This can also come from the environment, and if it appears
here, will override the environment setting. This is the normal method used to
create an "environment free" setup.

copy <source> <destination>

Copies the source file to the destination after a successful build. Paths
are relative to the instruction file. (The hosts tree is no longer filled
this way: make hostinstall places the finished product set in the leaf it
belongs in, see the makefile.)

cc <command>

Sets the C compiler/linker driver used to assemble and link (default gcc).
A cross target sets its cross toolchain driver here.

codegen <command>

Sets the code generator command (default pgen). A cross target that uses a
different code generator binary sets it here.

compiler <command>

Sets the compiler command (default pcom). A target with another machine
model sets it here: the 32 bit targets compile with pcom32, the compiler
built with the 32 bit machine parameter block (4 byte integers and
pointers), and generate with pgen_llvm32.

exeext <extension>

Sets the executable file extension (default none). The windows targets set
exe here.

llvm
nllvm

Selects, or deselects, the LLVM IR target as the executable mode: the LLVM
code generator and clang in place of pgen and gcc, as the -llvm option does.
A mode given on the command line (-pint, -pgen, -llvm, ...) outranks this,
so the instruction sets the default. llvm must precede any "begin llvm"
block it is to enable, since blocks are evaluated as the file is read; nllvm
also restores the default tools (gcc, pgen) that such a block replaced, so
it belongs before any target block that sets its own.

begin <tag>
...
end

Conditional block: the instructions between begin and end apply only if the
given tag is set. The tags are the hosts (linux, bsd, windows, mac), the
calling conventions (amd64_sysv, win64, arm64_sysv), matching the host this
pc runs on (or the host override flag) and the calling convention in force,
llvm, set when the LLVM IR code generator is selected (-llvm, or the llvm
instruction), and the target machine, its architecture (x86, arm, riscv) and
bit size (bit32, bit64), from the -x86/-arm/-riscv and -bit32/-bit64 options
(default: the build host). The machine tags name the hosts tree leaves. Blocks
nest.

*******************************************************************************}

procedure parinst(view ifn: string);

label nextline; { go to next line }

const cmdmax = 250;

var inshan:  parse.parhan; { handle for instruction parsing }
    pn:      filnam;       { path of instruction file }
    fn:      filnam;       { filename holder }
    fn2:     filnam;       { second filename holder }
    en:      filnam;       { extension holder }
    cp:      filnam;       { current path holder }
    cmd:     filnam;       { command verb }
    err:     boolean;      { parsing error }
    lp:      lstptr;       { pointer to file list entry }
    pp:      pkgptr;       { pointer to package list entry }
    cyp:     cpyptr;       { pointer to hosts copy entry }
    condlvl: integer;      { active conditional block level }
    tagact:  boolean;      { conditional tag is active }
    i:       integer;      { integer value holder }

procedure inserr(view es: string);

begin

   parse.prterr(inshan, output, es, true); { print error }
   parse.getlin(inshan); { skip to new line }
   goto nextline

end;

{ skip spaces allowing '\' to bridge lines }

procedure lskpspc(inshan: parse.parhan);

begin

   while not parse.endfil(inshan) and not parse.endlin(inshan) and 
         ((parse.chkchr(inshan) = ' ') or (parse.chkchr(inshan) = '\\')) do begin

      parse.skpspc(inshan); { skip any spaces }
      if parse.chkchr(inshan) = '\\' then parse.getlin(inshan) { get next line }

   end

end;

{ parse filename or string }

procedure parfilstr(var fn: string);

begin

   if parse.chkchr(inshan) = '"' then { check quoted }
      parse.parstr(inshan, fn, err) { get string parameter }
   else
      parse.parfil(inshan, fn, false, err); { get file parameter }
   if err then inserr('Invalid filename');

end;

{ clean ';' separated path for relative directories }

procedure cleanpath(var pt: string);

var w:  filnam;
    ts: filnam;
    i:  integer;

begin

   clears(ts); { clear result }
   repeat

      { extract a single path from the module path }
      i := indexp(pt, ';'); { find location of path divider }
      if i = 0 then begin { only one path left, use the whole thing }

         copy(w, pt); { place }
         clears(pt) { clear out the rest }

      end else begin { extract single path }

         extract(w, pt, 1, i-1); { get the path }
         extract(pt, pt, i+1, len(pt)) { remove from module path }

      end;
      services.fulnam(w);
      { add new path }
      if ts[1] <> ' ' then cat(ts, ';');
      cat(ts, w)

   until i = 0; { no more paths to extract }
   copy(pt, ts) { copy back result }

end;

{ match a conditional tag name; sets whether the tag is active }

function tagcon(view s: string; var act: boolean): boolean;

begin

   tagcon := true; act := false;
   if compp(s, 'linux') then act := hostid = 1
   else if compp(s, 'bsd') then act := hostid = 2
   else if compp(s, 'windows') then act := hostid = 3
   else if compp(s, 'mac') then act := hostid = 4
   else if compp(s, 'amd64_sysv') then act := famd64sysv
   else if compp(s, 'win64') then act := fwindows
   else if compp(s, 'arm64_sysv') then act := farm64sysv
   else if compp(s, 'llvm') then act := fllvm
   else if compp(s, 'x86') then act := fx86
   else if compp(s, 'arm') then act := farm
   else if compp(s, 'riscv') then act := friscv
   else if compp(s, 'bit32') then act := fbit32
   else if compp(s, 'bit64') then act := fbit64
   else tagcon := false

end;

{ skip an inactive conditional block, tracking nested blocks. Enters with the
  position after the block header's tag; consumes lines through the matching
  "end" line. }

procedure skipblk;

var lvl: integer; { block nesting level }
    w:   filnam;  { word holder }
    err: boolean; { parsing error }

begin

   lvl := 1; { we are inside one block }
   { consume the rest of the header line }
   while not parse.endlin(inshan) do parse.getchr(inshan);
   while (lvl > 0) and not parse.endfil(inshan) do begin

      parse.getlin(inshan); { next line }
      parse.skpspc(inshan); { skip leading spaces }
      if not parse.endlin(inshan) and (parse.chkchr(inshan) <> '!') then begin

         parse.parlab(inshan, w, err); { get first word }
         if not err then begin

            if compp(w, 'end') then lvl := lvl-1
            else if compp(w, 'begin') then lvl := lvl+1 { a nested block }

         end

      end;
      { consume the rest of the line }
      if lvl > 0 then
         while not parse.endlin(inshan) do parse.getchr(inshan)

   end;
   if lvl > 0 then inserr('Unterminated conditional block')

end;

begin

   if fverb then writeln('Reading instruction file', ifn:*);
   condlvl := 0; { no conditional blocks open }
   services.brknam(ifn, pn, fn, en); { extract path of instruction file }
   services.getcur(cp); { save current path }
   { this makes relative paths work }
   services.setcur(pn); { set path to instruction file path }
   parse.openpar(inshan); { open parser }
   parse.openfil(inshan, ifn, cmdmax); { open file to parse }

   nextline: { start new line }

   while not parse.endfil(inshan) do begin { process instructions }
   
      parse.skpspc(inshan); { skip leading spaces }
      if parse.chkchr(inshan) = '!' then { skip comment line }
         while not parse.endlin(inshan) do parse.getchr(inshan)
      else if not parse.endlin(inshan) then begin { command line }

         parse.parlab(inshan, cmd, err); { get command word }
         if err then inserr('Invalid command');
         { find command }
         if compp(cmd, 'exclude') then 
            while not parse.endlin(inshan) do begin

            lskpspc(inshan); { skip trailinging spaces }
            parfilstr(fn); { get filename }
            services.fulnam(fn); { expand it }
            new(lp); { get new exclude list entry }
            copy(lp^.name, fn); { place name as filename }
            lp^.next := exclude; { push onto list }
            exclude := lp;
            lskpspc(inshan) { skip trailing spaces }

         end else if compp(cmd, 'package') then begin 

            lskpspc(inshan); { skip trailing spaces }
            parfilstr(fn); { get filename }
            services.fulnam(fn); { expand it }
            new(pp); { get new packaging entry }
            copy(pp^.name, fn); { place package root name }
            pp^.next := package; { push onto package list }
            package := pp;
            pp^.lst := nil; { clear contents list }
            parse.skpspc(inshan); { skip spaces }
            if parse.chkchr(inshan) <> '=' then inserr('''='' expected');
            parse.getchr(inshan); { skip '=' }
            repeat { parse components }

               lskpspc(inshan); { skip trailing spaces }
               parfilstr(fn); { get filename }
               services.fulnam(fn); { expand it }
               new(lp); { get new list entry }
               copy(lp^.name, fn); { place package root name }
               lp^.next := pp^.lst; { push onto package list }
               pp^.lst := lp;
               lskpspc(inshan) { skip trailing spaces }

            until parse.endlin(inshan) { until line end }

         end else if compp(cmd, 'modulepath') then begin

            lskpspc(inshan); { skip trailing spaces }
            if parse.chkchr(inshan) = '"' then { check quoted }
               parse.parstr(inshan, fn, err) { get string parameter }
            else
               parse.parwrd(inshan, fn, err); { get module path }
            if err then inserr('Uses path too long or invalid');
            cleanpath(fn); { clean the path up }
            if modpth[1] = ' ' then copy(modpth, fn) { just copy }
            else begin

              cat(modpth, ';'); { separate paths }
              cat(modpth, fn) { add new paths }

            end

         end else 
            { standard mode }
            if compp(cmd, 'standard') then 
               begin siso7185 := true; fiso7185 := true end
         else
            { no standard mode }
            if compp(cmd, 'nstandard') then 
               begin siso7185 := true; fiso7185 := false end
         else
            { check input overflow }
            if compp(cmd, 'overflow') then 
              begin schkoverflo := true; fchkoverflo := true end
         else
            { no check input overflow }
            if compp(cmd, 'noverflow') then
               begin schkoverflo := true; fchkoverflo := false end
         else
            { check references }
            if compp(cmd, 'refer') then
               begin sreference := true; freference := true end
         else
            { no check references }
            if compp(cmd, 'nrefer') then
               begin sreference := true; freference := false end
         else
            { keep terminal window }
            if compp(cmd, 'keepterminalwindow') then fngwin := true
         else
            { no keep terminal window }
            if compp(cmd, 'nkeepterminalwindow') then fngwin := false
         else
            { generate coff symbols in binary }
            if compp(cmd, 'symcoff') then fsymcof := true
         else
            { no generate coff symbols in binary }
            if compp(cmd, 'nosymcoff') then fsymcof := false
         else if compp(cmd, 'cc') then begin

            { set the C compiler/linker driver command }
            lskpspc(inshan); { skip spaces }
            parfilstr(fn); { get command }
            copy(ccname, fn)

         end else if compp(cmd, 'codegen') then begin

            { set the code generator command }
            lskpspc(inshan); { skip spaces }
            parfilstr(fn); { get command }
            copy(cgname, fn)

         end else if compp(cmd, 'compiler') then begin

            { set the compiler command }
            lskpspc(inshan); { skip spaces }
            parfilstr(fn); { get command }
            copy(cpname, fn)

         end else if compp(cmd, 'exeext') then begin

            { set the executable file extension }
            lskpspc(inshan); { skip spaces }
            parfilstr(fn); { get extension }
            copy(exeext, fn)

         end else if compp(cmd, 'stacksize') then begin

            { set the windows executable stack reserve in bytes (accepts a
              decimal, or a $/&/% radix prefixed, number). A command line
              -stacksize wins, so honor the file value only when unset. }
            lskpspc(inshan); { skip spaces }
            parse.parnum(inshan, i, 10, err); { get size }
            if err then inserr('Invalid stack size')
            else if not sstksiz then stksiz := i

         end else if compp(cmd, 'copy') then begin

            { copy product to destination after a successful build }
            lskpspc(inshan); { skip spaces }
            parfilstr(fn); { get source filename }
            services.fulnam(fn); { expand it }
            lskpspc(inshan); { skip spaces }
            parfilstr(fn2); { get destination filename }
            services.fulnam(fn2); { expand it }
            new(cyp); { get new copy list entry }
            copy(cyp^.src, fn); { place source }
            copy(cyp^.dst, fn2); { place destination }
            cyp^.next := copies; { push onto copy list }
            copies := cyp

         end else if compp(cmd, 'end') then begin

            { close conditional block }
            if condlvl > 0 then condlvl := condlvl-1
            else inserr('"end" without conditional block')

         end else if compp(cmd, 'begin') then begin

            { conditional block header: begin <tag> }
            lskpspc(inshan); { skip spaces }
            parse.parlab(inshan, fn, err); { get the tag }
            if err then inserr('Tag expected');
            if not tagcon(fn, tagact) then inserr('No such tag');
            if tagact then condlvl := condlvl+1 { active: process contents }
            else skipblk { inactive: skip to matching end }

         end else if compp(cmd, 'llvm') then begin

            { the LLVM IR target as the executable mode, unless the command
              line chose a mode. The target translates the amd64_sysv
              intermediate, so it implies that convention, as on the command
              line; a block that follows in the file sees the flag set. }
            { A windows target has the win64 convention set by now, as the
              default of the native code generator for that host. On a
              windows host that is not a choice of the user's, and gives way
              to the convention of the LLVM target; a convention the user
              named does not. A windows target built on another host (the
              cross build of the windows tools) stays with the native code
              generator: the clang of that host does not make windows
              programs as it stands. }
            if not smode then begin
               if (fwindows and not (dwindows and (psystem_host = 3))) or
                  farm64sysv then
                  inserr('The llvm target requires the amd64_sysv calling convention');
               fpint := false; fpmach := false; fcmach := false; fpack := false;
               fpgen := true; fllvm := true;
               famd64sysv := true; samd64sysv := true;
               fwindows := false; swindows := false
            end

         end else if compp(cmd, 'nllvm') then begin

            { back to the native code generator, unless the command line
              chose a mode: the flag, and the tools an llvm block may have
              set }
            if not smode then begin
               fllvm := false;
               copy(ccname, 'gcc'); copy(cgname, 'pgen'); copy(cpname, 'pcom');
               { the native code generator of a windows target takes the
                 win64 convention, which the llvm instruction set aside }
               if dwindows then begin
                  fwindows := true; swindows := true;
                  famd64sysv := false; samd64sysv := false
               end
            end

         end else inserr('No such instruction');
         parse.skpspc(inshan); { skip trailing spaces }
         if parse.chkchr(inshan) = '!' then { skip comment line }
            while not parse.endlin(inshan) do parse.getchr(inshan);
         if not parse.endlin(inshan) then inserr('Invalid command')
         
      end;
      parse.getlin(inshan) { skip to new line }

   end;
   if condlvl > 0 then
      error('Unterminated conditional block in instruction file %', ifn);
   parse.closefil(inshan); { close the file }
   parse.closepar(inshan); { close the parser instance }
   services.setcur(cp) { reset to current path }

end;

{******************************************************************************

Perform hosts tree copies

Executes the copy instructions collected from the instruction files. Run
after a successful build, so the products copied are up to date.

*******************************************************************************}

procedure docopies;

var p:      cpyptr; { copy list pointer }
    cmdbuf: linbuf; { command buffer }
    i:      lininx; { index for that }

{ place output character }

procedure putchr(c: char);

begin

   if i > maxlin then { overflow }
      error('Copy command too long');
   cmdbuf[i] := c; { place character }
   i := i+1

end;

{ place string in output }

procedure putstr(view s: string);

var i: integer; { index for name }

begin

   for i := 1 to len(s) do putchr(s[i])

end;

{ place filename in output. A name with a space in it is placed in quotes, so
  that it reaches the tool as one parameter; the tools take a quoted name the
  same way (see getcommandline and assignexternal in psystem). The C runtime
  on windows takes a quote after a backslash as a literal quote, so the
  backslashes ending a quoted name are doubled. }

procedure putfil(view s: string);

var x: integer; { index for name }
    q: boolean; { name needs quotes }

begin

   q := false;
   for x := 1 to len(s) do if s[x] = ' ' then q := true;
   if q then putchr('"');
   for x := 1 to len(s) do putchr(s[x]);
   if q then begin

      x := len(s);
      while x >= 1 do
         if s[x] = '\\' then begin putchr('\\'); x := x-1 end else x := 0;
      putchr('"')

   end

end;

begin

   p := copies; { index top of copy list }
   while p <> nil do begin

      i := 1; { set 1st command character }
      clears(cmdbuf); { clear command buffer }
      putstr('cp');
      putchr(' ');
      putfil(p^.src^);
      putchr(' ');
      putfil(p^.dst^);
      excact(cmdbuf); { execute command buffer action }
      p := p^.next

   end

end;

begin

   filstk := nil; { clear the files stack }
   services.filchr(valfch); { get the filename valid characters }
   clears(modpth); { clear module path }
   clears(bldpth); { clear build path }
   filcnt := 0; { clear files counter }
   filact := nil; { clear actions list }
   actcnt := 0; { set no actions performed }
   excrbl := false; { set executive does not need rebuild }
   exclude := nil; { clear exclude list }
   package := nil; { clear package list }

   { set flags }
   fverb := false; { verbose flag }
   ftree := false; { list dependency tree }
   fact := false; { list actions }
   fdry := false; { do not perform actions }
   frebld := false; { rebuild all }
   fdoc := false; { generate documentation }
   fhtml := false; { generate html documentation }
   fhelp := false; { print help }
   fstatic := false; { link dynamic by default (the host sets the real default below) }
   sstatic := false; { static/dynamic not selected by the user }
   fdeftrm := false; { set no default to terminal mode }
   fdefgra := false; { set no default to graphical mode }
   fpint := false; { set no pint (interpreter) }
   spint := false;
   fpmach := false; { set no pmach (interpreter) }
   spmach := false;
   fcmach := false; { set no cmach (interpreter) }
   scmach := false;
   fpack := false; { set no package (interpreter) }
   spack := false;
   fpgen := true; { set executable mode by default }
   spgen := false;
   fllvm := false; { set no LLVM IR target }
   smode := false; { no output mode from the command line yet }
   { the target machine: the build host, x86 64 bit, until pc asks the
     runtime which machine it was built for }
   fx86 := true; farm := false; friscv := false; fbit32 := false; fbit64 := true;
   sllvm := false;
   { passthrough }
   fprtlabdef := false;  
   sprtlabdef := false;  
   fprtlab := false;
   sprtlab := false;
   flstcod := false;
   slstcod := false;
   fchk := false;
   schk := false;
   fsourceset := false;  
   ssourceset := false;  
   fvarblk := false;     
   svarblk := false;     
   fexperror := false;   
   sexperror := false;   
   fecholine := false;   
   secholine := false;   
   flist := false;      
   slist := false;      
   fbreakheap := false;  
   sbreakheap := false;  
   frecycle := false;    
   srecycle := false;    
   fchkoverflo := false; 
   schkoverflo := false; 
   fchkreuse := false;   
   schkreuse := false;   
   fchkundef := false;   
   schkundef := false;   
   freference := false;  
   sreference := false;  
   fiso7185 := false;    
   siso7185 := false;    
   fprttables := false;  
   sprttables := false;  
   fundestag := false;   
   sundestag := false;   
   fchkvar := false;     
   schkvar := false;     
   fdebug := false;
   sdebug := false;
   fdebugflt := false;
   sdebugflt := false;
   fdebugsrc := false;
   sdebugsrc := false;
   fprtlex := false;     
   sprtlex := false;     
   fprtdisplay := false; 
   sprtdisplay := false; 
   flineinfo := false;   
   slineinfo := false;   
   fmrklin := false;
   smrklin := false;
   famd64sysv := false;
   samd64sysv := false;
   fwindows := false;
   swindows := false;
   dwindows := false;
   farm64sysv := false;
   sarm64sysv := false;
   fhlinux := false; shlinux := false;
   fhbsd := false; shbsd := false;
   fhwindows := false; shwindows := false;
   fhmac := false; shmac := false;
   flinuxexe := false; slinuxexe := false;
   fbsdexe := false; sbsdexe := false;
   fwindowsexe := false; swindowsexe := false;
   fmacexe := false; smacexe := false;
   copies := nil; { clear hosts tree copy list }
   hostid := 0; { set host unknown }
   copy(ccname, 'gcc'); { set default C compiler/linker driver }
   copy(cgname, 'pgen'); { set default code generator }
   copy(cpname, 'pcom'); { set default compiler }
   clears(exeext); { set no executable extension }
   stksiz := stacksizedef; { set default windows stack reserve }
   sstksiz := false; { stack reserve not set on command line }
   serrfil := false;
   slistfil := false;

   fngwin := false; { do not override graphical windows switch }
   fsymcof := false; { do not generate coff symbols }
   siolib := false; { set no serial library found }
   windowed := false; { set no graphical windowing library found }
   terminaled := false; { set terminal is not the I/O library }
   errexit := false; { set no error exit }

   { process command line }
   parse.openpar(cmdhan); { open parser }
   parse.opencommand(cmdhan, cmdmax); { open command line level }
   services.filchr(valfch); { get the filename valid characters }
   valfch := valfch-['=','-']; { remove parsing characters }
   parse.setfch(cmdhan, valfch); { set that for active parsing }
   paropt; { parse command options }
   if fhelp then begin

      write('PC compiler shell vs. ', majorver:1, '.', minorver:1);
      if experiment then write('.x');
      writeln(' Copyright (C) 2025 S. A. Franco');
      writeln;
      writeln('Usage: pc [options] <filename> [options]');
      writeln;
      writeln('Options:');
      writeln('  -h   -help                Print this help message');
      writeln('  -v   -verbose             Verbose mode');
      writeln('  -t   -tree                List dependency tree');
      writeln('  -a   -action              List actions');
      writeln('  -d   -dry                 Do not perform actions');
      writeln('  -r   -rebuild             Rebuild all');
      writeln('  -doc -document            Generate documentation');
      writeln('       -html                Generate HTML documentation');
      writeln('       -pint                Compile for pint (interpreter)');
      writeln('       -pmach               Compile for pmach (interpreter)');
      writeln('       -cmach               Compile for cmach (interpreter)');
      writeln('       -package             Compile for package mode');
      writeln('       -pgen                Compile for pgen mode (executable)');
      writeln('       -llvm                Compile for pgen mode through LLVM IR (clang)');
      writeln('  -ktw -keepterminalwindow  Keep terminal window');
      writeln('  -sc  -symcoff             Generate COFF symbols');
      writeln('       -static -nstatic     Link static or dynamic (default: static on');
      writeln('                            windows, dynamic elsewhere)');
      writeln('  -dt  -defaultterminal     Default to terminal mode');
      writeln('  -dg  -defaultgraphical    Default to graphical mode');
      writeln('  -mp  -modulepath=<path>   Set module search path');
      writeln('  -bp  -buildpath=<path>    Place generated components here');
      writeln('  -ef  -errfile=<file>      Set error output file');
      writeln('       -stacksize=<n>       Windows executable stack reserve, bytes');
      writeln('       -linuxexe            Run tools from the linux host executables');
      writeln('       -bsdexe              Run tools from the bsd host executables');
      writeln('       -windowsexe          Run tools from the windows host executables');
      writeln('       -macexe              Run tools from the mac host executables');
      writeln;
      writeln('Passthrough options (passed to compiler):');
      writeln('  -l   -list                Generate listing');
      writeln('  -s   -iso7185             ISO 7185 standard mode');
      writeln('  -o   -chkoverflo          Check overflow');
      writeln('  -a   -debugflt            Debug filter');
      writeln('  -f   -debugsrc            Debug source');
      writeln('       -chk                 Enable checking');
      writeln('       -debug               Enable debug mode');
      writeln('       -reference           Check references');
      writeln('       -amd64_sysv         Use SYS V AMD64 ABI calling convention');
      writeln('       -windows            Use Windows x64 calling convention');
      writeln('       -x86 -arm -riscv    Target machine architecture (llvm mode)');
      writeln('       -bit32 -bit64       Target machine bit size (llvm mode)');
      goto 99

   end;
   if parse.endlin(cmdhan) then error('Filename expected');
   parse.skpspc(cmdhan); { skip spaces }
   if parse.chkchr(cmdhan) = '"' then { parse string }
      parse.parstr(cmdhan, prgnam, err) { get string parameter }
   else 
      parse.parfil(cmdhan, prgnam, false, err); { parse filename }
   if err then error('Invalid filename');
   paropt; { parse command options }
   parse.skpspc(cmdhan); { skip to end }

   if fverb then begin

      writeln;
      write('PC compiler shell vs. ', majorver:1, '.', minorver:1);
      if experiment then write('.x');
      writeln(' Copyright (C) 2025 S. A. Franco');
      writeln

   end;

   if not parse.endlin(cmdhan) then error('Invalid command line');
   { a command line module path has priority; otherwise take any environment
     module path }
   if modpth[1] = ' ' then
      services.getenv('MODULEPATH', modpth); { get any module path }
   if fverb and (modpth[1] <> ' ') then 
      writeln('Environment module path: ', modpth:*);
   { determine the host: an override flag wins, otherwise ask the runtime
     which host this pc was built for }
   if shlinux then hostid := 1
   else if shbsd then hostid := 2
   else if shwindows then hostid := 3
   else if shmac then hostid := 4
   else hostid := psystem_host;
   { Default link mode, unless the user selected one with -static/-nstatic.
     Windows links static: the C runtime and OpenSSL are not otherwise on the
     target, and the static product is portable there. Linux (and the other
     glibc hosts) link the C library dynamically: a static glibc still loads
     the host's name service modules (the libnss_ shared objects) at runtime
     and those must match the glibc version compiled in, so a static product
     only runs on the release it was built on, whereas a dynamic one built
     against an older glibc runs on every newer release. }
   if not sstatic then fstatic := hostid = 3;
   { determine the default calling convention for executable builds, unless
     the user selected one. The target host implies the convention: a windows
     target uses win64; otherwise the convention this pc was built with
     applies. This must precede the instruction files, whose conditional
     blocks test the convention. }
   { the LLVM IR target translates the amd64_sysv intermediate: it implies
     that convention (the generated code runs on the host, so the target
     machine of the deck does not matter to it) }
   if fllvm then begin

      if swindows or sarm64sysv then
         error('The llvm target requires the amd64_sysv calling convention');
      famd64sysv := true; samd64sysv := true

   end;
   { A Mac host is an arm64 machine, but the arm64 code generator does not
     make its objects (it writes for linux): the LLVM target is the one way
     to an executable there, and its deck is the amd64_sysv one, so that is
     the default and not the convention of the machine. }
   if fpgen and not samd64sysv and not swindows and not sarm64sysv then begin

      if hostid = 3 then begin
         fwindows := true; swindows := true; dwindows := true
      end
      else if psystem_callcon = 4 then begin
         fwindows := true; swindows := true
      end else if (psystem_callcon = 6) and (hostid <> 4) then begin
         farm64sysv := true; sarm64sysv := true
      end else begin famd64sysv := true; samd64sysv := true end

   end;
   { validate the host/convention combination: the win64 convention is the
     windows convention and the only one the native code generator implements
     for windows targets. The LLVM target is the exception: its deck is the
     amd64_sysv one on every machine, and clang applies the convention of the
     machine to the calls. }
   if fpgen then begin

      if fwindows and (hostid <> 3) then
         error('The win64 calling convention requires the windows host');
      if (hostid = 3) and not fwindows and not fllvm then
         error('The windows host requires the win64 calling convention')

   end;
   { find any instruction files for us }
   services.getpgm(pgmpath); { get the program path }
   services.getusr(usrpath); { get the user path }
   services.getcur(curpath); { get the current path }
   services.maknam(tmpnam, pgmpath, 'pc', 'ins'); { create instruction file name }
   if exists(tmpnam) then parinst(tmpnam);
   if not comp(usrpath, pgmpath) then begin

      { program and user paths are not identical }
      services.maknam(tmpnam, usrpath, 'pc', 'ins'); { create instruction file name }
      services.fulnam(tmpnam); { normalize }
      if exists(tmpnam) then parinst(tmpnam);
      if not comp(curpath, pgmpath) and not comp(curpath, usrpath) then begin

         { current path not equal to any of program or user paths }
         services.maknam(tmpnam, curpath, 'pc', 'ins'); { create instruction file name }
         services.fulnam(tmpnam); { normalize }
         if exists(tmpnam) then parinst(tmpnam)

      end

   end;
   if fverb and (modpth[1] <> ' ') then 
      writeln('Final module path: ', modpth:*);
   services.brknam(prgnam, tarpath, n, e); { add Pascal extention }
   services.maknam(prgnam, tarpath, n, 'pas');
   { Check the program source exists before fulnam expands the path. A missing
     program (or a mistyped directory) then reports clearly here, instead of
     faulting inside fulnam when it cannot resolve a non-existent directory. }
   if not exists(prgnam) then
      error('Program file "%" does not exist', prgnam);
   services.fulnam(prgnam); { expand relative }
   { see if there is an instruction file to go with it }
   services.maknam(tmpnam, tarpath, n, 'ins');
   services.fulnam(tmpnam); { normalize }
   if exists(tmpnam) then parinst(tmpnam);
   logfil(prgnam, hp); { form tree from file }
   stdlib; { place standard libary }
   fndpkg; { find any included packages }
   regfils; { register files }
   if ftree then prtree; { print out the dependency tree }
   fndlnk; { find linking order }
   doacts; { perform per file actions }
   { #169 item 4: redirect the program's generated products to the build path }
   if bldpth[1] <> ' ' then begin
      services.brknam(prgnam, tmpnam, n, e);
      services.maknam(prgnam, bldpth, n, e)
   end;
   chkexc; { check executable needs rebuild }
   if (actcnt = 0) and not excrbl then
      writeln('No action required, files up to date')
   else begin

      if hp^.pgm then dolink; { perform link }
      docopies { place built products in the hosts tree }

   end;
   if fverb and (actcnt > 0) then begin

      writeln;
      writeln('Build complete');

   end;

   99: { terminate program }

   seterr(ord(errexit))

end.
