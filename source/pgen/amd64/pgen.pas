{*******************************************************************************
*                                                                              *
*                     AMD64 code generator for Pascal-P6                       *
*                                                                              *
* Generates assembly code for AMD64 and gcc.                                   *
*                                                                              *
* This software is covered by the 3-clause BSD license.                        *
*                                                                              *
* Copyright 2025 Scott A. Franco                                               *
*                                                                              *
* Redistribution and use in source and binary forms, with or without           *
* modification, are permitted provided that the following conditions are met:  *
*                                                                              *
* 1. Redistributions of source code must retain the above copyright notice,    *
* this list of conditions and the following disclaimer.                        *
*                                                                              *
* 2. Redistributions in binary form must reproduce the above copyright notice, *
* this list of conditions and the following disclaimer in the documentation    *
* and/or other materials provided with the distribution.                       *
*                                                                              *
* 3. Neither the name of the copyright holder nor the names of its             *
* contributors may be used to endorse or promote products derived from this    *
* software without specific prior written permission.                          *
*                                                                              *
* THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND CONTRIBUTORS “AS IS”  *
* AND ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT LIMITED TO, THE    *
* IMPLIED WARRANTIES OF MERCHANTABILITY AND FITNESS FOR A PARTICULAR PURPOSE   *
* ARE DISCLAIMED. IN NO EVENT SHALL THE COPYRIGHT HOLDER OR CONTRIBUTORS BE    *
* LIABLE FOR ANY DIRECT, INDIRECT, INCIDENTAL, SPECIAL, EXEMPLARY, OR          *
* CONSEQUENTIAL DAMAGES (INCLUDING, BUT NOT LIMITED TO, PROCUREMENT OF         *
* SUBSTITUTE GOODS OR SERVICES; LOSS OF USE, DATA, OR PROFITS; OR BUSINESS     *
* INTERRUPTION) HOWEVER CAUSED AND ON ANY THEORY OF LIABILITY, WHETHER IN      *
* CONTRACT, STRICT LIABILITY, OR TORT (INCLUDING NEGLIGENCE OR OTHERWISE)      *
* ARISING IN ANY WAY OUT OF THE USE OF THIS SOFTWARE, EVEN IF ADVISED OF THE   *
* POSSIBILITY OF SUCH DAMAGE.                                                  *
*                                                                              *
*******************************************************************************}

program pgen(output);

joins services;

uses endian,      { endian mode }
     mpb,         { machine parameter block }
     version,     { current version number }
     parcmd,      { command line parsing }
     registers,   { cpu specific registers }
     independent; { cpu independent module }

label 99;

const shadowsize = 32; { Windows x64 caller allocated shadow space }
      maxpar = 128;    { maximum parameters of a routine }
      ipjslot = 8;     { frame offset of the non-local goto table pointer }
      jmpbufsz = 256;  { bytes of a psystem_setjmp buffer (psystem_exc.h) }
      expfrmsz = 272;  { bytes of an exception frame: the buffer, the
                         enclosing frame, the vector (psystem_exc.h) }
      ovfbase = 40;    { frame offset of the first overflow parameter: past
                         the header and the return address }
      sfoslot = 16;    { frame offset where a caller leaves the result frame
                         pointer for the routine it calls }
      resslot = 24;    { frame offset where a routine keeps its own result
                         frame pointer }

{ Code strip tracking. Initializer code strips sit outside any routine body,
  start at a code label and end with ret. They are entered by call from an
  aligned routine body, so the stack starts 8 bytes below the body's
  alignment, and assemble sets the stack tracking to match. Module startup
  code sits outside any routine body too, but is entered aligned and does
  not start at a code label. }
var inbody: boolean; { between a routine's mst and its return }
    strip:  boolean; { in an initializer code strip }
    stkadr: integer; { stack address tracking, 0 is 16 byte aligned }

{ Non-local goto. A label that is the target of a goto from a nested routine
  is armed with a setjmp in the prologue of the routine that owns it: the
  prologue keeps a table of (label key, jmp_buf) in the frame, its pointer
  at ipjslot, and the goto finds the owner's activation through the display
  and longjmps to the entry (psystem_llvm_ipj, shared with the LLVM target).
  The nested routines precede their parent, so every goto into a routine has
  been seen when its prologue is written; a target is pending from the goto
  until the label is defined, and every routine of the target's level opened
  meanwhile arms it (a routine that is not the owner arms an entry nothing
  uses). The windows flavor keeps the frame pointer and stack mark reload. }
type ipjptr = ^ipjety;
     ipjety = record name: pstring; key, lvl: integer; next: ipjptr end;
var ipjpend: ipjptr; { the goto targets pending definition }

{ the number of a label modnam.N }
function labelkey(s: pstring): integer;
var i, v: integer;
begin
  v := 0; i := 1;
  while i <= max(s^) do begin
    if s^[i] = '.' then v := 0
    else if s^[i] in ['0'..'9'] then v := v*10+ord(s^[i])-ord('0');
    i := i+1
  end;
  labelkey := v
end;

{ note a goto target: the label, owned by the routine at level p }
procedure noteipj(sp: pstring; p: integer);
var ip: ipjptr; f: boolean;
begin
  f := false; ip := ipjpend;
  while ip <> nil do begin
    if compcp(ip^.name^, sp^) then f := true;
    ip := ip^.next
  end;
  if not f then begin
    new(ip); ip^.name := sp; ip^.key := labelkey(sp); ip^.lvl := p;
    ip^.next := ipjpend; ipjpend := ip
  end
end;

{ a label defined: it is no longer pending }
procedure claimipj(view s: string);
var ip, lp, np: ipjptr;
begin
  ip := ipjpend; lp := nil;
  while ip <> nil do begin
    np := ip^.next;
    if compcp(ip^.name^, s) then begin
      if lp = nil then ipjpend := np else lp^.next := np
    end else lp := ip;
    ip := np
  end
end;

{ the pending targets of the routines at level l }
function ipjcount(l: integer): integer;
var ip: ipjptr; n: integer;
begin
  n := 0; ip := ipjpend;
  while ip <> nil do begin if ip^.lvl = l then n := n+1; ip := ip^.next end;
  ipjcount := n
end;

{ Structured function results. pcom places a set or structure result at
  positive frame offsets past the overflow parameters, as if the caller had
  pushed it above the return address, which this generator did. The caller
  now allocates the area where it likes (on its stack here, in a frame slot
  of the LLVM target), and leaves its address at sfoslot of the frame the
  static link names; the callee's prologue copies it to resslot and
  addresses the result through it. A routine's own level reads resslot of
  its frame, a nested routine that of the display entry. Every routine
  above level 1 copies the slot, since the deck does not say which
  functions return a structure; what a routine without one copies is
  never read. The windows flavor keeps the stack placement. }

{ the block at a given level in the current chain }
function blkatlvl(p: integer): pblock;
var bp, fp: pblock;
begin
  fp := nil; bp := blkstk;
  while bp <> nil do begin
    if bp^.lvl = p then fp := bp;
    bp := bp^.next
  end;
  blkatlvl := fp
end;

{ the overflow parameter bytes of a block: its parameters past the six
  integer and six real register slots, counted in declaration order (the
  block's list was built by prepending). Reals are one real slot, fat
  pointers (procedure parameters, containers) two integer slots, anything
  else one. }
function blkovf(bp: pblock): integer;
var sp: psymbol; n, k, ipc, fpc, ovf: integer; c: char;
    tab: array [1..maxpar] of psymbol;
begin
  ovf := 0; ipc := 0; fpc := 0; n := 0;
  if bp <> nil then begin
    sp := bp^.symbols;
    while sp <> nil do begin
      if sp^.styp = stparam then begin
        if n >= maxpar then error('Too many parameters');
        n := n+1; tab[n] := sp
      end;
      sp := sp^.next
    end;
    for k := n downto 1 do begin
      c := ' ';
      if tab[k]^.digest <> nil then
        if max(tab[k]^.digest^) > 0 then c := tab[k]^.digest^[1];
      if (c = 'n') or (c = 'h') or (c = 'g') then begin
        fpc := fpc+1; if fpc > 6 then ovf := ovf+8
      end
      else if (c = 'q') or (c = 'v') then begin
        ipc := ipc+2; if ipc > 6 then ovf := ovf+16
      end else begin ipc := ipc+1; if ipc > 6 then ovf := ovf+8 end
    end
  end;
  blkovf := ovf
end;

{ is frame offset q of level p in the result frame }
function inres(p, q: integer): boolean;
begin
  inres := (not windows) and (q >= ovfbase+blkovf(blkatlvl(p)))
end;


override procedure abort;

begin

  goto 99

end;

{ Find parameter register for argument slot n by the active calling
  convention. The SYS V convention has 6 integer argument registers, the
  Windows convention 4. Callers place system routine arguments via this
  mapping so that the same site serves both conventions; arguments past
  the register slots are handled explicitly at each site. }
function argr(n: integer): reg;
var r: reg;
begin
  r := rgnull;
  if windows then case n of
    1: r := rgrcx; 2: r := rgrdx; 3: r := rgr8; 4: r := rgr9;
    5: r := rgnull; 6: r := rgnull
  end else case n of
    1: r := rgrdi; 2: r := rgrsi; 3: r := rgrdx;
    4: r := rgrcx; 5: r := rgr8;  6: r := rgr9
  end;
  if r = rgnull then error('System error: argument slot');
  argr := r
end;

{ Write call to a system (psystem) routine. The Windows convention requires
  the caller to allocate 32 bytes of shadow space immediately below the
  return address on every call, and to remove it afterwards. The shadow
  space is a multiple of 16 bytes, so stack alignment is unchanged. }
procedure wrtcps(view si: string);
var aln: boolean;
begin
  { A call reaching the C callee 8 bytes off 16 byte alignment faults in code
    using aligned SSE stores. These calls take no stack arguments, so the pad
    can go right above the call. }
  aln := stkadr mod 16 <> 0;
  if aln then wrtins(' subq $0,%rsp # align for system call', adrsize);
  if windows then
    wrtins(' subq $0,%rsp # allocate shadow space', shadowsize);
  wrtins(si);
  if windows then
    wrtins(' addq $0,%rsp # remove shadow space', shadowsize);
  if aln then wrtins(' addq $0,%rsp # remove alignment', adrsize)
end;

{ Undefined checking, the chkundef option (doc/undefined.md). The runtime
  keeps a bit for each location that says if it is defined, and the code
  here tells it of each store, and asks it of each load, as the interpreters
  do. The option needs the checking runtime, psystem_chk, which pc links
  for it.

  The calls are made in the middle of an expression, with any register in
  use. They go to entry stubs that take their parameters on the stack, remove
  them, and keep every register and the flags (psystem_def.asm), so that a
  call can be placed anywhere. A call is in three parts: defbeg saves rax,
  the caller loads the address of the location to rax with a leaq, and
  defend passes that and the length and makes the call. The kinds of call
  are: c, check defined, s, set defined, and u, set undefined.

  Not implemented for the windows flavor. }
function defchk: boolean;
begin
  defchk := dochkdef and not windows
end;

procedure defbeg;
begin
  wrtins(' pushq %rax # undefined check: save register')
end;

procedure defend(k: char; l: integer);
begin
  wrtins(' xchgq %rax,(%rsp) # pass address and restore register');
  wrtins(' pushq $0 # pass length', l);
  if k = 'c' then begin
    wrtins(' pushq %rax # save register');
    wrtins(' leaq modnam(%rip),%rax # index module name');
    wrtins(' xchgq %rax,(%rsp) # pass that and restore register');
    wrtins(' pushq $0 # pass line number', sline);
    wrtins(' call psystem_chkdefs # check defined')
  end else if k = 's' then wrtins(' call psystem_setdefs # set defined')
  else wrtins(' call psystem_clrdefs # set undefined')
end;

{ call for a location in a frame, at offset q of level p from the frame
  base in r }
procedure deflcl(k: char; l: integer; q, p: integer; r: reg);
begin
  if defchk then begin
    defbeg; wrtins(' leaq @l(%1),%rax # index location', q, p, r); defend(k, l)
  end
end;

{ call for a global location, at offset q or at symbol sp }
procedure defgbl(k: char; l: integer; q: integer; sp: pstring);
begin
  if defchk then begin
    defbeg;
    if sp <> nil then wrtins(' leaq @s(%rip),%rax # index location', sp^)
    else wrtins(' leaq @g(%rip),%rax # index location', q);
    defend(k, l)
  end
end;

{ call for a location at offset q from the address in r }
procedure defadr(k: char; l: integer; q: integer; r: reg);
begin
  if defchk then begin
    defbeg; wrtins(' leaq ^0(%1),%rax # index location', q, r); defend(k, l)
  end
end;

{ set defined a run of locations at the address in ra, of the length in rl }
procedure defrun(ra, rl: reg);
begin
  if defchk then begin
    wrtins(' pushq %1 # undefined check: pass address', ra);
    wrtins(' pushq %1 # pass length', rl);
    wrtins(' call psystem_setdefs # set defined')
  end
end;

{ copy the defined state for a block copy from rsi to rdi of length l, or of
  the length in rcx if l is 0 }
procedure defcpy(l: integer);
begin
  if defchk then begin
    wrtins(' pushq %rdi # undefined check: pass destination');
    wrtins(' pushq %rsi # pass source');
    if l <> 0 then wrtins(' pushq $0 # pass length', l)
    else wrtins(' pushq %rcx # pass length');
    wrtins(' call psystem_cpydefs # copy defined state')
  end
end;

{ Write the marker symbol of a module for undefined checking, from the name
  of a routine in it. A module compiled for undefined checking defines the
  symbol, so that a call into a module can tell if it keeps the defined
  state. The symbol ends in a character no name can hold. }
procedure wrtdefmrk(sp: pstring);
var i: integer; done: boolean;
begin
  i := 1; done := false;
  while not done do begin
    if i > max(sp^) then done := true
    else if (sp^[i] = '.') or (sp^[i] = ' ') then done := true
    else begin write(prr, sp^[i]); i := i+1 end
  end;
  write(prr, '.chkundef$')
end;

{ After a call out of the module: if the module called does not keep the
  defined state, a C routine or a module not compiled for undefined checking,
  then what it stored is not marked, and all is taken as defined. }
procedure defext(sp: pstring);
var i: integer; own: boolean;
begin
  { a routine of this module is checked }
  own := true; i := 1;
  while own and (i <= max(modnam^)) do begin
    if i > max(sp^) then own := false
    else if sp^[i] <> modnam^[i] then own := false;
    i := i+1
  end;
  if own then
    if max(sp^) > max(modnam^) then own := sp^[max(modnam^)+1] = '.'
    else own := false;
  if defchk and not own then begin
    write(prr, '        .weak   '); wrtdefmrk(sp); writeln(prr);
    write(prr, '        pushq   '); wrtdefmrk(sp);
    writeln(prr, '@GOTPCREL(%rip) # undefined check: pass marker of module called');
    wrtins(' call psystem_extdefs # set all defined if it is not checked')
  end
end;

{ Write return epilogue: restore the protected registers, undo the frame
  and remove the frame data. The Windows convention adds rsi and rdi to
  the callee saved register set. The .cfi directives are DWARF/ELF
  specific and are not accepted by the COFF assembler on Windows. }
procedure wrtrestore;
begin
  if windows then begin
    wrtins(' popq %rdi # undo alignment push');
    wrtins(' popq %rdi # restore protected registers');
    wrtins(' popq %rsi');
    wrtins(' popq %r15');
    wrtins(' popq %r14');
    wrtins(' popq %r13');
    wrtins(' popq %r12');
    wrtins(' popq %rbx')
  end else begin
    wrtins(' popq %r15 # undo alignment push');
    wrtins(' popq %r15 # restore protected registers');
    wrtins(' popq %r14');
    wrtins(' popq %r13');
    wrtins(' popq %r12');
    wrtins(' popq %rbx')
  end;
  wrtins(' leave # undo frame');
  if not windows then begin
    writeln(prr, '        .cfi_restore rbp');
    writeln(prr, '        .cfi_def_cfa rsp, 32')
  end;
  wrtins(' addq $0,%rsp # remove frame data', marksize);
  if not windows then writeln(prr, '        .cfi_def_cfa rsp, 8')
end;

{ define a label in the output. A code label outside a routine body starts
  an initializer code strip. }
override procedure deflabel(x: labelrg; pc: boolean);
begin
  write(prr, labeltab[x].ref^);
  if pc then writeln(prr, ':')
  else writeln(prr, ' = ', labeltab[x].val:1);
  if pc and not inbody then strip := true;
  if pc then claimipj(labeltab[x].ref^)
end;

override procedure preamble;
begin
  { see how much of this is really required }
  { the .type and .cfi directives are ELF/DWARF specific and are not
    accepted by the COFF assembler on Windows }
  write(prr, '        .globl  '); write(prr, modnam^); writeln(prr);
  if not windows then begin
    write(prr, '        .type   '); write(prr, modnam^); writeln(prr, ', @function')
  end;
  writeln(prr, modnam^, ':');
  if not windows then writeln(prr, '        .cfi_startproc');
  writeln(prr, '# Align stack');
  writeln(prr, '        pushq   %rax');
  if not windows then writeln(prr, '        .cfi_adjust_cfa_offset 8');
  writeln(prr, '# Set up default files');
  writeln(prr, '        movb    $inputfn,globals_start+inputoff(%rip)');
  writeln(prr, '        movb    $outputfn,globals_start+outputoff(%rip)');
  writeln(prr, '        movb    $prdfn,globals_start+prdoff(%rip)');
  writeln(prr, '        movb    $prrfn,globals_start+prroff(%rip)');
  writeln(prr, '        movb    $errorfn,globals_start+erroroff(%rip)');
  writeln(prr, '        movb    $listfn,globals_start+listoff(%rip)');
  writeln(prr, '        movb    $commandfn,globals_start+commandoff(%rip)');
  if iso7185 then begin
    { the ISO 7185 mode checks in psystem (field widths) follow the program's
      compile mode, which reaches psystem only through this store }
    writeln(prr, '# Set ISO 7185 mode');
    writeln(prr, '        movq    $1,psystem_iso7185(%rip)')
  end;
  writeln(prr, '# Call startup code');
  writeln(prr, '        call    1f');
  writeln(prr, '        popq    %rax');
  if not windows then writeln(prr, '        .cfi_adjust_cfa_offset -8');
  writeln(prr, '        sub     %rax,%rax');
  writeln(prr, '        ret');
  if not windows then writeln(prr, '        .cfi_endproc');
  writeln(prr, '1:');
end;

override procedure postamble;
begin
end;

{ The end of the module's code, after the end labels that the initializer
  strip calls to reach the modules after this one. On linux the modules are
  chained through the psystem_llvm_mods section (psystem_mods.c): the end
  label calls the next entry through psystem_llvm_nextmod and returns, so
  the initializer strip resumes with its finalizer when the modules after
  it have run. The stack is aligned for the C call from whatever the strip
  left, since a strip is entered by call. On windows the chain is still the
  fall through: the jump lands at the end of this object's text, which is
  the next object's entry. }
override procedure jmpfwd;
begin
  if windows then writeln(prr, '        jmp     1f')
  else begin
    writeln(prr, '        pushq   %rbx');
    writeln(prr, '        movq    %rsp,%rbx');
    writeln(prr, '        andq    $0xfffffffffffffff0,%rsp');
    writeln(prr, '        call    psystem_llvm_nextmod');
    writeln(prr, '        movq    %rbx,%rsp');
    writeln(prr, '        popq    %rbx');
    writeln(prr, '        ret')
  end
end;

{ the globals section, and on linux the module's entry in the initialization
  chain: the linker concatenates the psystem_llvm_mods entries in link order }
override procedure emitgbl;
begin
   writeln(prr, '        .bss');
   writeln(prr, '#');
   writeln(prr, '# Globals section');
   writeln(prr, '#');
   writeln(prr, 'globals_start:');
   writeln(prr, '        .zero ', gblsiz:1);
   if defchk then begin
     { mark the module as keeping the defined state }
     write(prr, '        .globl  '); wrtdefmrk(modnam); writeln(prr);
     write(prr, '        '); wrtdefmrk(modnam); writeln(prr, ' = 1')
   end;
   if not windows then begin
     writeln(prr, '#');
     writeln(prr, '# Module initialization chain entry');
     writeln(prr, '#');
     writeln(prr, '        .section psystem_llvm_mods,"aw",@progbits');
     writeln(prr, '        .align  8');
     writeln(prr, '        .globl  psystem_llvm_mod.', modnam^);
     writeln(prr, 'psystem_llvm_mod.', modnam^, ':');
     writeln(prr, '        .quad   ', modnam^);
     writeln(prr, '        .text')
   end
end;

{ AMD64 DWARF register number for frame base (rbp = 6) }
override function dwarf_fbreg: integer;
begin dwarf_fbreg := 6 end;

{ AMD64 address size (64-bit = 8 bytes) }
override function dwarf_addr_size: integer;
begin dwarf_addr_size := 8 end;

override procedure assemble; (*translate symbolic code into machine code and store*)

  var name :alfa; r :real; s :settype;
      nrw: boolean; { round the result to sreal }
      i,s1,lb,ub,l,v:integer; c,dc: char;
      str: strbuf; { buffer for string constants }
      cstp: cstptr;
      ep, ep2, ep3, ep4, ep5: expptr;
      r1: reg; sp, sp2: pstring; def, def2: boolean; val, val2: integer;
      blk: pblock; { block reference }
      ipjn, ipjt, ipjs: integer; ip: ipjptr; { non-local goto table }
      roff: integer; { result frame offset }

  { the base of a result frame access to (p, q) into register r: the pointer
    kept at resslot of the frame of level p; returns the offset into the
    result frame }
  procedure resbase(p, q: integer; r: reg; var off: integer);
  begin
    if p <> blkstk^.lvl then
      wrtins(' movq ^0(%rbp),%1 # get display pointer', -p*ptrsize, r)
    else
      wrtins(' movq %rbp,%1 # frame base', r);
    wrtins(' movq ^0(%1),%1 # result frame pointer', resslot, r);
    off := q-ovfbase-blkovf(blkatlvl(p))
  end;

  procedure getreg(var r: reg; var rf: regset);
  var i: 1..maxintreg;
  begin
    i := 1;
    if windows then begin
      r := intassordw[i];
      while not (r in rf) and (i < maxintreg) do
        begin i := i+1; r := intassordw[i] end
    end else begin
      r := intassord[i];
      while not (r in rf) and (i < maxintreg) do
        begin i := i+1; r := intassord[i] end
    end;
    if not (r in rf) then error('Out of registers');
    rf := rf-[r];
  end;

  procedure getfreg(var r: reg; var rf: regset);
  var i: 1..maxfltreg;
  begin
    i := 1;
    if windows then begin
      { Windows x64: xmm6-xmm15 are callee saved, only assign xmm0-xmm5 }
      r := fltassordw[i];
      while not (r in rf) and (i < maxfltregw) do
        begin i := i+1; r := fltassordw[i] end
    end else begin
      r := fltassord[i];
      while not (r in rf) and (i < maxfltreg) do
        begin i := i+1; r := fltassord[i] end
    end;
    if not (r in rf) then error('Out of registers');
    rf := rf-[r];
  end;

  function isfltres(ep: expptr): boolean;
  var isf: boolean;
  begin
    isf := false; 
    if instab[ep^.op].insf then isf := true
    else if (ep^.op in [247{cif}, 246{cuf}, 249{cvf}]) and 
            (ep^.rc = 1) then isf := true
    else if ep^.op = 15{csp} then
      if ep^.q in [19{atn},15{cos},16{exp},17{log},14{sin},18{sqt},
                   lngspfll,lngspflk] then 
        isf := true;
    isfltres := isf
  end;

  procedure assreg(ep: expptr; rf: regset; r1, r2: reg);
  var rfs: regset;

  procedure resreg(r: reg);
  begin
    if r <> rgnull then begin
      if not (r in rf) and (r <> r1) and (r <> r2) then ep^.rs := ep^.rs+[r];
      rf := rf-[r]
    end
  end;

  procedure dstreg(r: reg);
  begin
    if r <> rgnull then begin
      if not (r in rfs) and (r <> r1) and (r <> r2) then ep^.rs := ep^.rs+[r];
      rfs := rfs-[r]
    end
  end;

  { assign registers to parameters in call, Windows x64 convention.
    A single positional slot counter is used: the first 4 parameter slots
    are in registers regardless of type, integers/pointers in parregw and
    floats in the matching parregfw register. Parameters past the register
    slots get scratch registers and are pushed to the stack by the caller. }
  procedure assparw(ep: expptr);
  var pp: expptr; pc: integer; r1, r2: reg; fr: reg;
  begin
    pp := ep^.pl; pc := 1;
    while pp <> nil do begin
      if isfltres(pp) then begin { floating result }
        if pc <= maxfltparregw then begin
          resreg(parregfw[pc]); assreg(pp, rf, parregfw[pc], rgnull)
        end else begin
          getfreg(fr, rf); assreg(pp, rf, rgnull, rgnull)
        end;
        pc := pc+1
      end else if instab[pp^.op].insr = 2 then begin { double register }
        if pc <= maxintparregw-1 then begin
          resreg(parregw[pc]); resreg(parregw[pc+1]);
          assreg(pp, rf, parregw[pc], parregw[pc+1])
        end else begin
          getreg(r1, rf); getreg(r2, rf); assreg(pp, rf, r1, r2)
        end;
        pc := pc+2
      end else begin { single register }
        if pc <= maxintparregw then begin
          resreg(parregw[pc]); assreg(pp, rf, parregw[pc], rgnull)
        end else begin
          getreg(r1, rf); assreg(pp, rf, r1, rgnull)
        end;
        pc := pc+1
      end;
      pp := pp^.next
    end
  end;

  { assign registers to parameters in call }
  procedure asspar(ep: expptr; mi: integer);
  var pp: expptr; pc: integer; fpc: integer; r1, r2: reg; fr: reg;
  begin
    refer(mi);
    if windows then assparw(ep)
    else begin
    pp := ep^.pl; pc := 1; fpc := 1;
    while pp <> nil do begin
      if isfltres(pp) then begin { floating result }
        if fpc <= maxfltparreg then begin
          resreg(parregf[fpc]); assreg(pp, rf, parregf[fpc], rgnull)
        end else begin
          getfreg(fr, rf); assreg(pp, rf, rgnull, rgnull)
        end;
        fpc := fpc+1
      end else if instab[pp^.op].insr = 2 then begin { double register }
        if pc <= maxintparreg-1 then begin
          resreg(parreg[pc]); resreg(parreg[pc+1]);
          assreg(pp, rf, parreg[pc], parreg[pc+1])
        end else begin
          getreg(r1, rf); getreg(r2, rf); assreg(pp, rf, r1, r2)
        end;
        pc := pc+2
      end else begin { single register }
        if pc <= maxintparreg then begin
          resreg(parreg[pc]); assreg(pp, rf, parreg[pc], rgnull)
        end else begin
          getreg(r1, rf); assreg(pp, rf, r1, rgnull)
        end;
        pc := pc+1
      end;
      pp := pp^.next
    end
    end
  end;

  procedure asscall;
  begin
    if windows then begin
      { Windows x64: rsi/rdi and xmm6-xmm15 are callee saved }
      dstreg(rgrax); dstreg(rgrcx); dstreg(rgrdx); dstreg(rgr8);
      dstreg(rgr9); dstreg(rgr10); dstreg(rgr11); dstreg(rgxmm0);
      dstreg(rgxmm1); dstreg(rgxmm2); dstreg(rgxmm3); dstreg(rgxmm4);
      dstreg(rgxmm5)
    end else begin
      { calling convention says can trash these }
      dstreg(rgrax); dstreg(rgrcx); dstreg(rgrdx); dstreg(rgrsi);
      dstreg(rgrdi); dstreg(rgr8); dstreg(rgr9); dstreg(rgr10);
      dstreg(rgr11); dstreg(rgxmm0); dstreg(rgxmm1); dstreg(rgxmm2);
      dstreg(rgxmm3); dstreg(rgxmm4); dstreg(rgxmm5); dstreg(rgxmm6);
      dstreg(rgxmm7); dstreg(rgxmm8); dstreg(rgxmm9); dstreg(rgxmm10);
      dstreg(rgxmm11); dstreg(rgxmm12); dstreg(rgxmm13); dstreg(rgxmm14);
      dstreg(rgxmm15)
    end
  end;

  begin { assreg }
    write(prr, '# assigning:  '); dmpety(prr, ep, r1, r2); 
    write(prr, ' ~rf: '); wrtregs(prr, rf, false); writeln(prr);
    rfs := rf;
    if ep^.al <> nil then assreg(ep^.al, rf, rgnull, rgnull);
    case ep^.op of

      {lodi,lodx,loda,lodb,lodc,lda}
      0,193,105,108,109,4: begin ep^.r1 := r1;
        if ep^.r1 = rgnull then getreg(ep^.r1, rf) 
      end;

      {lodr,lodrs}
      106,299: begin ep^.r1 := r1;
        if ep^.r1 = rgnull then getfreg(ep^.r1, rf);
        if (ep^.p <> blkstk^.lvl) or inres(ep^.p, ep^.q) then getreg(ep^.t1, rf)
      end;

      {lods}
      107: begin
        ep^.r1 := r1; if ep^.r1 = rgnull then getreg(ep^.r1, rf)
      end;

      {adr,sbr}
      29, 31: begin ep^.r1 := r1;
        if ep^.r1 = rgnull then getfreg(ep^.r1, rf) else resreg(ep^.r1);
        assreg(ep^.l, rf, ep^.r1, r2); assreg(ep^.r, rf, rgnull, rgnull) 
      end;

      {equr,neqr,geqr,grtr,leqr,lesr}
      138,144,150,156,162,168: begin ep^.r1 := r1;
        if ep^.r1 = rgnull then getreg(ep^.r1, rf);
        assreg(ep^.l, rf, rgnull, rgnull); resreg(ep^.l^.r1);
        assreg(ep^.r, rf, rgnull, rgnull)
      end;

      {grts,less}
      158,170: ; { are invalid }

      {equs,neqs,geqs,leqs}
      140,146,152,164: begin
        asscall;
        assreg(ep^.l, rf, argr(1), rgnull);
        assreg(ep^.r, rf, argr(2), rgnull);
        if (r1 = rgnull) and (rgrax in rf) then ep^.r1 := rgrax
        else ep^.r1 := r1;
        if ep^.r1 = rgnull then getreg(ep^.r1, rf)
      end;

      {adi,sbi,equ,neq,geq,grt,leq,les,adu,sbu,grtu,gequ,lesu,lequ}
      28, 30, 17, 137, 139, 141, 18, 143, 145, 
      147, 19, 149, 151, 153, 20, 155, 157, 159, 21, 
      161, 163, 165, 167, 169, 171,
      256, 257, 264, 265, 266, 267,
      309{adsi}, 310{sbsi}, 312{adsu}, 313{sbsu}: begin ep^.r1 := r1;
        if ep^.r1 = rgnull then getreg(ep^.r1, rf) else resreg(ep^.r1);
        assreg(ep^.l, rf, ep^.r1, r2); assreg(ep^.r, rf, rgnull, rgnull) 
      end;

      120{lip}: begin ep^.r1 := r1;
        if ep^.r1 = rgnull then getreg(ep^.r1, rf);
        ep^.r2 := r2; if ep^.r2 = rgnull then getreg(ep^.r2, rf);
        getreg(ep^.t1, rf) 
      end; 

      {equm,neqm,geqm,grtm,leqm,lesm}
      142, 148, 154, 160, 166, 172: begin
        asscall;
        ep^.r1 := r1;
        if ep^.r1 = rgnull then getreg(ep^.r1, rf);
        assreg(ep^.l, rf, argr(1), rgnull);
        assreg(ep^.r, rf, argr(2), rgnull)
      end;

      5{lao},234{lto}: begin ep^.r1 := r1;
        if ep^.r1 = rgnull then getreg(ep^.r1, rf) end;

      16{ixa}: begin 
        dstreg(rgrax); dstreg(rgrdx); resreg(rgrax);
        ep^.r1 := r1;
        if ep^.r1 = rgnull then getreg(ep^.r1, rf) else resreg(ep^.r1);
        ep^.t1 := ep^.r1;
        if (ep^.r1 = rgrax) or (ep^.r1 = rgrdx) then getreg(ep^.t1, rf);
        assreg(ep^.l, rf, ep^.r1, rgnull); assreg(ep^.r, rf, rgnull, rgnull)
      end;

      118{swp}: ; { done at top level }

      {ldoi,ldoa,ldob,ldoc,ldox,ltci,ltcb,ltcc,ltcx}
      1,65,68,69,194,228,231,232,233:begin ep^.r1 := r1;
        if ep^.r1 = rgnull then getreg(ep^.r1, rf)
      end;

      {ldor,ltcr,ldors,ltcrs}
      66,229,300,301:begin ep^.r1 := r1;
        if ep^.r1 = rgnull then getfreg(ep^.r1, rf) 
      end;

      {ldos,ltcs}
      67,230: begin
        ep^.r1 := r1; if ep^.r1 = rgnull then getreg(ep^.r1, rf)
      end;

      {ind,inda,indb,indc,indx}
      9, 85,88,89,198: begin ep^.r1 := r1;
        if ep^.r1 = rgnull then getreg(ep^.r1, rf); 
        assreg(ep^.l, rf, ep^.r1, rgnull) 
      end;

      {indr,indrs}
      86,302: begin ep^.r1 := r1;
        if ep^.r1 = rgnull then getfreg(ep^.r1, rf); getreg(ep^.t1, rf);
        assreg(ep^.l, rf, ep^.t1, rgnull) 
      end;

      {inds}
      87: begin
        ep^.r1 := r1;
        if ep^.r1 = rgnull then getreg(ep^.r1, rf);
        assreg(ep^.l, rf, ep^.r1, rgnull)
      end;

      {inc,dec}
      10, 90, 93, 94, 57, 103, 104, 201, 202: begin 
        ep^.r1 := r1;
        if ep^.r1 = rgnull then getreg(ep^.r1, rf);
        assreg(ep^.l, rf, ep^.r1, rgnull)
      end;

      {mdc}
      254: begin 
        ep^.r1 := r1; ep^.r2 := r2;
        if ep^.r1 = rgnull then getreg(ep^.r1, rf) else resreg(ep^.r1);
        if ep^.r2 = rgnull then getreg(ep^.r2, rf) else resreg(ep^.r2);
        assreg(ep^.l, rf, ep^.r1, rgnull)
      end;

      {suv}
      91: ;

      {s2c}
      173: begin
        asscall;
        ep^.r1 := rgrax;
        resreg(ep^.r1);
        assreg(ep^.l, rf, argr(1), rgnull)
      end;

      {ckvi,ckvb,ckvc,ckvx}
      175, 179, 180, 203: ;

      {cvbi,cvbx,cvbb,cvbc}
      100, 115, 116, 121: begin
        asscall;
        if windows then begin
          { 6 C arguments: 4 in registers, the tag address and old tag are
            stacked. The new tag is argument 4, the address gets a scratch
            register outside the argument registers and is pushed at the
            call site. }
          assreg(ep^.l, rf-[rgrcx,rgrdx,rgr8,rgr9], rgnull, rgnull);
          assreg(ep^.r, rf, rgr9, rgnull)
        end else begin
          assreg(ep^.l, rf, rgr9, rgnull); assreg(ep^.r, rf, rgrcx, rgnull)
        end;
        ep^.r1 := r1; if ep^.r1 = rgnull then ep^.r1 := rgrax
      end;

      {ivti,ivtx,ivtb,ivtc}
      192,101,102,111: begin
        asscall;
        if windows then begin
          assreg(ep^.l, rf-[rgrcx,rgrdx,rgr8,rgr9], rgnull, rgnull);
          assreg(ep^.r, rf, rgr9, rgnull)
        end else begin
          assreg(ep^.l, rf, rgr9, rgnull); assreg(ep^.r, rf, rgrcx, rgnull)
        end;
        ep^.r1 := r1; if ep^.r1 = rgnull then ep^.r1 := rgrax
      end;

      {cta}
      191: begin
        asscall;
        if windows then begin
          { 5 C arguments: the tag address (argument 5) gets a scratch
            register outside the argument registers and is pushed at the
            call site }
          assreg(ep^.l, rf-[rgrcx,rgrdx,rgr8,rgr9], rgnull, rgnull);
          assreg(ep^.r, rf, rgr9, rgnull)
        end else begin
          assreg(ep^.l, rf, rgr8, rgnull); assreg(ep^.r, rf, rgrcx, rgnull)
        end
      end;

      {cps}
      176: begin 
        assreg(ep^.l, rf, rgnull, rgnull); 
        resreg(ep^.l^.r1); resreg(ep^.l^.r2);
        assreg(ep^.r, rf, rgnull, rgnull);
      end;

      {cpc}
      177: begin
        asscall;
        assreg(ep^.l, rf, rgnull, argr(2)); assreg(ep^.r, rf, rgnull, argr(3));
      end;

      {lpa}
      114: begin ep^.r1 := r1; ep^.r2 := r2;
        if ep^.r1 = rgnull then getreg(ep^.r1, rf) else resreg(ep^.r1); 
        if ep^.r2 = rgnull then getreg(ep^.r2, rf)
      end;

      {ldci,ldcc,ldcb}
      123,127,126: begin ep^.r1 := r1; 
        if ep^.r1 = rgnull then getreg(ep^.r1, rf) 
      end;

      {ldcn}
      125: begin ep^.r1 := r1;
        if ep^.r1 = rgnull then getreg(ep^.r1, rf) end;

      {ldcr}
      124: begin ep^.r1 := r1; 
        if ep^.r1 = rgnull then getfreg(ep^.r1, rf) end;

      {ldcs}
      7: begin
        ep^.r1 := r1;
        if ep^.r1 = rgnull then getreg(ep^.r1, rf)
      end;

      {chki,chkb,chkc,chkx,chku}
      26, 98, 99, 199, 261: begin 
        ep^.r1 := r1;
        if ep^.r1 = rgnull then getreg(ep^.r1, rf) else resreg(ep^.r1); 
        getreg(ep^.t1, rf);
        assreg(ep^.l, rf, ep^.r1, rgnull)
      end;

      {chka}
      95: begin 
        ep^.r1 := r1;
        if ep^.r1 = rgnull then getreg(ep^.r1, rf) else resreg(ep^.r1); 
        assreg(ep^.l, rf, ep^.r1, rgnull);
        { this gets copied back because sometimes chka is applied to fat 
          pointer }
        ep^.r2 := ep^.l^.r2
      end;

      {chks}
      97: begin
        asscall;
        assreg(ep^.l, rf, rgnull, rgnull);
        ep^.r1 := r1;
        if ep^.r1 = rgnull then getreg(ep^.r1, rf)
      end;

      {ckla}
      190: begin 
        dstreg(rgrax);
        ep^.r1 := r1; 
        if ep^.r1 = rgnull then getreg(ep^.r1, rf);
        assreg(ep^.l, rf, ep^.r1, rgnull)
      end;

      56 {lca}: begin ep^.r1 := r1;
        if ep^.r1 = rgnull then getreg(ep^.r1, rf) 
      end;

      {ordi,ordb,ordc,ordx}
      59, 134, 136, 200: begin ep^.r1 := r1;
        if ep^.r1 = rgnull then getreg(ep^.r1, rf);
        assreg(ep^.l, rf, ep^.r1, r2)
      end;

      {lcp}
      135: begin ep^.r1 := r1; ep^.r2 := r2;
        if ep^.r1 = rgnull then getreg(ep^.r1, rf) else resreg(ep^.r1);
        if ep^.r2 = rgnull then getreg(ep^.r2, rf);
        assreg(ep^.l, rf, ep^.r1, rgnull)
      end;

      {sgs}
      32: begin
        asscall;
        assreg(ep^.l, rf, argr(1), rgnull); resreg(argr(1));
        assreg(ep^.r, rf, rgnull, rgnull);
        ep^.r1 := r1; if ep^.r1 = rgnull then getreg(ep^.r1, rf)
      end;
 
      {flt,flo,flts,flos}
      33,34,307,308: begin ep^.r1 := r1;
        if ep^.r1 = rgnull then getfreg(ep^.r1, rf) else resreg(ep^.r1);
        assreg(ep^.l, rf, rgnull, rgnull)  
      end;

      {fltu,flou}
      262,263: begin ep^.r1 := r1;
        if ep^.r1 = rgnull then getfreg(ep^.r1, rf) else resreg(ep^.r1);
        getreg(ep^.t1, rf);
        assreg(ep^.l, rf, rgnull, rgnull)  
      end;

      {trc}
      35: begin ep^.r1 := r1;
        if ep^.r1 = rgnull then getreg(ep^.r1, rf) else resreg(ep^.r1);
        if dochkovf then begin getfreg(ep^.t1, rf); getreg(ep^.t2, rf) end;
        assreg(ep^.l, rf, rgnull, rgnull)  
      end;

      {ngi}
      36: begin ep^.r1 := r1;
        if ep^.r1 = rgnull then getreg(ep^.r1, rf);
        assreg(ep^.l, rf, ep^.r1, rgnull)  
      end;

      {ngr}
      37: begin ep^.r1 := r1;
        if ep^.r1 = rgnull then getfreg(ep^.r1, rf) else resreg(ep^.r1);
        assreg(ep^.l, rf, rgnull, rgnull)  
      end;

      {abi,sqi}
      40,38: begin ep^.r1 := r1; 
        if ep^.r1 = rgnull then getreg(ep^.r1, rf);
        assreg(ep^.l, rf, ep^.r1, r2) 
      end;

      {sqr,nrrs}
      39,306: begin ep^.r1 := r1; 
        if ep^.r1 = rgnull then getfreg(ep^.r1, rf);
        assreg(ep^.l, rf, ep^.r1, r2) 
      end;

      {abr}
      41: begin ep^.r1 := r1; 
        if ep^.r1 = rgnull then getfreg(ep^.r1, rf) else resreg(ep^.r1);
        assreg(ep^.l, rf, ep^.r1, r2);
        getreg(ep^.t1, rf); getfreg(ep^.t2, rf) 
      end;

      {noti}
      205: begin ep^.r1 := r1; 
        if ep^.r1 = rgnull then getreg(ep^.r1, rf);
        getreg(ep^.t1, rf);
        assreg(ep^.l, rf, ep^.r1, r2)
      end;

      {notb,odd,chr}
      42,50,60: begin ep^.r1 := r1; 
        if ep^.r1 = rgnull then getreg(ep^.r1, rf);
        assreg(ep^.l, rf, ep^.r1, r2) 
      end;

      {rnd}
      62: begin ep^.r1 := r1; 
        if ep^.r1 = rgnull then getreg(ep^.r1, rf) else resreg(ep^.r1);
        if dochkovf then begin getfreg(ep^.t1, rf); getreg(ep^.t2, rf) end;
        assreg(ep^.l, rf, rgnull, rgnull) 
      end;

      {and,ior,xor,andu,ioru,xoru}
      43,44,206,268,269,270: begin ep^.r1 := r1;
        if ep^.r1 = rgnull then getreg(ep^.r1, rf) else resreg(ep^.r1);
        assreg(ep^.l, rf, ep^.r1, rgnull); 
        assreg(ep^.r, rf, rgnull, rgnull);
      end;

      {dif,int,uni}
      45,46,47: begin
        asscall;
        assreg(ep^.l, rf, rgnull, rgnull); resreg(ep^.l^.r1);
        assreg(ep^.r, rf, rgnull, rgnull); resreg(ep^.r^.r1);
        assreg(ep^.x1, rf, rgnull, rgnull);
        dstreg(rgrsi); dstreg(rgrdi);
        ep^.r1 := r1;
        if ep^.r1 = rgnull then getreg(ep^.r1, rf)
      end;

      {inn}
      48: begin
        asscall;
        assreg(ep^.l, rf, argr(1), rgnull); resreg(argr(1));
        assreg(ep^.r, rf, argr(2), rgnull);
        if (r1 = rgnull) and (rgrax in rf) then ep^.r1 := rgrax else 
        ep^.r1 := r1; 
        if ep^.r1 = rgnull then getreg(ep^.r1, rf)
      end;

      {mod,mdu}
      49,260: begin 
        dstreg(rgrax); dstreg(rgrdx);
        if (r1 = rgnull) and (rgrdx in rf) then ep^.r1 := rgrdx
        else ep^.r1 := r1;
        assreg(ep^.l, rf, rgrax, rgnull); resreg(rgrax); 
        assreg(ep^.r, rf, rgnull, rgnull);
        if ep^.r1 = rgnull then getreg(ep^.r1, rf)
      end;

      {dvi,dvu,mpu,mpsu}
      53,259,258,314: begin 
        dstreg(rgrax); dstreg(rgrdx);
        if (r1 = rgnull) and (rgrax in rf) then ep^.r1 := rgrax
        else ep^.r1 := r1;
        assreg(ep^.l, rf, rgrax, rgnull); resreg(rgrax); 
        assreg(ep^.r, rf, rgnull, rgnull);
        if ep^.r1 = rgnull then getreg(ep^.r1, rf)
      end;

      {mpi}
      51: begin ep^.r1 := r1; 
        if ep^.r1 = rgnull then getreg(ep^.r1, rf) else resreg(ep^.r1);
        assreg(ep^.l, rf, ep^.r1, rgnull);
        assreg(ep^.r, rf, rgnull, rgnull)
      end;

      {mpsi}
      311: begin ep^.r1 := r1; 
        if ep^.r1 = rgnull then getreg(ep^.r1, rf) else resreg(ep^.r1);
        getreg(ep^.t1, rf); { holds the sign of the product }
        assreg(ep^.l, rf, ep^.r1, rgnull);
        assreg(ep^.r, rf, rgnull, rgnull)
      end;

      {mpr}
      52: begin ep^.r1 := r1; 
        if ep^.r1 = rgnull then getfreg(ep^.r1, rf) else resreg(ep^.r1);
        assreg(ep^.l, rf, ep^.r1, rgnull); 
        assreg(ep^.r, rf, rgnull, rgnull)
      end;

      {dvr}
      54: begin ep^.r1 := r1; 
        if ep^.r1 = rgnull then getfreg(ep^.r1, rf) else resreg(ep^.r1);
        if dodbgchk then begin getfreg(ep^.t1, rf); getreg(ep^.t2, rf) end;
        assreg(ep^.l, rf, ep^.r1, rgnull); 
        assreg(ep^.r, rf, rgnull, rgnull)
      end;

      {rgs}
      110: begin
        asscall;
        assreg(ep^.l, rf, argr(1), rgnull); resreg(argr(1));
        assreg(ep^.r, rf, argr(2), rgnull); resreg(argr(2));
        assreg(ep^.x1, rf, rgnull, rgnull);
        ep^.r1 := r1; if ep^.r1 = rgnull then getreg(ep^.r1, rf)
      end;

      { 181-186: reserved (dup retired) }
      181, 182, 183, 184, 185, 186: ;

      {cks}
      187:;

      {csp}
      15: begin
        asscall; asspar(ep, sfptab[ep^.q].sppar);
        if (ep^.q = 39{nwl}) or (ep^.q = 40{dsl}) then begin
          { the tag list pointer register (argument 4) }
          if windows then resreg(rgr9) else resreg(rgrcx)
        end;
        if sfptab[ep^.q].spfunc then begin { function }
          if isfltres(ep) then begin
            if (r1 = rgnull) and (rgxmm0 in rf) then ep^.r1 := rgxmm0
            else ep^.r1 := r1;
            if ep^.r1 = rgnull then getfreg(ep^.r1, rf);
            if ep^.r1 <> rgxmm0 then dstreg(rgxmm0)
          end else begin
            if (r1 = rgnull) and (rgrax in rf) then ep^.r1 := rgrax
            else ep^.r1 := r1;
            if ep^.r1 = rgnull then getreg(ep^.r1, rf);
            if ep^.r1 <> rgrax then dstreg(rgrax)
          end
        end
      end;

      {cuf}
      246: begin
        asscall;
        { the structure result copy at the call site uses the movs string
          registers, which are callee saved under the Windows convention
          and so not covered by asscall }
        if windows then
          if ep^.rc = 3 then begin dstreg(rgrsi); dstreg(rgrdi) end;
        if ep^.rc = 1 then begin
          if r1 = rgnull then begin
            if rgxmm0 in rf then ep^.r1 := rgxmm0 else getfreg(ep^.r1, rf)
          end else ep^.r1 := r1
        end else if ep^.rc = 2 then begin
          ep^.r1 := r1; if r1 = rgnull then getreg(ep^.r1, rf)
        end else if ep^.rc = 3 then begin
          ep^.r1 := r1; if r1 = rgnull then getreg(ep^.r1, rf);
          gettmp(ep^.r1a, setsize)
        end else begin
          if r1 = rgnull then begin
            if rgrax in rf then ep^.r1 := rgrax else getreg(ep^.r1, rf)
          end else ep^.r1 := r1
        end;
        asspar(ep, ep^.pn)
      end;

      {cup}
      12: begin
        asscall; asspar(ep, ep^.pn)
      end;

      {cip}
      113: begin
        { r10 carries the static link to the routine called: keep the
          procedure value out of it }
        asscall; resreg(rgr10); asspar(ep, ep^.pn); assreg(ep^.l, rf, rgnull, rgnull)
      end;

      {cif}
      247: begin
        asscall; resreg(rgr10);
        if windows then
          if ep^.rc = 3 then begin dstreg(rgrsi); dstreg(rgrdi) end;
        if ep^.rc = 1 then begin
          if r1 = rgnull then begin
            if rgxmm0 in rf then ep^.r1 := rgxmm0 else getfreg(ep^.r1, rf)
          end else ep^.r1 := r1
        end else if ep^.rc = 2 then begin
          ep^.r1 := r1; if r1 = rgnull then getreg(ep^.r1, rf)
        end else if ep^.rc = 3 then begin
          ep^.r1 := r1; if r1 = rgnull then getreg(ep^.r1, rf);
          gettmp(ep^.r1a, setsize)
        end else begin
          if r1 = rgnull then begin
            if rgrax in rf then ep^.r1 := rgrax else getreg(ep^.r1, rf)
          end else ep^.r1 := r1
        end;
        asspar(ep, ep^.pn); assreg(ep^.l, rf, rgnull, rgnull)
      end;

      {cuv}
      27: begin
        asscall; asspar(ep, ep^.pn)
      end;

      {cvf}
      249: begin
        asscall;
        if windows then
          if ep^.rc = 3 then begin dstreg(rgrsi); dstreg(rgrdi) end;
        if ep^.rc = 1 then begin
          if r1 = rgnull then begin
            if rgxmm0 in rf then ep^.r1 := rgxmm0 else getfreg(ep^.r1, rf)
          end else ep^.r1 := r1
        end else if ep^.rc = 2 then begin
          ep^.r1 := r1; if r1 = rgnull then getreg(ep^.r1, rf)
        end else if ep^.rc = 3 then begin
          ep^.r1 := r1; if r1 = rgnull then getreg(ep^.r1, rf);
          gettmp(ep^.r1a, setsize)
        end else begin
          if r1 = rgnull then begin
            if rgrax in rf then ep^.r1 := rgrax else getreg(ep^.r1, rf)
          end else ep^.r1 := r1
        end;
        asspar(ep, ep^.pn)
      end;

      {cke}
      188: begin
        getreg(ep^.r1, rf); getreg(ep^.r2, rf); 
        getreg(ep^.t1, rf); assreg(ep^.l, rf, ep^.r1, rgnull)
      end;

      {wbs}
      243: begin 
        asscall;
        ep^.r1 := r1; 
        if ep^.r1 = rgnull then getreg(ep^.r1, rf) else resreg(ep^.r1);
        assreg(ep^.l, rf, ep^.r1, rgnull)
      end;

      {cxs}
      211: begin
        dstreg(rgrax); dstreg(rgrdx); resreg(rgrax); resreg(rgrdx);
        ep^.r1 := r1;
        if ep^.r1 = rgnull then ep^.r1 := rgrax;
        resreg(ep^.r1);
        assreg(ep^.l, rf, ep^.r1, rgnull); resreg(ep^.l^.r2);
        assreg(ep^.r, rf, rgnull, rgnull)
      end;

      {cxc}
      212: begin
        dstreg(rgrax); dstreg(rgrdx); resreg(rgrax); resreg(rgrdx);
        ep^.r1 := r1; ep^.r2 := r2;
        if ep^.r1 = rgnull then ep^.r1 := rgrax;
        resreg(ep^.r1);
        { a scratch to hold the base across the template multiply chain, which
          clobbers rax and rdx, when the base itself lands in one of them }
        getreg(ep^.t2, rf);
        if ep^.r2 = rgnull then getreg(ep^.r2, rf) else resreg(ep^.r2); 
        getreg(ep^.t1, rf);
        assreg(ep^.l, rf, ep^.r1, ep^.r2);
        assreg(ep^.r, rf, rgnull, rgnull)
      end;

      {lft} 
      213: begin
        ep^.r1 := r1; ep^.r2 := r2;
        if ep^.r1 = rgnull then getreg(ep^.r1, rf) else resreg(ep^.r1);
        if ep^.r2 = rgnull then getreg(ep^.r2, rf) else resreg(ep^.r2);
        assreg(ep^.l, rf, ep^.r1, rgnull)
      end;

      {max} 
      214: begin
        ep^.r1 := r1;
        if ep^.r1 = rgnull then getreg(ep^.r1, rf) else resreg(ep^.r1);
        if ep^.q <> 1 then getreg(ep^.t1, rf);
        { left is complex pointer, right is lvl, result is left }
        assreg(ep^.l, rf, rgnull, ep^.r1);
        assreg(ep^.r, rf, rgnull, rgnull)
      end;

      {equv,neqv,lesv,grtv,leqv,geqv}
      215,216,217,218,219,220: begin
        asscall;
        ep^.r1 := r1;
        if ep^.r1 = rgnull then getreg(ep^.r1, rf);
        assreg(ep^.l, rf, argr(1), argr(3));
        assreg(ep^.r, rf, argr(2), rgnull)
      end;

      {spc} 
      222: begin
        ep^.r1 := r1; ep^.r2 := r2;
        if ep^.r1 = rgnull then getreg(ep^.r1, rf) else resreg(ep^.r1);
        if ep^.r2 = rgnull then getreg(ep^.r2, rf) else resreg(ep^.r2);
        assreg(ep^.l, rf, ep^.r1, ep^.r2)
      end;

      {ccs} 
      223: begin
        dstreg(rgrsi); dstreg(rgrdi); dstreg(rgrcx); dstreg(rgrax); dstreg(rgrdx);
        resreg(rgrsi); resreg(rgrdi); resreg(rgrcx); resreg(rgrax); resreg(rgrdx);
        ep^.r1 := r1; ep^.r2 := r2;
        if ep^.r1 = rgnull then getreg(ep^.r1, rf) else resreg(ep^.r1);
        if ep^.r2 = rgnull then getreg(ep^.r2, rf) else resreg(ep^.r2);
        assreg(ep^.l, rf, ep^.r1, ep^.r2);
        getreg(ep^.t1, rf); getreg(ep^.t2, rf); getreg(ep^.t3, rf)
      end;

      {ldp} 
      225: begin
        ep^.r1 := r1; ep^.r2 := r2;
        if ep^.r1 = rgnull then getreg(ep^.r1, rf) else resreg(ep^.r1);
        if ep^.r2 = rgnull then getreg(ep^.r2, rf) else resreg(ep^.r2);
        assreg(ep^.l, rf, ep^.r1, rgnull)
      end;

      {mpc} 
      248: begin
        ep^.r1 := r1; ep^.r2 := r2;
        if ep^.r1 = rgnull then getreg(ep^.r1, rf) else resreg(ep^.r1);
        if ep^.r2 = rgnull then getreg(ep^.r2, rf) else resreg(ep^.r2);
        assreg(ep^.l, rf, ep^.r1, rgnull);
        assreg(ep^.r, rf, ep^.r2, rgnull)
      end;

      {cpl} 
      251: begin
        ep^.r1 := r1;
        if ep^.r1 = rgnull then getreg(ep^.r1, rf) else resreg(ep^.r1);
        assreg(ep^.l, rf, rgnull, ep^.r1)
      end;

    end;
    write(prr, '# assigning~: '); dmpety(prr, ep); write(prr, ' ~rf: ');
    wrtregs(prr, rf, false); writeln(prr)
  end;

  procedure genexp(ep: expptr);
  var r: reg; ep2: expptr; stkadrs: integer; fl: integer;
      callalnsysv: boolean; ls, ps: integer; { call alignment for SYS V }

  { push parameters in order }
  procedure pshpar(pp: expptr);
  begin
    while pp <> nil do begin
      genexp(pp);
      if pp^.r2 <> rgnull then begin
        wrtins(' pushq %1 # place 2nd register on stack', pp^.r2); 
        stkadr := stkadr-intsize
      end;
      if pp^.r1 in [rgrax..rgr15] then begin
        wrtins(' pushq %1 # save parameter', pp^.r1); 
        stkadr := stkadr-intsize
      end else if pp^.r1 in [rgxmm0..rgxmm15] then begin
        wrtins(' subq $0,%rsp # allocate real on stack', realsize); 
        stkadr := stkadr-realsize;
        wrtins(' movsd %1,(%rsp) # place real on stack', pp^.r1)
      end;
      pp := pp^.next
    end
  end;

  { push parameters SYS V style.
    List is in left-to-right order.
    Register params (1-6) are evaluated left-to-right to match the
    allocation order in asspar. Overflow params (7+) are evaluated
    right-to-left and pushed to the stack.
    When a set value param exists, it and all params to its right in the
    original order become overflow. Params to its left may use registers. }
  procedure pshparsysv(pp: expptr);
  var ipc, fpc, tipc, tfpc: integer; p: expptr;
      stk: boolean;

    { recursively traverse list to process overflow params right-to-left }
    procedure pshovf(p: expptr; var ipc, fpc: integer);
    var stk: boolean;
    begin
      if p <> nil then begin
        pshovf(p^.next, ipc, fpc); { recurse to end first }
        { now processing right-to-left }
        if isfltres(p) then begin
          stk := fpc > 6; fpc := fpc-1
        end else begin
          stk := ipc > maxintparreg;
          if instab[p^.op].insr = 2 then ipc := ipc-2
          else ipc := ipc-1
        end;
        if stk then begin
          genexp(p);
          if p^.r2 <> rgnull then begin
            wrtins(' pushq %1 # place 2nd register on stack', p^.r2);
            stkadr := stkadr-intsize
          end;
          if p^.r1 in [rgrax..rgr15] then begin
            wrtins(' pushq %1 # save parameter', p^.r1);
            stkadr := stkadr-intsize
          end else if p^.r1 in [rgxmm0..rgxmm15] then begin
            wrtins(' subq $0,%rsp # allocate real on stack', realsize);
            stkadr := stkadr-realsize;
            wrtins(' movsd %1,(%rsp) # place real on stack', p^.r1)
          end
        end
      end
    end;

  begin
    { pre-count total int and float params }
    ipc := 0; fpc := 0; p := pp;
    while p <> nil do begin
      if isfltres(p) then fpc := fpc+1
      else if instab[p^.op].insr = 2 then ipc := ipc+2
      else ipc := ipc+1;
      p := p^.next
    end;
    tipc := ipc; tfpc := fpc; { save totals }
    { Pass 1: evaluate register params left-to-right }
    ipc := 0; fpc := 0; p := pp;
    while p <> nil do begin
      if isfltres(p) then begin
        fpc := fpc+1; stk := fpc > 6
      end else begin
        if instab[p^.op].insr = 2 then begin
          ipc := ipc+2; stk := ipc > maxintparreg
        end else begin
          ipc := ipc+1; stk := ipc > maxintparreg
        end
      end;
      if not stk then genexp(p);
      p := p^.next
    end;
    { Pass 2: evaluate overflow params right-to-left and push }
    ipc := tipc; fpc := tfpc;
    pshovf(pp, ipc, fpc)
  end;

  { push parameters Windows x64 style.
    List is in left-to-right order.
    A single positional slot counter is used. Register params (slots 1-4)
    are evaluated left-to-right to match the allocation order in assparw.
    Overflow params (slots 5+) are evaluated right-to-left and pushed to
    the stack. The caller allocates the 32 byte shadow space separately,
    just before the call. }
  procedure pshparwin(pp: expptr);
  var pc, tpc: integer; p: expptr;
      stk: boolean;

    { recursively traverse list to process overflow params right-to-left }
    procedure pshovfw(p: expptr; var pc: integer);
    var stk: boolean;
    begin
      if p <> nil then begin
        pshovfw(p^.next, pc); { recurse to end first }
        { now processing right-to-left }
        if isfltres(p) then begin
          pc := pc-1; stk := pc >= maxfltparregw
        end else if instab[p^.op].insr = 2 then begin
          pc := pc-2; stk := pc >= maxintparregw-1
        end else begin
          pc := pc-1; stk := pc >= maxintparregw
        end;
        if stk then begin
          genexp(p);
          if p^.r2 <> rgnull then begin
            wrtins(' pushq %1 # place 2nd register on stack', p^.r2);
            stkadr := stkadr-intsize
          end;
          if p^.r1 in [rgrax..rgr15] then begin
            wrtins(' pushq %1 # save parameter', p^.r1);
            stkadr := stkadr-intsize
          end else if p^.r1 in [rgxmm0..rgxmm15] then begin
            wrtins(' subq $0,%rsp # allocate real on stack', realsize);
            stkadr := stkadr-realsize;
            wrtins(' movsd %1,(%rsp) # place real on stack', p^.r1)
          end
        end
      end
    end;

  begin
    { pre-count total parameter slots }
    pc := 0; p := pp;
    while p <> nil do begin
      if instab[p^.op].insr = 2 then pc := pc+2
      else pc := pc+1;
      p := p^.next
    end;
    tpc := pc; { save total }
    { Pass 1: evaluate register params left-to-right }
    pc := 1; p := pp;
    while p <> nil do begin
      if isfltres(p) then begin
        stk := pc > maxfltparregw; pc := pc+1
      end else if instab[p^.op].insr = 2 then begin
        stk := pc > maxintparregw-1; pc := pc+2
      end else begin
        stk := pc > maxintparregw; pc := pc+1
      end;
      if not stk then genexp(p);
      p := p^.next
    end;
    { Pass 2: evaluate overflow params right-to-left and push }
    pc := tpc;
    pshovfw(pp, pc)
  end;

  { compute overflow parameter stack space for alignment pre-check.
    pp = param list in original order.
    When a set value param is found, it and all following int params
    are overflow regardless of register count. }
  function cmpparmspc(pp: expptr): integer;
  var sz, ipc, fpc: integer; p: expptr;
  begin
    sz := 0; ipc := 0; fpc := 0; p := pp;
    while p <> nil do begin
      if isfltres(p) then begin
        fpc := fpc + 1;
        if fpc > 6 then sz := sz + realsize
      end else begin
        if instab[p^.op].insr = 2 then begin
          ipc := ipc + 2;
          if ipc > maxintparreg then sz := sz + intsize * 2
        end else begin
          ipc := ipc + 1;
          if ipc > maxintparreg then sz := sz + intsize
        end
      end;
      p := p^.next
    end;
    cmpparmspc := sz
  end;

  { compute overflow parameter stack space for the Windows x64 convention.
    A single positional slot counter is used; the first 4 slots are in
    registers, the rest overflow to the stack. The caller shadow space is
    NOT included; it is accounted for separately. }
  function cmpparmspcw(pp: expptr): integer;
  var sz, pc: integer; p: expptr;
  begin
    sz := 0; pc := 0; p := pp;
    while p <> nil do begin
      if isfltres(p) then begin
        pc := pc + 1;
        if pc > maxfltparregw then sz := sz + realsize
      end else begin
        if instab[p^.op].insr = 2 then begin
          pc := pc + 2;
          if pc > maxintparregw then sz := sz + intsize * 2
        end else begin
          pc := pc + 1;
          if pc > maxintparregw then sz := sz + intsize
        end
      end;
      p := p^.next
    end;
    cmpparmspcw := sz
  end;

  { call system procedure/function }
  procedure callsp(ep: expptr; var sc: alfa; r: boolean);
  var si: packed array [1..60] of char; i: integer; pp: expptr; aln: boolean;
      ps: integer;
  begin
    ps := 0;
    if windows then begin
      { Windows x64: parameters past the 4 register slots are stacked, and
        the caller allocates shadow space (which is 16 byte neutral) }
      ps := cmpparmspcw(ep^.pl);
      aln := false;
      if (stkadr - ps) mod 16 <> 0 then begin
        wrtins(' pushq %rbx # align');
        stkadr := stkadr-intsize;
        aln := true
      end;
      pshparwin(ep^.pl)
    end else begin
      { evaluate all parameters }
      pp := ep^.pl;
      while pp <> nil do begin genexp(pp); pp := pp^.next end;
      aln := false;
      if stkadr mod 16 <> 0 then begin
        wrtins(' pushq %rbx # align');
        aln := true
      end
    end;
    si := ' call psystem_     # call system procedure/function         ';
    for i := 1 to maxalfa do if sc[i] <> ' ' then si[15+i-1] := sc[i];
    if windows then begin
      wrtins(' subq $0,%rsp # allocate shadow space', shadowsize);
      wrtins(si);
      wrtins(' addq $0,%rsp # remove shadow space and parameters',
             shadowsize+ps);
      stkadr := stkadr+ps;
      if aln then begin
        wrtins(' popq %rbx # drop alignment');
        stkadr := stkadr+intsize
      end
    end else begin
      wrtins(si);
      if aln then
        wrtins(' popq %rbx # drop alignment')
    end;
    if r then begin
      if isfltres(ep) then begin
        if ep^.r1 <> rgxmm0 then 
          wrtins(' movsd %xmm0,%1 # place result', ep^.p, ep^.r1)
      end else begin 
        if ep^.r1 <> rgrax then 
          wrtins(' movq %rax,%1 # place result', ep^.p, ep^.r1);
        if (ep^.r2 <> rgnull) and (ep^.r2 <> rgrdx) then
          wrtins(' movq %rdx,%1', ep^.p, ep^.r2)
      end
    end
  end;

  { call nwl/dsl }
  procedure callnwldsl(ep: expptr);
  var aln: boolean; pp, ep2: expptr; i: integer; stkadrs: integer;
  begin
    stkadrs := stkadr; { save because we don't know tag count }
    ep2 := ep^.pl;
    for i := 1 to 3 do begin
      if ep2 = nil then error('system error');
      ep2 := ep2^.next
    end;
    pshpar(ep2);
    pp := ep^.pl; genexp(pp); { addr argument 1 }
    pp := pp^.next; genexp(pp); { size argument 2 }
    pp := pp^.next; genexp(pp); { tagcnt argument 3 }
    wrtins(' pushq %1 # save tag count', pp^.r1);
    wrtins(' movq %rsp,%1 # index tag list', argr(4));
    wrtins(' addq $0,%1', intsize, argr(4));
    stkadr := stkadr-adrsize;
    aln := false;
    if stkadr mod 16 <> 0 then begin
      wrtins(' pushq %rbx # align');
      stkadr := stkadr-adrsize; aln := true
    end;
    if windows then
      wrtins(' subq $0,%rsp # allocate shadow space', shadowsize);
    if ep^.q = 39 then
      wrtins(' call psystem_nwl # call new')
    else
      wrtins(' call psystem_dsl # call dispose');
    if windows then
      wrtins(' addq $0,%rsp # remove shadow space', shadowsize);
    if aln then begin
      wrtins(' popq %rbx # dump align');
      stkadr := stkadr+adrsize
    end;
    wrtins(' popq %rcx # restore tag count');
    stkadr := stkadr+adrsize;
    wrtins(' movq $0,%rax # find *integer', intsize);
    wrtins(' mulq %rcx');
    wrtins(' addq %rax,%rsp # dump taglist from stack');
    stkadr := stkadrs { restore to entry }
  end;

  begin { genexp }
    if ep <> nil then begin
      for r := rgrax to rgxmm15 do if r in ep^.rs then begin
          if r in [rgrax..rgr15] then begin
            wrtins(' pushq %1 # save used register', r); 
            stkadr := stkadr-intsize
          end else begin
            wrtins(' subq $0,%rsp # allocate real on stack', realsize);
            wrtins(' movsd %1,(%rsp) # save used register', r);
            stkadr := stkadr-realsize
          end
      end;
      genexp(ep^.al);
      if (ep^.op <> 113{cip}) and (ep^.op <> 247{cif}) then genexp(ep^.l);
      genexp(ep^.r); genexp(ep^.x1);
      write(prr, '# generating:  '); dmpety(prr, ep); writeln(prr);
      case ep^.op of

        {lodi,loda}
        0,105: begin
          if inres(ep^.p, ep^.q) then begin
            resbase(ep^.p, ep^.q, ep^.r1, roff);
            wrtins(' movq ^0(%1),%1 # fetch result qword', roff, ep^.r1)
          end else if ep^.p <> blkstk^.lvl then begin
            wrtins(' movq ^0(%rbp),%1 # get display pointer', ep^.q1, ep^.r1);
            deflcl('c', intsize, ep^.q, ep^.p, ep^.r1);
            wrtins(' movq @l(%1),%1 # fetch local qword', ep^.q, ep^.p, ep^.r1)
          end else begin
            deflcl('c', intsize, ep^.q, ep^.p, rgrbp);
            wrtins(' movq @l(%rbp),%1 # fetch local qword', ep^.q, ep^.p, ep^.r1)
          end
        end;

        {lodx,lodb,lodc}
        193,108,109: begin
          if inres(ep^.p, ep^.q) then begin
            resbase(ep^.p, ep^.q, ep^.r1, roff);
            wrtins(' movzx ^0(%1),%1 # fetch result byte', roff, ep^.r1)
          end else if ep^.p <> blkstk^.lvl then begin
            wrtins(' movq ^0(%rbp),%1 # get display pointer', ep^.q1, ep^.r1);
            deflcl('c', 1, ep^.q, ep^.p, ep^.r1);
            wrtins(' movzx @l(%1),%1 # fetch local byte', ep^.q, ep^.p, ep^.r1)
          end else begin
            deflcl('c', 1, ep^.q, ep^.p, rgrbp);
            wrtins(' movzx @l(%rbp),%1 # fetch local byte', ep^.q, ep^.p, ep^.r1)
          end
        end;

        {lodr}
        106: begin
          if inres(ep^.p, ep^.q) then begin
            resbase(ep^.p, ep^.q, ep^.t1, roff);
            wrtins(' movsd ^0(%1),%2 # fetch result real', roff, ep^.t1, ep^.r1)
          end else if ep^.p <> blkstk^.lvl then begin
            wrtins(' movq ^0(%rbp),%1 # get display pointer', ep^.q1, ep^.t1);
            deflcl('c', realsize, ep^.q, ep^.p, ep^.t1);
            wrtins(' movsd @l(%1),%2 # fetch local real', ep^.q, ep^.p, ep^.t1, ep^.r1)
          end else begin
            deflcl('c', realsize, ep^.q, ep^.p, rgrbp);
            wrtins(' movsd @l(%rbp),%1 # fetch local real', ep^.q, ep^.p, ep^.r1)
          end
        end;

        {lodrs}
        299: begin
          if inres(ep^.p, ep^.q) then begin
            resbase(ep^.p, ep^.q, ep^.t1, roff);
            wrtins(' cvtss2sd ^0(%1),%2 # fetch result sreal', roff, ep^.t1, ep^.r1)
          end else if ep^.p <> blkstk^.lvl then begin
            wrtins(' movq ^0(%rbp),%1 # get display pointer', ep^.q1, ep^.t1);
            deflcl('c', srealsize, ep^.q, ep^.p, ep^.t1);
            wrtins(' cvtss2sd @l(%1),%2 # fetch local sreal', ep^.q, ep^.p, ep^.t1, ep^.r1)
          end else begin
            deflcl('c', srealsize, ep^.q, ep^.p, rgrbp);
            wrtins(' cvtss2sd @l(%rbp),%1 # fetch local sreal', ep^.q, ep^.p, ep^.r1)
          end
        end;

        {lods}
        107: begin
          if inres(ep^.p, ep^.q) then begin
            resbase(ep^.p, ep^.q, ep^.r1, roff);
            wrtins(' leaq ^0(%1),%1 # index result set', roff, ep^.r1)
          end else if ep^.p <> blkstk^.lvl then begin
            wrtins(' movq ^0(%rbp),%1 # get display pointer', ep^.q1, ep^.r1);
            wrtins(' leaq @l(%1),%1 # index local set', ep^.q, ep^.p, ep^.r1);
            defadr('c', setsize, 0, ep^.r1)
          end else begin
            wrtins(' leaq @l(%rbp),%1 # index local set', ep^.q, ep^.p, ep^.r1);
            defadr('c', setsize, 0, ep^.r1)
          end
        end;

        {lda}
        4: begin
          if inres(ep^.p, ep^.q) then begin
            resbase(ep^.p, ep^.q, ep^.r1, roff);
            wrtins(' leaq ^0(%1),%1 # index result', roff, ep^.r1)
          end else if ep^.p <> blkstk^.lvl then begin
            wrtins(' movq ^0(%rbp),%1 # get display pointer', ep^.q1, ep^.r1);
            wrtins(' lea @l(%1),%1 # index local', ep^.q, ep^.r1)
          end else
            wrtins(' lea @l(%rbp),%1 # index local', ep^.q, ep^.r1)
        end;

        {adi}
        28: begin
          wrtins(' add %1,%2 # add integers', ep^.r^.r1, ep^.l^.r1);
          if dochkovf then begin
            wrtins(' jno 1f # skip no overflow');
            wrtins(' leaq modnam(%rip),%1 # index module name', argr(1));
            wrtins(' movq $0,%1 # set line number', sline, argr(2));
            wrtins(' movq $IntegerValueOverflow,%1 # set error code', argr(3));
            wrtcps(' call psystem_errore # process error');
            wrtins('1:')
          end
        end;

        { The processor has no saturated arithmetic for a word. It is done
          by the overflow of the plain instruction. For integer the sign
          of a sum or difference that overflowed is the reverse of the
          true one, so the limit is made from it. The limits are those of
          the word, maxint and -maxint-1. }

        {adsi,sbsi}
        309,310: begin
          if ep^.op = 309 then
            wrtins(' add %1,%2 # add integers saturated', ep^.r^.r1, ep^.l^.r1)
          else
            wrtins(' sub %1,%2 # subtract integers saturated', ep^.r^.r1, ep^.l^.r1);
          wrtins(' jno 1f # skip no overflow');
          wrtins(' sarq $63,%1 # all ones if it overflowed above', ep^.l^.r1);
          wrtins(' btcq $63,%1 # maxint if so, else the most negative', ep^.l^.r1);
          wrtins('1:')
        end;

        {mpsi}
        311: begin
          wrtins(' movq %1,%2 # find the sign of the product', ep^.l^.r1, ep^.t1);
          wrtins(' xorq %1,%2', ep^.r^.r1, ep^.t1);
          wrtins(' imulq %1,%2 # multiply integers saturated', ep^.r^.r1, ep^.l^.r1);
          wrtins(' jno 1f # skip no overflow');
          wrtins(' sarq $63,%1 # all ones if negative', ep^.t1);
          wrtins(' notq %1 # all ones if positive', ep^.t1);
          wrtins(' btcq $63,%1 # maxint if so, else the most negative', ep^.t1);
          wrtins(' movq %1,%2 # place', ep^.t1, ep^.l^.r1);
          wrtins('1:')
        end;

        {adsu}
        312: begin
          wrtins(' add %1,%2 # add cardinals saturated', ep^.r^.r1, ep^.l^.r1);
          wrtins(' jnc 1f # skip no overflow');
          wrtins(' movq $-1,%1 # set the maximum', ep^.l^.r1);
          wrtins('1:')
        end;

        {sbsu}
        313: begin
          wrtins(' sub %1,%2 # subtract cardinals saturated', ep^.r^.r1, ep^.l^.r1);
          wrtins(' jnc 1f # skip no overflow');
          wrtins(' xorq %1,%1 # set zero', ep^.l^.r1);
          wrtins('1:')
        end;

        {mpsu}
        314: begin
          wrtins(' mulq %1 # multiply cardinals saturated', ep^.r^.r1);
          wrtins(' jnc 1f # skip no overflow');
          wrtins(' movq $-1,%rax # set the maximum');
          wrtins('1:');
          if ep^.r1 <> rgrax then
            wrtins(' movq %rax,%1 # move result into place', ep^.r1)
        end;

        {adu}
        256: begin
          wrtins(' add %1,%2 # add cardinals', ep^.r^.r1, ep^.l^.r1);
          if dochkovf then begin
            wrtins(' jnc 1f # skip no overflow');
            wrtins(' leaq modnam(%rip),%1 # index module name', argr(1));
            wrtins(' movq $0,%1 # set line number', sline, argr(2));
            wrtins(' movq $IntegerValueOverflow,%1 # set error code', argr(3));
            wrtcps(' call psystem_errore # process error');
            wrtins('1:')
          end
        end;

        {sbu}
        257: begin
          wrtins(' sub %1,%2 # subtract cardinals', ep^.r^.r1, ep^.l^.r1);
          if dochkovf then begin
            wrtins(' jnc 1f # skip no overflow');
            wrtins(' leaq modnam(%rip),%1 # index module name', argr(1));
            wrtins(' movq $0,%1 # set line number', sline, argr(2));
            wrtins(' movq $IntegerValueOverflow,%1 # set error code', argr(3));
            wrtcps(' call psystem_errore # process error');
            wrtins('1:')
          end
        end;

        {adr}
        29: 
          wrtins(' addsd %1,%2 # add reals', ep^.r^.r1, ep^.l^.r1);

        {sbi}
        30: begin
          wrtins(' sub %1,%2 # subtract integers', ep^.r^.r1, ep^.l^.r1);
          if dochkovf then begin
            wrtins(' jno 1f # skip no overflow');
            wrtins(' leaq modnam(%rip),%1 # index module name', argr(1));
            wrtins(' movq $0,%1 # set line number', sline, argr(2));
            wrtins(' movq $IntegerValueOverflow,%1 # set error code', argr(3));
            wrtcps(' call psystem_errore # process error');
            wrtins('1:')
          end
        end;

        {sbr}
        31: 
          wrtins(' subsd %1,%2 # subtract reals', ep^.r^.r1, ep^.l^.r1);

        {equr,neqr,geqr,grtr,leqr,lesr}
        138,144,150,156,162,168: begin 
          case ep^.op of
            138{equr}: wrtins(' cmpeqsd %1,%2 # compare real equal', ep^.r^.r1, ep^.l^.r1);
            144{neqr}: wrtins(' cmpneqsd %1,%2 # compare real not equal', ep^.r^.r1, ep^.l^.r1);
            150{geqr}: wrtins(' cmplesd %2,%1 # compare real greater or equal', ep^.r^.r1, ep^.l^.r1);
            156{grtr}: wrtins(' cmpltsd %2,%1 # compare real greater', ep^.r^.r1, ep^.l^.r1);
            162{leqr}: wrtins(' cmplesd %1,%2 # compare real less or equal', ep^.r^.r1, ep^.l^.r1);
            168{lesr}: wrtins(' cmpltsd %1,%2 # compare real less', ep^.r^.r1, ep^.l^.r1);
          end;
          if ep^.op in [150{geqr},156{grtr}] then 
            wrtins(' movq %1,%2 # move to result', ep^.r^.r1, ep^.r1)
          else
            wrtins(' movq %1,%2 # move to result', ep^.l^.r1, ep^.r1);
          wrtins(' andq $0,%1 # mask boolean', 1, ep^.r1) 
        end;

        120{lip}: begin 
          if ep^.p <> blkstk^.lvl then begin
            wrtins(' movq ^0(%rbp),%1 # get display pointer', ep^.q1, ep^.t1);
            wrtins(' movq @l+ptrsize(%2),%1 # load frame pointer', ep^.q, ep^.p, ep^.r2, ep^.t1);
            wrtins(' movq @l(%2),%1 # load procedure address', ep^.q, ep^.p, ep^.r1, ep^.t1)
          end else begin
            wrtins(' movq @l+ptrsize(%rbp),%1 # load frame pointer', ep^.q, ep^.p, ep^.r2);
            wrtins(' movq @l(%rbp),%1 # load procedure address', ep^.q, ep^.p, ep^.r1)
          end
        end;  

        {equm,neqm,geqm,gtrm,leqm,lesm}
        142,148,154,160,166,172: begin 
          wrtins(' movq $0,%1 # get string length', ep^.q, argr(3));
          wrtcps(' call psystem_strcmp # compare strings');
          wrtins(' cmpq $0,%rax # compare -0+ result');
          case ep^.op of
            142{equm}: wrtins(' sete %1l # set equal', ep^.r1);
            148{neqm}: wrtins(' setne %1l # set not equal', ep^.r1);
            154{geqm}: wrtins(' setge %1l # set greater or equal', ep^.r1);
            160{grtm}: wrtins(' setg %1l # set greater', ep^.r1);
            166{leqm}: wrtins(' setle %1l # set less or equal', ep^.r1);
            172{lesm}: wrtins(' setl %1l # set less', ep^.r1);
          end;
          wrtins(' movsx %1l,%1 # sign extend boolean', ep^.r1)
        end;

        5{lao},234{lto}:
          if ep^.fl <> nil then 
            wrtins(' leaq @s(%rip),%1 # load address of global', ep^.r1, ep^.fl^)
          else
            wrtins(' leaq @g(%rip),%1 # load address of global', ep^.q, ep^.r1);

        16{ixa}: begin 
          { left is address right is index, size is q }
          if ep^.r1 <> ep^.t1 then
            wrtins(' movq %1,%2 # save index', ep^.r1, ep^.t1);
          wrtins(' movq $0,%rax # get element size', ep^.q);
          wrtins(' mul %1 # find index*size', ep^.r^.r1);
          wrtins(' add %rax,%1 # add to base', ep^.t1);
          if ep^.r1 <> ep^.t1 then
            wrtins(' movq %1,%2 # move to final register', ep^.t1, ep^.r1)
        end;

        118{swp}: ; { done at top level }

        {ldoi,ltci}
        1,65,228: begin
          if ep^.op <> 228{ltci} then defgbl('c', intsize, ep^.q, ep^.fl);
          if ep^.fl <> nil then
            wrtins(' movq @s(%rip),%1 # load global quad', ep^.r1, ep^.fl^)
          else
            wrtins(' movq @g(%rip),%1 # load global quad', ep^.q, ep^.r1)
        end;

        {ldob,ldoc,ldox,ltcb,ltcc,ltcx}
        68,69,194,231,232,233: begin
          if ep^.op in [68{ldob},69{ldoc},194{ldox}] then
            defgbl('c', 1, ep^.q, ep^.fl);
          if ep^.fl <> nil then
            wrtins(' movzx @s(%rip),%1 # load and zero extend global byte', ep^.r1, ep^.fl^)
          else
            wrtins(' movzx @g(%rip),%1 # load and zero extend global byte', ep^.q, ep^.r1)
        end;

        {ldor,ltcr}
        66,229: begin
          if ep^.op = 66{ldor} then defgbl('c', realsize, ep^.q, ep^.fl);
          if ep^.fl <> nil then
            wrtins(' movsd @s(%rip),%1 # load global real', ep^.r1, ep^.fl^)
          else
            wrtins(' movsd @g(%rip),%1 # load global real', ep^.q, ep^.r1)
        end;

        {ldors,ltcrs}
        300,301: begin
          if ep^.op = 300{ldors} then defgbl('c', srealsize, ep^.q, ep^.fl);
          if ep^.fl <> nil then
            wrtins(' cvtss2sd @s(%rip),%1 # load global sreal', ep^.r1, ep^.fl^)
          else
            wrtins(' cvtss2sd @g(%rip),%1 # load global sreal', ep^.q, ep^.r1)
        end;

        {ldos,ltcs}
        67,230: begin
          if ep^.op = 67{ldos} then defgbl('c', setsize, ep^.q, ep^.fl);
          if ep^.fl <> nil then
            wrtins(' leaq @s(%rip),%1 # load address of global set', ep^.r1, ep^.fl^)
          else
            wrtins(' leaq @g(%rip),%1 # load address of global set', ep^.q, ep^.r1)
        end;

        {indi,inda}
        9,85: begin
          defadr('c', intsize, ep^.q, ep^.l^.r1);
          wrtins(' movq ^0(%1),%1 # load qword from address', ep^.q, ep^.l^.r1)
        end;

        {indr}
        86: begin
          defadr('c', realsize, ep^.q, ep^.t1);
          wrtins(' movsd ^0(%2),%1 # load real from address', ep^.q, ep^.r1, ep^.t1)
        end;

        {indrs}
        302: begin
          defadr('c', srealsize, ep^.q, ep^.t1);
          wrtins(' cvtss2sd ^0(%2),%1 # load sreal from address', ep^.q, ep^.r1, ep^.t1)
        end;

        {indb,indc,indx}
        88,89,198: begin
          defadr('c', 1, ep^.q, ep^.l^.r1);
          wrtins(' movzx ^0(%1),%1 # load byte from address', ep^.q, ep^.l^.r1)
        end;

        {inds}
        87: begin
          if ep^.q <> 0 then
            wrtins(' addq $0,%1 # offset set address', ep^.q, ep^.r1);
          defadr('c', setsize, 0, ep^.r1)
        end;

        {inci,incb,incc,incx}
        10, 93, 94, 201: begin
          wrtins(' addq $0,%1 # increment by n', ep^.q, ep^.r1);
          if dochkovf then begin
            wrtins(' jno 1f # skip no overflow');
            wrtins(' leaq modnam(%rip),%1 # index module name', argr(1));
            wrtins(' movq $0,%1 # set line number', sline, argr(2));
            wrtins(' movq $IntegerValueOverflow,%1 # set error code', argr(3));
            wrtcps(' call psystem_errore # process error');
            wrtins('1:')
          end
        end;

        {inca}
        90: 
          wrtins(' addq $0,%1 # increment by n', ep^.q, ep^.r1);

        {deci,decb,decc,decx}
        57, 103, 104, 202: begin
          wrtins(' subq $0,%1 # decrement by n', ep^.q, ep^.r1);
          if dochkovf then begin
            wrtins(' jno 1f # skip no overflow');
            wrtins(' leaq modnam(%rip),%1 # index module name', argr(1));
            wrtins(' movq $0,%1 # set line number', sline, argr(2));
            wrtins(' movq $IntegerValueOverflow,%1 # set error code', argr(3));
            wrtcps(' call psystem_errore # process error');
            wrtins('1:')
          end
        end;

        {s2c}
        173: begin
          genexp(ep^.l); { evaluate string address into rdi }
          wrtins(' movq $0,%1 # load string size', ep^.q, argr(2));
          wrtcps(' call psystem_s2c # convert string to C string');
          { result in rax }
        end;

        {mdc}
        254: begin
          wrtins(' movq %1,%2 # copy template pointer to data', ep^.r1, ep^.r2);
          wrtins(' addq $0,%1 # skip template to data', ep^.q, ep^.r1)
        end;

        {ckvi,ckvb,ckvc,ckvx}
        175, 179, 180, 203: begin 
          wrtins(' cmpq $0,%1 # check this tag value', ep^.q, ep^.r1);
          wrtins(' sete %1l # set boolean equal', ep^.t1);
          wrtins(' orq %1,%2 # or with running total', ep^.t1, ep^.r2);
        end;

        {cvbi,cvbx,cvbb,cvbc}
        100, 115, 116, 121: begin
          if windows then begin
            { 6 C arguments: the old tag (5) and tag address (6) are pushed
              right to left above the shadow space; the new tag is already
              in r9 }
            if ep^.op = 100 then
              wrtins(' movq (%1),%rax # get existing tag value', ep^.l^.r1)
            else
              wrtins(' movzx (%1),%rax # get existing tag value', ep^.q, ep^.l^.r1);
            wrtins(' pushq %1 # place tag address on stack', ep^.l^.r1);
            wrtins(' pushq %rax # place existing tag value on stack');
            wrtins(' movq $0,%rcx # load tagfield offset', ep^.q);
            wrtins(' movq $0,%rdx # load size of variant', ep^.q1);
            wrtins(' leaq @s(%rip),%r8 # load logical variant table', ep^.lt^);
            wrtins(' subq $0,%rsp # allocate shadow space', shadowsize);
            wrtins(' call psystem_tagchgvar # check valid tag change');
            wrtins(' addq $0,%rsp # remove shadow space and arguments',
                   shadowsize+2*intsize)
          end else begin
            wrtins(' movq $0,%rdi # load tagfield offset', ep^.q);
            wrtins(' movq $0,%rsi # load size of variant', ep^.q1);
            wrtins(' leaq @s(%rip),%rdx # load logical variant table', ep^.lt^);
            if ep^.op = 100 then
              wrtins(' movq (%1),%r8 # get existing tag value', ep^.l^.r1)
            else
              wrtins(' movzx (%1),%r8 # get existing tag value', ep^.q, ep^.l^.r1);
            wrtins(' call psystem_tagchgvar # check valid tag change')
          end
        end;

        {ivti,ivtx,ivtb,ivtc}
        192,101,102,111: begin
          if windows then begin
            if ep^.op = 100 then
              wrtins(' movq (%1),%rax # get existing tag value ', ep^.q, ep^.l^.r1)
            else
              wrtins(' movzx (%1),%rax # get existing tag value', ep^.q, ep^.l^.r1);
            wrtins(' pushq %1 # place tag address on stack', ep^.l^.r1);
            wrtins(' pushq %rax # place existing tag value on stack');
            wrtins(' movq $0,%rcx # load tagfield offset', ep^.q);
            wrtins(' movq $0,%rdx # load size of variant', ep^.q1);
            wrtins(' leaq @s(%rip),%r8 # load logical variant table', ep^.lt^);
            wrtins(' subq $0,%rsp # allocate shadow space', shadowsize);
            wrtins(' call psystem_tagchginv # invalidate tag changes');
            wrtins(' addq $0,%rsp # remove shadow space and arguments',
                   shadowsize+2*intsize)
          end else begin
            wrtins(' movq $0,%rdi # load tagfield offset', ep^.q);
            wrtins(' movq $0,%rsi # load size of variant', ep^.q1);
            wrtins(' leaq @s(%rip),%rdx # load logical variant table', ep^.lt^);
            if ep^.op = 100 then
              wrtins(' movq (%1),%r8 # get existing tag value ', ep^.q, ep^.l^.r1)
            else
              wrtins(' movzx (%1),%r8 # get existing tag value', ep^.q, ep^.l^.r1);
            wrtins(' call psystem_tagchginv # invalidate tag changes')
          end
        end;

        {cps}
        176: begin 
          wrtins(' cmpq %1,%2 # compare container lengths', ep^.r^.r2, ep^.l^.r2);
          wrtins(' je 1f # skip equal', ep^.q, ep^.r^.r1);
          wrtins(' leaq modnam(%rip),%1 # load module name', argr(1));
          wrtins(' movq $0,%1 # load line number', sline, argr(2));
          wrtins(' movq $ContainerMismatch,%1 # load error code', argr(3));
          wrtcps(' call psystem_errore # process error');
          wrtins('1:');
        end;

        {cpc}
        177: begin
          wrtins(' movq $0,%1 # get level number', ep^.q, argr(1));
          wrtcps(' call psystem_cmptmp # compare templates')
        end;

        {cta}
        191: begin
          if windows then begin
            { 5 C arguments: the tag address (5) is pushed above the shadow
              space with a pad quad to preserve stack parity; the new tag is
              already in r9 }
            wrtins(' subq $0,%rsp # pad stacked arguments', ptrsize);
            wrtins(' pushq %1 # place tag address on stack', ep^.l^.r1);
            wrtins(' movq $0,%rcx # get tag offset', ep^.q);
            wrtins(' movq $0,%rdx # get tag nesting level', ep^.q1);
            wrtins(' leaq @s(%rip),%r8 # index logical variant table', ep^.lt^);
            wrtins(' subq $0,%rsp # allocate shadow space', shadowsize);
            wrtins(' call psystem_tagchkass # check tag assignment');
            wrtins(' addq $0,%rsp # remove shadow space and arguments',
                   shadowsize+2*intsize)
          end else begin
            wrtins(' movq $0,%rdi # get tag offset', ep^.q);
            wrtins(' movq $0,%rsi # get tag nesting level', ep^.q1);
            wrtins(' leaq @s(%rip),%rdx # index logical variant table', ep^.lt^);
            wrtins(' call psystem_tagchkass # check tag assignment')
          end
        end;

        {lpa}
        114: begin 
          wrtins(' leaq @s(%rip),%1 # load procedure/function address', ep^.r1, ep^.fn^);
          wrtins(' movq @l(%rbp),%1 # load display pointer', ep^.q1, ep^.p, ep^.r2)
        end;

        {ldci,ldcc,ldcb}
        123,127,126:
          wrtins(' movq $0,%1 # load quad constant', ep^.vi, ep^.r1); 

        {ldcn}
        125:
          wrtins(' movq $0,%1 # load nil value', ep^.r1);

        {ldcr}
        124:
          wrtins(' movsd real^0(%rip),%1 # load real constant', ep^.realn, ep^.r1);

        {ldcs}
        7: begin
          wrtins(' leaq set^0(%rip),%1 # index constant set', ep^.setn, ep^.r1);
        end;

        {chki,chkb,chkc,chkx}
        26, 98, 99, 199: begin 
          wrtins(' movq $0,%1 # load low bound', ep^.vi, ep^.t1);
          wrtins(' cmpq %1,%2 # compare', ep^.t1, ep^.r1);
          wrtins(' jge 1f # skip if greater or equal');
          wrtins(' leaq modnam(%rip),%1 # load module name', argr(1));
          wrtins(' movq $0,%1 # load line number', sline, argr(2));
          wrtins(' movq $ValueOutOfRange,%1 # load error code', argr(3));
          wrtcps(' call psystem_errore # process error');
          wrtins('1:        ');
          wrtins(' movq $0,%1 # load high bound', ep^.vi2, ep^.t1);
          wrtins(' cmpq %1,%2 # compare', ep^.t1, ep^.r1);
          wrtins(' jle 1f # skip if less or equal');
          wrtins(' leaq modnam(%rip),%1 # load module name', argr(1));
          wrtins(' movq $0,%1 # load line number', sline, argr(2));
          wrtins(' movq $ValueOutOfRange,%1 # load error code', argr(3));
          wrtcps(' call psystem_errore # process error');
          wrtins('1:')
        end;

        {chku}
        261: begin 
          wrtins(' movq $0,%1 # load low bound', ep^.vi, ep^.t1);
          wrtins(' cmpq %1,%2 # compare', ep^.t1, ep^.r1);
          wrtins(' jae 1f # skip if above or equal');
          wrtins(' leaq modnam(%rip),%1 # load module name', argr(1));
          wrtins(' movq $0,%1 # load line number', sline, argr(2));
          wrtins(' movq $ValueOutOfRange,%1 # load error code', argr(3));
          wrtcps(' call psystem_errore # process error');
          wrtins('1:        ');
          wrtins(' movq $0,%1 # load high bound', ep^.vi2, ep^.t1);
          wrtins(' cmpq %1,%2 # compare', ep^.t1, ep^.r1);
          wrtins(' jbe 1f # skip if below or equal');
          wrtins(' leaq modnam(%rip),%1 # load module name', argr(1));
          wrtins(' movq $0,%1 # load line number', sline, argr(2));
          wrtins(' movq $ValueOutOfRange,%1 # load error code', argr(3));
          wrtcps(' call psystem_errore # process error');
          wrtins('1:')
        end;

        {chka}
        95: begin 
          wrtins(' orq %1,%1 # check nil', ep^.r1);
          wrtins(' jnz 1f # skip if not');
          wrtins(' leaq modnam(%rip),%1 # load module name', argr(1));
          wrtins(' movq $0,%1 # load line number', sline, argr(2));
          wrtins(' movq $DereferenceOfNilPointer,%1 # load error code', argr(3));
          wrtcps(' call psystem_errore # process error');
          wrtins('1:');
          { with disposed blocks kept, find a pointer to one }
          if defchk and (dochkrpt or donorecpar) then begin
            wrtins(' pushq %1 # undefined check: pass pointer', ep^.r1);
            wrtins(' pushq %rax # save register');
            wrtins(' leaq modnam(%rip),%rax # index module name');
            wrtins(' xchgq %rax,(%rsp) # pass that and restore register');
            wrtins(' pushq $0 # pass line number', sline);
            wrtins(' call psystem_chkrpts # check pointer used after dispose')
          end
        end;

        {chks}
        97: begin
          wrtins(' movq $0,%1 # load low bound', ep^.vi, argr(1));
          wrtins(' movq $0,%1 # load high bound', ep^.vi2, argr(2));
          if ep^.l^.r1 <> argr(3) then
            wrtins(' movq %1,%2 # set addr to argument 3', ep^.l^.r1, argr(3));
          wrtins(' movq $0,%1 # load size of set', ep^.q, argr(4));
          wrtcps(' call psystem_nchksetbnd # check set in bounds');
          if ep^.r1 <> rgrax then
            wrtins(' movq %rax,%1 # move addr to result', ep^.r1)
        end;

        {ckla}
        190: begin
          if ep^.q <> 0 then begin
            wrtins(' orq %1,%1 # check nil', ep^.r1);
            wrtins(' jge 1f # skip greater or equal', ep^.r2);
            wrtins(' leaq modnam(%rip),%1 # load module name', argr(1));
            wrtins(' movq $0,%1 # load line number', sline, argr(2));
            wrtins(' movq $DereferenceOfNilPointer,%1 # load error code', argr(3));
            wrtcps(' call psystem_errore # process error');
            wrtins('1:')
          end
        end;

        56 {lca}: wrtins(' leaq string^0(%rip),%1 # load string constant address', ep^.strn, ep^.r1); 

        {grts,less}
        158,170: ; { are invalid }

        {equs,neqs,geqs,leqs}
        140,146,152,164: begin
          wrtins(' movq $0,%1 # load size of left', ep^.q, argr(3));
          wrtins(' movq $0,%1 # load size of right', ep^.q1, argr(4));
          case ep^.op of
            140: wrtcps(' call psystem_nsetequ # check set equal');
            146: begin
              wrtcps(' call psystem_nsetequ # check set equal');
              wrtins(' xor $0,%rax # invert equal status', 1);
            end;
            152,164: wrtcps(' call psystem_nsetinc # check set inclusion');
          end;
          if ep^.r1 <> rgrax then
            wrtins(' movq %rax,%1 # move result to final register', ep^.r1)
        end;

        {equa,equi,equb,equc}
        17, 137, 139, 141,
        {neqa,neqi,neqb,neqc}
        18, 143, 145, 147,
        {geqi,geqb,geqc}
        149, 151, 153,
        {grti,grtb,grtc}
        155, 157, 159,
        {leqi,leqb,leqc}
        161, 163, 165,
        {lesi,lesb,lesc}
        167, 169, 171: begin 
          wrtins(' cmp %1,%2 # compare', ep^.r^.r1, ep^.l^.r1);
          case ep^.op of
            17,137,138,139,141: wrtins(' sete %1l # set equal', ep^.r1);
            18,143,144,145,147: wrtins(' setne %1l # set not equal', ep^.l^.r1);
            149,150,151,153: wrtins(' setge %1l # set greater or equal', ep^.l^.r1);
            155,156,157,159: wrtins(' setg %1l # set greater', ep^.l^.r1);
            161,162,163,165: wrtins(' setle %1l # set less or equal', ep^.l^.r1);
            167,168,169,171: wrtins(' setl %1l # set less', ep^.l^.r1)
          end;
          wrtins(' movsx %1l,%1 # sign extend boolean', ep^.l^.r1)
        end;

        {grtu,gequ,lesu,lequ}
        264, 265, 266, 267: begin 
          wrtins(' cmp %1,%2 # compare', ep^.r^.r1, ep^.l^.r1);
          case ep^.op of
            264: wrtins(' seta %1l # set above', ep^.l^.r1);
            265: wrtins(' setae %1l # set above or equal', ep^.l^.r1);
            266: wrtins(' setb %1l # set below', ep^.l^.r1);
            267: wrtins(' setbe %1l # set below or equal', ep^.l^.r1)
          end;
          wrtins(' movsx %1l,%1 # sign extend boolean', ep^.l^.r1)
        end;

        {ordi,ordb,ordc,ordx}
        59, 134, 136, 200: ; { ord is a no-op }

        {lcp}
        135: begin 
          wrtins(' leaq ^0(%1),%2 # get length/template', ptrsize, ep^.l^.r1, ep^.r2);
          wrtins(' movq (%1),%1 # get pointer', ep^.l^.r1)
        end;

        {sgs}
        32: begin
          if ep^.r^.r1 <> argr(2) then
            wrtins(' movq %1,%2 # set destination', ep^.r^.r1, argr(2));
          wrtins(' movq $0,%1 # load size of set', ep^.q, argr(3));
          wrtcps(' call psystem_nsetsgl # make singleton set');
          if ep^.r1 <> rgrax then
            wrtins(' movq %rax,%1 # move dest addr to result', ep^.r1);
        end;

        {flt,flo}
        33,34: wrtins(' cvtsi2sd %1,%2 # convert integer to real', ep^.l^.r1, ep^.r1);

        {flts,flos}
        307,308: begin
          wrtins(' cvtsi2ssq %1,%2 # convert integer to sreal', ep^.l^.r1, ep^.r1);
          wrtins(' cvtss2sd %1,%1 # widen to real', ep^.r1)
        end;

        {nrrs}
        306: begin
          wrtins(' cvtsd2ss %1,%1 # round to sreal', ep^.r1);
          wrtins(' cvtss2sd %1,%1 # widen to real', ep^.r1)
        end;

        {fltu,flou}
        262,263: begin
          { There is no cardinal to real conversion in the processor. A value
            that is not negative as an integer converts as one. Otherwise it
            is halved, keeping the bit lost for the rounding, converted, and
            doubled. }
          wrtins(' testq %1,%1 # check upper bit', ep^.l^.r1);
          wrtins(' js 1f # skip if set');
          wrtins(' cvtsi2sd %1,%2 # convert cardinal to real', ep^.l^.r1, ep^.r1);
          wrtins(' jmp 2f # skip');
          wrtins('1:');
          wrtins(' movq %1,%2 # copy', ep^.l^.r1, ep^.t1);
          wrtins(' shrq $0,%1 # halve', 1, ep^.t1);
          wrtins(' andq $0,%1 # keep the bit lost', 1, ep^.l^.r1);
          wrtins(' orq %1,%2 # and place for rounding', ep^.l^.r1, ep^.t1);
          wrtins(' cvtsi2sd %1,%2 # convert to real', ep^.t1, ep^.r1);
          wrtins(' addsd %1,%1 # double', ep^.r1);
          wrtins('2:')
        end;

        {trc}
        35: begin
          if dochkovf then begin
            wrtins(' movsd real_int_max(%rip),%1 # load maximum int val', ep^.t1);
            wrtins(' cmpnltsd %1,%2 # compare real less or equal', ep^.l^.r1, ep^.t1);
            wrtins(' movq %1,%2 # move result to temp', ep^.t1, ep^.t2);
            wrtins(' orq %1,%1 # check zero', ep^.t2);
            wrtins(' jz 2f # skip zero');
            wrtins(' movsd real_int_min(%rip),%1 # load minimum int val', ep^.t1);
            wrtins(' cmplesd %1,%2 # compare real greater or equal', ep^.l^.r1, ep^.t1);
            wrtins(' movq %1,%2 # move result to temp', ep^.t1, ep^.t2);
            wrtins(' orq %1,%1 # check zero', ep^.t2);
            wrtins(' jnz 1f # skip not zero');
            wrtins('2:');
            wrtins(' leaq modnam(%rip),%1 # load module name', argr(1));
            wrtins(' movq $0,%1 # load line number', sline, argr(2));
            wrtins(' movq $RealArgumentTooLarge,%1 # load error code', argr(3));
            wrtcps(' call psystem_errore # process error');
            wrtins('1:')
          end;                            
          wrtins(' cvttsd2si %1,%2 # trucate real to integer', ep^.l^.r1, ep^.r1);
        end;

        {ngi}
        36: wrtins(' negq %1 # negate integer', ep^.r1);

        {ngr}
        37: begin
          wrtins(' xorpd %1,%1  # clear register', ep^.r1, ep^.r1);
          wrtins(' subsd %1,%2  # find 0-real', ep^.l^.r1, ep^.r1)
        end;

        {sqi}
        38: begin 
          wrtins(' imulq %1,%1 # square integer', ep^.r1);
          if dochkovf then begin
            wrtins(' jno 1f # skip no overflow');
            wrtins(' leaq modnam(%rip),%1 # index module name', argr(1));
            wrtins(' movq $0,%1 # set line number', sline, argr(2));
            wrtins(' movq $IntegerValueOverflow,%1 # set error code', argr(3));
            wrtcps(' call psystem_errore # process error');
            wrtins('1:')
          end
        end;

        {sqr}
        39: begin 
          wrtins(' mulsd %1,%1 # square real', ep^.r1);
        end;

        {abi}
        40: begin
          wrtins(' orq %1,%1 # check positive', ep^.r1);
          wrtins(' jns 1f # skip if so', ep^.r1);
          wrtins(' negq %1 # negate integer', ep^.r1);
          wrtins('1:');

        end;

        {abr}
        41: begin 
          wrtins(' movq $0x7fffffffffffffff,%1 # set mask', ep^.t1);
          wrtins(' movq %1,%2 # move to real', ep^.t1, ep^.t2);
          wrtins(' andpd %1,%2 # mask off sign bit', ep^.t2, ep^.r1)
        end;

        {notb}
        42: begin
          wrtins(' orq %1,%1 # test boolean', ep^.r1);
          wrtins(' movq $0,%1 # set true', 1, ep^.r1);
          wrtins(' jz 1f # skip if so', ep^.r2);
          wrtins(' movq $0,%1 # otherwise set false', ep^.r1);
          wrtins('1:')
        end;

        {noti}
        205: begin 
          if dodbgchk then begin
            wrtins(' orq %1,%1 # test signed', ep^.r1);
            wrtins(' jns 1f # skip if not');
            wrtins(' leaq modnam(%rip),%1 # index module name', argr(1));
            wrtins(' movq $0,%1 # set line number', sline, argr(2));
            wrtins(' movq $BooleanOperatorOfNegative,%1 # set error code', argr(3));
            wrtcps(' call psystem_errore # process error');
            wrtins('1:');
          end;
          wrtins(' notq %1 # not integer', ep^.r1);
          wrtins(' movq $0,%1 # clear sign bit', pmmaxint, ep^.t1);
          wrtins(' andq %1,%2', pmmaxint, ep^.t1, ep^.r1)
        end;

        {odd}
        50: begin 
          wrtins(' andq $0,%1 # mask bit 0', 1, ep^.r1);
        end;

        {rnd}
        62: begin
          if dochkovf then begin
            wrtins(' movsd real_int_max(%rip),%1 # load maximum int val', ep^.t1);
            wrtins(' cmpnltsd %1,%2 # compare real less or equal', ep^.l^.r1, ep^.t1);
            wrtins(' movq %1,%2 # move result to temp', ep^.t1, ep^.t2);
            wrtins(' orq %1,%1 # check zero', ep^.t2);
            wrtins(' jz 2f # skip zero');
            wrtins(' movsd real_int_min(%rip),%1 # load minimum int val', ep^.t1);
            wrtins(' cmplesd %1,%2 # compare real greater or equal', ep^.l^.r1, ep^.t1);
            wrtins(' movq %1,%2 # move result to temp', ep^.t1, ep^.t2);
            wrtins(' orq %1,%1 # check zero', ep^.t2);
            wrtins(' jnz 1f # skip not zero');
            wrtins('2:');
            wrtins(' leaq modnam(%rip),%1 # load module name', argr(1));
            wrtins(' movq $0,%1 # load line number', sline, argr(2));
            wrtins(' movq $RealArgumentTooLarge,%1 # load error code', argr(3));
            wrtcps(' call psystem_errore # process error');
            wrtins('1:')
          end;
          wrtins(' cvtsd2si %1,%2 # round to integer', ep^.l^.r1, ep^.r1)
        end;

        {chr}
        60: ; { chr is no-op }

        {and,ior,xor}
        43,44,206: begin 
          if dodbgchk then begin
            wrtins(' orq %1,%1 # check signed', ep^.l^.r1);
            wrtins(' jns 1f # skip if not');
            wrtins(' leaq modnam(%rip),%1 # index module name', argr(1));
            wrtins(' movq $0,%1 # get line number', sline, argr(2));
            wrtins(' movq $BooleanOperatorOfNegative,%1 # get error code', argr(3));
            wrtcps(' call psystem_errore # process error');
            wrtins('1:');
            wrtins(' orq %1,%1 # check signed', ep^.r^.r1);
            wrtins(' jns 1f # skip if not');
            wrtins(' leaq modnam(%rip),%1 # index module name', argr(1));
            wrtins(' movq $0,%1 # get line number', sline, argr(2));
            wrtins(' movq $BooleanOperatorOfNegative,%1 # get error code', argr(3));
            wrtcps(' call psystem_errore # process error');
            wrtins('1:');
          end;
          case ep^.op of
            43: wrtins(' andq %1,%2 # and integers', ep^.r^.r1, ep^.l^.r1);
            44: wrtins(' orq %1,%2 # or integers', ep^.r^.r1, ep^.l^.r1);
            206: wrtins(' xorq %1,%2 # xor integers', ep^.r^.r1, ep^.l^.r1)
          end
        end;

        {andu,ioru,xoru}
        268,269,270: begin 
          case ep^.op of
            268: wrtins(' andq %1,%2 # and cardinals', ep^.r^.r1, ep^.l^.r1);
            269: wrtins(' orq %1,%2 # or cardinals', ep^.r^.r1, ep^.l^.r1);
            270: wrtins(' xorq %1,%2 # xor cardinals', ep^.r^.r1, ep^.l^.r1)
          end
        end;

        {dif,int,uni}
        45,46,47: begin
          { the sizes of the left, the right and the result go in a list on
            the stack, which the runtime is given the address of }
          wrtins(' pushq $0 # place size of result', ep^.q2);
          wrtins(' pushq $0 # place size of right', ep^.q1);
          wrtins(' pushq $0 # place size of left', ep^.q);
          { place the sets through the stack, so that no register is lost
            whichever ones they are in }
          wrtins(' pushq %1 # save dest', ep^.x1^.r1);
          wrtins(' pushq %1 # save left', ep^.l^.r1);
          wrtins(' pushq %1 # save right', ep^.r^.r1);
          wrtins(' popq %1 # set right', argr(3));
          wrtins(' popq %1 # set left', argr(2));
          wrtins(' popq %1 # set dest', argr(1));
          wrtins(' movq %rsp,%1 # index sizes', argr(4));
          stkadr := stkadr-3*intsize;
          case ep^.op of
            45: wrtcps(' call psystem_nsetdifl # find set difference');
            46: wrtcps(' call psystem_nsetintl # find set intersection');
            47: wrtcps(' call psystem_nsetunil # find set union');
          end;
          wrtins(' addq $0,%rsp # remove sizes', 3*intsize);
          stkadr := stkadr+3*intsize;
          if ep^.r1 <> rgrax then
            wrtins(' movq %rax,%1 # move dest addr to result', ep^.r1)
        end;

        {inn}
        48: begin
          wrtins(' movq $0,%1 # load size of set', ep^.q, argr(3));
          wrtcps(' call psystem_nsetsin # find set membership');
          if ep^.r1 <> rgrax then
            wrtins(' movq %rax,%1 # move result to target reg', ep^.r1)
        end;

        {mod}
        49: begin 
          wrtins(' cmpq $0,%1 # check zero divide', ep^.r^.r1);
          wrtins(' jg 1f # skip <= 0');
          wrtins(' leaq modnam(%rip),%1 # index module name', argr(1));
          wrtins(' movq $0,%1 # set line number', sline, argr(2));
          wrtins(' movq $InvalidDivisorToMod,%1 # set error code', argr(3));
          wrtcps(' call psystem_errore # process error');
          wrtins('1:');
          wrtins(' xorq %rdx,%rdx # clear upper dividend');
          wrtins(' subq $0,%rax # find sign of dividend', ep^.r^.r1);
          wrtins(' jns 1f # skip positive', ep^.r^.r1);
          wrtins(' decq %rdx # set sign of upper dividend');
          wrtins('1:');
          wrtins(' idivq %1 # divide integer', ep^.r^.r1);
          { ISO 7185 6.7.2.2: i mod j yields 0 <= result < j (j > 0 is ensured
            by the divisor check above). idivq leaves the truncated remainder
            in rdx, negative for a negative dividend, so add the divisor back. }
          wrtins(' testq %rdx,%rdx # ISO mod: remainder sign');
          wrtins(' jns 2f # remainder already non-negative');
          wrtins(' addq %1,%rdx # remainder += divisor', ep^.r^.r1);
          wrtins('2:');
          if ep^.r1 <> rgrdx then
            wrtins(' movq %rdx,%1 # place result', ep^.r1)
        end;

        {dvi}
        53: begin 
          wrtins(' cmpq $0,%1 # check zero divide', ep^.r^.r1);
          wrtins(' jne 1f # skip no overflow');
          wrtins(' leaq modnam(%rip),%1 # index module name', argr(1));
          wrtins(' movq $0,%1 # set line number', sline, argr(2));
          wrtins(' movq $ZeroDivide,%1 # set error code', argr(3));
          wrtcps(' call psystem_errore # process error');
          wrtins('1:');
          wrtins(' xorq %rdx,%rdx # clear upper dividend');
          wrtins(' subq $0,%rax # find sign of dividend', ep^.r^.r1);
          wrtins(' jns 1f # skip positive', ep^.r^.r1);
          wrtins(' decq %rdx # set sign of upper dividend ');
          wrtins('1:');
          wrtins(' idivq %1 # divide integer', ep^.r^.r1);
          if ep^.r1 <> rgrax then
            wrtins(' movq %rax,%1 # move result into place', ep^.r1)
        end;

        {mdu}
        260: begin 
          wrtins(' cmpq $0,%1 # check zero divide', ep^.r^.r1);
          wrtins(' jne 1f # skip not zero');
          wrtins(' leaq modnam(%rip),%1 # index module name', argr(1));
          wrtins(' movq $0,%1 # set line number', sline, argr(2));
          wrtins(' movq $InvalidDivisorToMod,%1 # set error code', argr(3));
          wrtcps(' call psystem_errore # process error');
          wrtins('1:');
          wrtins(' xorq %rdx,%rdx # clear upper dividend');
          wrtins(' divq %1 # divide cardinal', ep^.r^.r1);
          if ep^.r1 <> rgrdx then
            wrtins(' movq %rdx,%1 # place result', ep^.r1)
        end;

        {dvu}
        259: begin 
          wrtins(' cmpq $0,%1 # check zero divide', ep^.r^.r1);
          wrtins(' jne 1f # skip not zero');
          wrtins(' leaq modnam(%rip),%1 # index module name', argr(1));
          wrtins(' movq $0,%1 # set line number', sline, argr(2));
          wrtins(' movq $ZeroDivide,%1 # set error code', argr(3));
          wrtcps(' call psystem_errore # process error');
          wrtins('1:');
          wrtins(' xorq %rdx,%rdx # clear upper dividend');
          wrtins(' divq %1 # divide cardinal', ep^.r^.r1);
          if ep^.r1 <> rgrax then
            wrtins(' movq %rax,%1 # move result into place', ep^.r1)
        end;

        {mpu}
        258: begin
          { the unsigned multiply has the left in rax and its result there
            and in rdx, as the divide, and carries if rdx is not zero }
          wrtins(' mulq %1 # multiply cardinals', ep^.r^.r1);
          if dochkovf then begin
            wrtins(' jnc 1f # skip no overflow');
            wrtins(' leaq modnam(%rip),%1 # index module name', argr(1));
            wrtins(' movq $0,%1 # set line number', sline, argr(2));
            wrtins(' movq $IntegerValueOverflow,%1 # set error code', argr(3));
            wrtcps(' call psystem_errore # process error');
            wrtins('1:')
          end;
          if ep^.r1 <> rgrax then
            wrtins(' movq %rax,%1 # move result into place', ep^.r1)
        end;

        {mpi}
        51: begin
          wrtins(' imulq %1,%2 # multiply integers', ep^.r^.r1, ep^.l^.r1);
          if dochkovf then begin
            wrtins(' jno 1f # skip no overflow');
            wrtins(' leaq modnam(%rip),%1 # index module name', argr(1));
            wrtins(' movq $0,%1 # set line number', sline, argr(2));
            wrtins(' movq $IntegerValueOverflow,%1 # set error code', argr(3));
            wrtcps(' call psystem_errore # process error');
            wrtins('1:')
          end
        end;

        {mpr}
        52: wrtins(' mulsd %1,%2 # multiply reals', ep^.r^.r1, ep^.l^.r1);

        {dvr}
        54: begin
          if dodbgchk then begin
            wrtins(' movsd real_zero(%rip),%1 # load real zero', ep^.t1);
            wrtins(' cmpeqsd %1,%2 # compare real equal', ep^.r^.r1, ep^.t1);
            wrtins(' movq %1,%2 # move result to temp', ep^.t1, ep^.t2);
            wrtins(' orq %1,%1 # check zero', 1, ep^.t2);
            wrtins(' jz 1f # skip not zero', ep^.r^.r1);
            wrtins(' leaq modnam(%rip),%1 # load module name', argr(1));
            wrtins(' movq $0,%1 # load line number', sline, argr(2));
            wrtins(' movq $ZeroDivide,%1 # load error code', argr(3));
            wrtcps(' call psystem_errore # process error');
            wrtins('1:');
          end;
          wrtins(' divsd %1,%2 # divide reals   ', ep^.r^.r1, ep^.l^.r1)
        end;

        {rgs}
        110: begin
          if ep^.x1^.r1 <> argr(3) then
            wrtins(' movq %1,%2 # set destination', ep^.x1^.r1, argr(3));
          wrtins(' movq $0,%1 # load size of set', ep^.q, argr(4));
          wrtcps(' call psystem_nsetrgs # set range of values');
          if ep^.r1 <> rgrax then
            wrtins(' movq %rax,%1 # move dest addr to result', ep^.r1);
        end;

        { 181-186: reserved (dup retired) }
        181, 182, 183, 184, 185, 186: ;

        {cks}
        187: ;

        {csp}
        15: begin
          { need irregular handling for nwl and dsl }
          if (ep^.q = 39{nwl}) or (ep^.q = 40{dsl}) then callnwldsl(ep)
          else callsp(ep, sfptab[ep^.q].sptable, sfptab[ep^.q].spfunc)
        end;

        {sfr}
        245:
          if ep^.lb <> nil then begin
            if dodbgchk then begin
              wrtins(' movq %rsp,%rax # copy stack pointer');
              wrtins(' subq $s,%rax # set new stack depth', ep^.lb^);
              wrtins('1:');
              wrtins(' cmpq %rax,%rsp # check done');
              wrtins(' jbe 2f # skip if below stack');
              wrtins(' pushq $0 # clear stack'); 
              wrtins(' jmp 1b # loop');
              wrtins('2:')
            end else
              wrtins(' subq $s,%rsp # set new stack depth', ep^.lb^);
          end;

        {cup,cuf}
        12, 246: begin
          { 16-byte alignment for user calls. The Windows convention adds 32
            bytes of caller shadow space, which is alignment neutral. }
          callalnsysv := false;
          if ep^.op = 246{cuf} then ls := ep^.q3 else ls := 0;
          if windows then ps := cmpparmspcw(ep^.pl)
          else ps := cmpparmspc(ep^.pl);
          if (stkadr - ls - ps) mod 16 <> 0 then begin
            wrtins(' subq $0,%rsp # align for user call', ptrsize);
            stkadr := stkadr - ptrsize;
            callalnsysv := true
          end;
          genexp(ep^.sl); { process sfr start link }
          { The SFR is now on the stack. Track it, so that calls made while
            the parameters are evaluated (a function nested in this call's
            parameter list) see it and align correctly. Without this the
            nested call reaches its callee 8 bytes off 16-byte alignment,
            which faults in C code that uses aligned SSE stores (#624). }
          stkadr := stkadr - ls;
          stkadrs := stkadr; { save stack track here }
          if windows then begin
            pshparwin(ep^.pl); { eval 1-4 l-r, stack 5+ r-l }
            wrtins(' subq $0,%rsp # allocate shadow space', shadowsize)
          end else
            pshparsysv(ep^.pl); { eval 1-6 l-r, stack 7+ r-l }
          { the static link: our frame base, from which the routine called
            builds its display. r10 is the static chain register, which no
            argument uses, so a C routine called this way ignores it. }
          wrtins(' movq %rbp,%r10 # pass static link');
          { a set or structure result: the area is on our stack above the
            overflow parameters; its address goes where the routine's
            prologue looks for it, in the frame the static link names }
          if (ep^.op = 246{cuf}) and (ep^.rc in [2, 3]) and not windows then begin
            wrtins(' leaq ^0(%rsp),%rax # result frame', ps);
            wrtins(' movq %rax,^0(%r10) # pass it', sfoslot)
          end;
          if ep^.blk <> nil then begin
            write(prr, ' ':opcspc, 'call'); lftjst(parspc-(4+opcspc)); fl := parspc;
            wrtblks(ep^.blk^.parent, true, fl); wrtblksht(ep^.blk, fl);
            lftjst(cmtspc-fl); writeln(prr, '# call user procedure')
          end else begin
            write(prr, ' ':opcspc, 'call'); lftjst(parspc-(4+opcspc)); fl := parspc;
            wrtextnam(prr, ep^.fn, fl);
            lftjst(cmtspc-fl); writeln(prr, '# call user procedure');
            defext(ep^.fn)
          end;
          { remove overflow parameters pushed by caller, and shadow space }
          if windows then
            wrtins(' addq $0,%rsp # remove shadow space and parameters',
                   shadowsize+ps)
          else if ps > 0 then
            wrtins(' addq $0,%rsp # remove overflow parameters', ps);
          if ep^.op = 246{cuf} then begin
            if ep^.rc = 1 then begin
              if ep^.r1 <> rgxmm0 then
                wrtins(' movq %xmm0,%1 # place result', ep^.r1)
            end else if ep^.rc = 2 then begin { set result on stack, sfs handles copy }
                wrtins(' movq %rsp,%1 # capture set result address', ep^.r1)
            end else if ep^.rc = 3 then begin { move structure from stack to temp }
                wrtins(' movq %rsp,%rsi # index structure on stack');
                wrtins(' leaq ^-@s^0(%rbp),%rdi # load temp destination', ep^.r1a, lclspc^);
                wrtins(' movq $0,%rcx # load size', ep^.q2, lclspc^);
                defrun(rgrdi, rgrcx);
                wrtins(' repnz # move');
                wrtins(' movsb');
                wrtins(' addq $0,%rsp # remove structure from stack', ep^.q3);
                wrtins(' leaq ^-@s^0(%rbp),%1 # reindex temp', ep^.r1a, ep^.r1, lclspc^)                
            end else begin
              if ep^.r1 <> rgrax then
                wrtins(' movq %rax,%1 # place result', ep^.r1);
            end;
            { the result is loaded from the register pad by reti/retr,
              not popped from SFR. Remove the SFR space that was
              allocated by sfr. }
            if ep^.rc <> 2 then
                if ep^.rc <> 3 then
                  if ep^.sl <> nil then
                    if ep^.sl^.lb <> nil then
                      wrtins(' addq $s,%rsp # remove SFR', ep^.sl^.lb^)
          end;
          stkadr := stkadrs; { restore stack position }
          { the SFR was removed above (result in register, or structure moved
            to its temp); a set result stays on the stack in the SFR }
          if ep^.rc <> 2 then stkadr := stkadr + ls;
          if callalnsysv then begin
            wrtins(' addq $0,%rsp # remove call alignment', ptrsize);
            stkadr := stkadr + ptrsize
          end
        end;

        {cip,cif}
        113,247: begin
          { 16-byte alignment for user calls. The Windows convention adds 32
            bytes of caller shadow space, which is alignment neutral. }
          callalnsysv := false;
          if ep^.op = 247{cif} then ls := ep^.q3 else ls := 0;
          if windows then ps := cmpparmspcw(ep^.pl)
          else ps := cmpparmspc(ep^.pl);
          if (stkadr - ls - ps) mod 16 <> 0 then begin
            wrtins(' subq $0,%rsp # align for user call', ptrsize);
            stkadr := stkadr - ptrsize;
            callalnsysv := true
          end;
          genexp(ep^.sl); { process sfr start link }
          { The SFR is now on the stack. Track it, so that calls made while
            the parameters are evaluated (a function nested in this call's
            parameter list) see it and align correctly. Without this the
            nested call reaches its callee 8 bytes off 16-byte alignment,
            which faults in C code that uses aligned SSE stores (#624). }
          stkadr := stkadr - ls;
          stkadrs := stkadr; { save stack track here }
          if windows then pshparwin(ep^.pl) { eval 1-4 l-r, stack 5+ r-l }
          else pshparsysv(ep^.pl); { eval 1-6 l-r, stack 7+ r-l }
          genexp(ep^.l); { load procedure address }
          if windows then
            wrtins(' subq $0,%rsp # allocate shadow space', shadowsize);
          { the static link is the frame the procedure value carries }
          wrtins(' movq ^0(%1),%r10 # pass static link', 1*ptrsize, ep^.l^.r1);
          if (ep^.op = 247{cif}) and (ep^.rc in [2, 3]) and not windows then begin
            wrtins(' leaq ^0(%rsp),%rax # result frame', ps);
            wrtins(' movq %rax,^0(%r10) # pass it', sfoslot)
          end;
          wrtins(' call *(%1) # call indirect', ep^.l^.r1);
          { remove overflow parameters pushed by caller, and shadow space }
          if windows then
            wrtins(' addq $0,%rsp # remove shadow space and parameters',
                   shadowsize+ps)
          else if ps > 0 then
            wrtins(' addq $0,%rsp # remove overflow parameters', ps);
          if ep^.op = 247{cif} then begin
            if ep^.rc = 1 then begin
              if ep^.r1 <> rgxmm0 then
                wrtins(' movq %xmm0,%1 # place result', ep^.r1)
            end else if ep^.rc = 2 then begin { set result on stack, sfs handles copy }
                wrtins(' movq %rsp,%1 # capture set result address', ep^.r1)
            end else if ep^.rc = 3 then begin { move structure from stack to temp }
                wrtins(' movq %rsp,%rsi # index structure on stack');
                wrtins(' leaq ^-@s^0(%rbp),%rdi # load temp destination', ep^.r1a, lclspc^);
                wrtins(' movq $0,%rcx # load size', ep^.q2, lclspc^);
                defrun(rgrdi, rgrcx);
                wrtins(' repnz # move');
                wrtins(' movsb');
                wrtins(' addq $0,%rsp # remove structure from stack', ep^.q3);
                wrtins(' leaq ^-@s^0(%rbp),%1 # reindex temp', ep^.r1a, ep^.r1, lclspc^) 
            end else begin
              if ep^.r1 <> rgrax then
                wrtins(' movq %rax,%1 # place result', ep^.r1)
            end;
            { remove SFR space for single-word results }
            if ep^.rc <> 2 then
                if ep^.rc <> 3 then
                  if ep^.sl <> nil then
                    if ep^.sl^.lb <> nil then
                      wrtins(' addq $s,%rsp # remove SFR', ep^.sl^.lb^)
          end;
          stkadr := stkadrs; { restore stack position }
          { the SFR was removed above (result in register, or structure moved
            to its temp); a set result stays on the stack in the SFR }
          if ep^.rc <> 2 then stkadr := stkadr + ls;
          if callalnsysv then begin
            wrtins(' addq $0,%rsp # remove call alignment', ptrsize);
            stkadr := stkadr + ptrsize
          end
        end;

        {cuv,cvf}
        27,249: begin
          { 16-byte alignment for virtual calls. The Windows convention adds
            32 bytes of caller shadow space, which is alignment neutral. }
          callalnsysv := false;
          if ep^.op = 249{cvf} then ls := ep^.q3 else ls := 0;
          if windows then ps := cmpparmspcw(ep^.pl)
          else ps := cmpparmspc(ep^.pl);
          if (stkadr - ls - ps) mod 16 <> 0 then begin
            wrtins(' subq $0,%rsp # align for virtual call', ptrsize);
            stkadr := stkadr - ptrsize;
            callalnsysv := true
          end;
          genexp(ep^.sl); { process sfr start link }
          { The SFR is now on the stack. Track it, so that calls made while
            the parameters are evaluated (a function nested in this call's
            parameter list) see it and align correctly. Without this the
            nested call reaches its callee 8 bytes off 16-byte alignment,
            which faults in C code that uses aligned SSE stores (#624). }
          stkadr := stkadr - ls;
          stkadrs := stkadr; { save stack track here }
          if windows then begin
            pshparwin(ep^.pl); { eval 1-4 l-r, stack 5+ r-l }
            wrtins(' subq $0,%rsp # allocate shadow space', shadowsize)
          end else
            pshparsysv(ep^.pl); { eval 1-6 l-r, stack 7+ r-l }
          wrtins(' movq %rbp,%r10 # pass static link');
          if (ep^.op = 249{cvf}) and (ep^.rc in [2, 3]) and not windows then begin
            wrtins(' leaq ^0(%rsp),%rax # result frame', ps);
            wrtins(' movq %rax,^0(%r10) # pass it', sfoslot)
          end;
          if ep^.qs <> nil then wrtins(' call *@s(%rip) # call vectored', ep^.qs^)
          else wrtins(' call *@g(%rip) # call vectored', ep^.q);
          { remove overflow parameters pushed by caller, and shadow space }
          if windows then
            wrtins(' addq $0,%rsp # remove shadow space and parameters',
                   shadowsize+ps)
          else if ps > 0 then
            wrtins(' addq $0,%rsp # remove overflow parameters', ps);
          if ep^.op = 249{cvf} then begin
            if ep^.rc = 1 then begin
              if ep^.r1 <> rgxmm0 then
              wrtins(' movq %xmm0,%1 # place result', ep^.r1)
            end else if ep^.rc = 2 then begin { set result on stack, sfs handles copy }
                wrtins(' movq %rsp,%1 # capture set result address', ep^.r1)
            end else if ep^.rc = 3 then begin { move structure from stack to temp }
                wrtins(' movq %rsp,%rsi # index structure on stack');
                wrtins(' leaq ^-@s^0(%rbp),%rdi # load temp destination', ep^.r1a, lclspc^);
                wrtins(' movq $0,%rcx # load size', ep^.q2, lclspc^);
                defrun(rgrdi, rgrcx);
                wrtins(' repnz # move');
                wrtins(' movsb');
                wrtins(' addq $0,%rsp # remove structure from stack', ep^.q3);
                wrtins(' leaq ^-@s^0(%rbp),%1 # reindex temp', ep^.r1a, ep^.r1, lclspc^)
            end else begin
              if ep^.r1 <> rgrax then
                wrtins(' movq %rax,%1 # place result', ep^.r1);
            end;
            { the result is loaded from the register, not popped from SFR.
              Remove the SFR space that was allocated by sfr. }
            if ep^.rc <> 2 then
                if ep^.rc <> 3 then
                  if ep^.sl <> nil then
                    if ep^.sl^.lb <> nil then
                      wrtins(' addq $s,%rsp # remove SFR', ep^.sl^.lb^)
          end;
          stkadr := stkadrs; { restore stack position }
          { the SFR was removed above (result in register, or structure moved
            to its temp); a set result stays on the stack in the SFR }
          if ep^.rc <> 2 then stkadr := stkadr + ls;
          if callalnsysv then begin
            wrtins(' addq $0,%rsp # remove call alignment', ptrsize);
            stkadr := stkadr + ptrsize
          end
        end;

        {cke}
        188: begin
          wrtins(' movq $0,%1 # start running boolean', ep^.r2);
          wrtins(' xorq %1,%1 # clear temp register', ep^.t1);
          ep2 := ep^.cl; 
          while ep2 <> nil do begin 
            ep2^.r1 := ep^.r1; ep2^.r2 := ep^.r2; ep2^.t1 := ep^.t1; 
            genexp(ep2); ep2 := ep2^.next 
          end;   
          wrtins(' jnz 1f # skip any variant active');
          wrtins(' leaq modnam(%rip),%1 # set module name', argr(1));
          wrtins(' movq $0,%1 # set line number', sline, argr(2));
          wrtins(' movq $VariantNotActive,%1 # set error code', argr(3));
          wrtcps(' call psystem_errore # process error');
          wrtins('1:');
        end;

        {wbs}
        243: begin
          wrtcps(' call psystem_withenter # establish with reference');
        end;

        {cxs}
        211: begin           
          wrtins(' decq %1 # 0 base index', ep^.r^.r1);
          if dodbgchk then begin
            wrtins(' cmpq %1,%2 # check index < length', ep^.l^.r2, ep^.r^.r1);
            wrtins(' jb 1f # skip below');
            wrtins(' leaq modnam(%rip),%1 # load module name', argr(1));
            wrtins(' movq $0,%1 # load line number', sline, argr(2));
            wrtins(' movq $ValueOutOfRange,%1 # load error code', argr(3));
            wrtcps(' call psystem_errore # process error');
            wrtins('1:');
          end;
          { element size is a constant, so scale the index with a three
            operand imul, which writes only its destination. A mul here would
            clobber rdx, which may hold the base (ep^.l^.r1) under a register
            allocation that lands it there (e.g. the Windows convention). }
          wrtins(' imulq $0,%1,%rax # find index*size', ep^.q, ep^.r^.r1);
          wrtins(' addq %rax,%1 # add to base', ep^.l^.r1);
          if ep^.r1 <> ep^.l^.r1 then
            wrtins(' movq %rax,%1 # move to result', ep^.r1)
        end;

        {cxc}
        212:begin
          { ep^.l^.r1: base addr, ep^.l^.r2: template addr, ep^.t1: temp reg}
          wrtins(' decq %1 # 0 base index', ep^.r^.r1);
          if dodbgchk then begin
            wrtins(' cmpq (%1),%2 # check index < length', ep^.l^.r2, ep^.r^.r1);
            wrtins(' jb 1f # skip below ');
            wrtins(' leaq modnam(%rip),%1 # load module name', argr(1));
            wrtins(' movq $0,%1 # load line number', sline, argr(2));
            wrtins(' movq $ValueOutOfRange,%1 # load error code', argr(3));
            wrtcps(' call psystem_errore # process error');
            wrtins('1:        ');
          end;
          { the multiply chain below clobbers rax and rdx; if the base is in
            one of them, hold it in the scratch across the chain }
          if (ep^.l^.r1 = rgrax) or (ep^.l^.r1 = rgrdx) then
            wrtins(' movq %1,%2 # save base across multiply', ep^.l^.r1, ep^.t2);
          { walk the templates from the last level down to the first. mulq
            writes the high half of the product to rdx, so the template
            pointer is held in the scratch, and the template base ends the
            walk (#655) }
          wrtins(' movq $0,%rax # get base element size', ep^.q1);
          wrtins(' leaq ^0(%1),%2 # index last template', (ep^.q-1)*intsize,
                 ep^.l^.r2, ep^.t1);
          wrtins('1:');
          wrtins(' mulq (%1) # add template to size', ep^.t1);
          wrtins(' subq $0,%1 # back one template location', intsize, ep^.t1);
          wrtins(' cmpq %1,%2 # check first template passed', ep^.l^.r2, ep^.t1);
          wrtins(' jne 1b # loop over templates');
          wrtins(' addq $0,%1 # advance template slot', intsize, ep^.l^.r2);
          wrtins(' mulq %1 # find index*size', ep^.r^.r1);
          if (ep^.l^.r1 = rgrax) or (ep^.l^.r1 = rgrdx) then begin
            wrtins(' addq %rax,%1 # add to base', ep^.t2);
            wrtins(' movq %1,%2 # move to result', ep^.t2, ep^.l^.r1)
          end else
            wrtins(' addq %rax,%1 # add to base', ep^.l^.r1);
        end;

        {lft} 
        213: wrtins(' leaq @s(%rip),%1 # index template', q, ep^.r2, ep^.lt^);

        {max} 
        214: begin
          if dodbgchk then begin
            wrtins(' cmpq $0,%1 # chk lvl < 1', 1, ep^.r^.r1);
            wrtins(' jb 2f # skip if below');
            wrtins(' cmpq $0,%1 # compare', ep^.q, ep^.r^.r1);
            wrtins(' jbe 1f # skip if less or equal');
            wrtins('2:');
            wrtins(' leaq modnam(%rip),%1 # load module name', argr(1));
            wrtins(' movq $0,%1 # load line number', sline, argr(2));
            wrtins(' movq $InvalidContainerLevel,%1 # load error code', argr(3));
            wrtcps(' call psystem_errore # process error');
            wrtins('1:')
          end;
          if ep^.q <> 1 then begin
            { the template holds the dimensions first to last: level l is
              entry l-1 }
            wrtins(' movq %1,%2 # get level', ep^.r^.r1, ep^.t1);
            wrtins(' decq %1 # find level-1', ep^.t1);
            wrtins(' salq $3,%1 # *8 (one integer per level)', ep^.t1);
            wrtins(' addq %1,%2 # add to base template', ep^.l^.r2, ep^.t1);
            wrtins(' movq (%1),%2 # add to base template', ep^.t1, ep^.r1)
          end
        end;

        {equv,neqv,lesv,grtv,leqv,geqv} 
        215,216,217,218,219,220: begin
          wrtcps(' call psystem_strcmp # compare strings');
          wrtins(' cmpq $0,%rax # compare -0+ result');
          case ep^.op of
            215{equv}: wrtins(' sete %1l # set equal', ep^.r1);
            216{neqv}: wrtins(' setne %1l # set not equal', ep^.r1);
            220{geqv}: wrtins(' setge %1l # set greater or equal', ep^.r1);
            218{grtv}: wrtins(' setg %1l # set greater', ep^.r1);
            219{leqv}: wrtins(' setle %1l # set less or equal', ep^.r1);
            217{lesv}: wrtins(' setl %1l # set less', ep^.r1);
          end;
          wrtins(' movsx %1l,%1 # sign extend boolean', ep^.r1)
        end;

        {spc} 
        222: begin
          wrtins(' movq (%1),%1 # fetch template length', ep^.l^.r2)
        end;

        {ccs} 
        223: begin
          if ep^.q = 1 then begin
            wrtins(' movq $0,%rax # get base element size', ep^.q1);
            wrtins(' mulq %1 # find base size*len', ep^.l^.r2);
            wrtins(' movq %rax,%1 # move to total length', ep^.t2);
          end else begin
            wrtins(' movq $0,%1 # get # levels', ep^.q, ep^.t1);
            wrtins(' movq $0,%1 # get base element size', ep^.q1, ep^.t2);
            wrtins(' movq %1,%2 # copy template address', ep^.l^.r2, ep^.t3);
            wrtins('1:');
            wrtins(' movq (%1),%rax # get size from template', ep^.t3);
            wrtins(' mulq %1 # multiply by size', ep^.t2);
            wrtins(' movq %rax,%1 # add template to size', ep^.t2);
            wrtins(' addq $0,%1 # next template location', intsize, ep^.t3);
            wrtins(' decq %1 # count down levels', ep^.t1);
            wrtins(' jnz 1b # loop over templates'); 
          end;
          wrtins(' subq %1,%rsp # allocate on stack', ep^.t2);  
          wrtins(' andq $0xfffffffffffffff0,%rsp # align stack');
          wrtins(' movq %1,%rsi # move source', ep^.l^.r1, ep^.t3);
          wrtins(' movq %rsp,%rdi # move dest', ep^.l^.r1, ep^.t3);
          wrtins(' movq %1,%rcx # move source', ep^.t2);
          defcpy(0);
          wrtins(' repnz # move');
          wrtins(' movsb');
          wrtins(' movq %rsp,%1 # index copy', ep^.r1);
          wrtins(' movq %1,%2 # index template', ep^.l^.r2, ep^.r2)
        end;

        {ldp} 
        225: begin
          wrtins(' movq ^0(%1),%2 # get template adr', intsize, ep^.l^.r1, ep^.r2);
          wrtins(' movq (%1),%2 # get data adr', ep^.l^.r1, ep^.r1);
        end;

        {mpc}
        248: ; { registers are all assigned }

        {cpl}
        251: ; { registers are all assigned }

      end;
      for r := rgxmm15 downto rgrax do if r in ep^.rs then begin
        if r in [rgrax..rgr15] then begin
          wrtins(' popq %1 # restore used quad register', r);
          stkadr := stkadr-intsize
        end else begin
          wrtins(' movsd (%rsp),%1 # restore used real register', r);
          wrtins(' addq $0,%rsp # remove from stack', realsize);
          stkadr := stkadr-intsize
        end
      end;
      write(prr, '# generating~: '); dmpety(prr, ep); writeln(prr)
    end
  end;

  { get number of parameters of procedure/function/system call to parameters
    list }
  procedure getparn(ep: expptr; pn: integer);
  var pp: expptr;
  begin
      { pull parameters into list in reverse; pn counts NODES (one per parameter,
        as for user procedure/function calls) }
      while (pn > 0) and (estack <> nil) do
        begin popstk(pp); pp^.next := ep^.pl; ep^.pl := pp; pn := pn-1 end
  end;

  { get system-call parameters into list; pn is a stack-WORD count (sppar). A
    fat-pointer node (insr=2: ldp/mpc) is two words; every other node is one word
    -- using the same insr=2 test as asspar, since call nodes (cuf/cup/cvf) carry
    insr=0 and must not be subtracted by their insr. Counting words this way stops
    exactly at the parameter boundary instead of over-popping a node that belongs
    below (e.g. the store target of a function result). }
  procedure getparc(ep: expptr; pn: integer);
  var pp: expptr;
  begin
      while (pn > 0) and (estack <> nil) do
        begin popstk(pp); pp^.next := ep^.pl; ep^.pl := pp;
              if instab[pp^.op].insr = 2 then pn := pn-2 else pn := pn-1 end
  end;

  { get parameters of procedure/function/system call to parameters list }
  procedure getpar(ep: expptr);
  begin
      ep^.sl := nil;
      { for function overloads, sfr can be on top }
      if estack^.op = 245{sfr} then popstk(ep^.sl); { get sfr start }
      getparn(ep, ep^.pn); { get those parameters into list }
      if ep^.sl = nil then popstk(ep^.sl); { get sfr start }
      if ep^.sl^.op <> 245{sfr} then error('system error');
  end;

  { reverse parameters list }
  procedure revpar(ep: expptr);
  var pl, pp: expptr;
  begin
    pl := nil;
    while ep^.pl <> nil do begin 
      pp := ep^.pl; ep^.pl := ep^.pl^.next;
      pp^.next := pl; pl := pp
    end;
    ep^.pl := pl
  end;

  { reorder last parameter }
  procedure ordpar(ep: expptr);
  var lp, pp: expptr;
  begin
    pp := ep^.pl;
    lp := nil;
    if pp <> nil then 
      while pp^.next <> nil do begin lp := pp; pp := pp^.next end;
    if (pp = nil) or (lp = nil) then error('system error');
    lp^.next := nil;
    pp^.next := ep^.pl;
    ep^.pl := pp
  end;

  { attach tag chk sequence to leaf }
  procedure attach(ep: expptr);
  begin
    if estack <> nil then
      if estack^.op = 188{cke} then popstk(ep^.al)
  end;

  { duplicate subtree }
  procedure duptre(s: expptr; var d: expptr);
  begin
    if s = nil then d := nil else begin { only copy tree components }
      getexp(d); d^ := s^; d^.next := nil; d^.sl := nil; d^.al := nil; 
      d^.pl := nil;
      duptre(s^.l, d^.l); duptre(s^.r, d^.r); duptre(s^.x1, d^.x1);
      duptre(s^.cl, d^.cl)
    end
  end;

  function alflen(var s: alfa): integer;
  var i: alfainx;
  begin
    i := 1; while (i < maxalfa) and (s[i] <> ' ') do i := i+1;
    if s[i] = ' ' then alflen := i-1 else alflen := i
  end;
 
  procedure getlvl(var p: lvltyp);
  var i: integer;
  begin
    getint(i); p := i
  end;

  procedure getadr(var a: address);
  var i: integer;
  begin
    getint(i); a := i
  end;

  procedure parp;
  begin
    getlvl(p)
  end;

  procedure parq;
  begin
    getadr(q)
  end;

  procedure parpq;
  begin
    getlvl(p); getadr(q)
  end;

  procedure parqq;
  begin
    getadr(q); getadr(q1)
  end;

  { evaluate and push the n dimensions of a vector initialize. The last
    dimension is on top of the expression stack. It is pushed last, so the
    list at the top of the stack runs from the last dimension to the first,
    the order psystem_vip, vis and vin read it (#657) }
  procedure pshexps(n: integer);
  var ep: expptr; frereg: regset;
  begin
    if n > 0 then begin
      popstk(ep);
      pshexps(n-1);
      frereg := allreg; assreg(ep, frereg, rgnull, rgnull);
      dmptre(ep); genexp(ep);
      wrtins(' pushq %1 # place on stack', ep^.r1);
      stkadr := stkadr-intsize
    end
  end;

begin { assemble } 
  refer(dmplst); { diagnostics }
  refer(dmptmp);
  refer(parp); { variation not used at present }
  p := 0;  q := 0;  q1 := 0; q2 := 0; q3 := 0; q4 := 0; op := 0;
  { a code strip is entered by call, so its stack starts off the return
    address below alignment }
  if strip then stkadr := -adrsize else stkadr := 0;
  getname(name);
  rlname(name, nrw); { find the instruction of an sreal or lreal form }
  { note this search removes the top instruction from use }
  while (instab[op].instr<>name) and (op < maxins) do op := op+1;
  if op = maxins then error('illegal instruction');
  case op of

    { *** non-terminals *** }

    {lodi,lodx,loda,lodr,lods,lodb,lodc,lda,lodrs}
    0,193,105,106,107,108,109,4,299: begin parpq;
      q1 := -p*ptrsize; getexp(ep); attach(ep); pshstk(ep) 
    end;

    {adi,adr,sbi,sbr,adu,sbu,adsi,sbsi,adsu,sbsu}
    28, 29, 30, 31, 256, 257, 309, 310, 312, 313: begin
      getexp(ep); popstk(ep^.r);
      popstk(ep^.l); pshstk(ep)
    end;

    {lip} 
    120: begin parpq;
      q1 := -p*ptrsize; getexp(ep); pshstk(ep) 
    end;

    { equm,neqm,geqm,grtm,leqm,lesm take a parameter }
    142, 148, 154, 160, 166, 172: begin parq;
      getexp(ep); popstk(ep^.r); popstk(ep^.l); pshstk(ep) 
    end;

    {lao} 
    5: begin skpspc;
      sp := nil;
      if ch = 'l' then labelsearch(def, val, sp, blk) else parq;
      getexp(ep); ep^.fl := sp; attach(ep); pshstk(ep)
    end;

    {lto} 
    234: begin labelsearch(def, val, sp, blk);
      getexp(ep); ep^.qs := sp; ep^.fl := sp; attach(ep); pshstk(ep)
    end;

    {ixa}
    16: begin parq;
      getexp(ep); popstk(ep^.r); popstk(ep^.l); pshstk(ep)
    end;

    {swp}
    118: begin parq;
      popstk(ep); popstk(ep2); pshstk(ep); pshstk(ep2) 
    end;

    {ldoi,ldoa,ldor,ldos,ldob,ldoc,ldox,ltci,ltcr,ltcs,ltcb,ltcc,ltcx,
     ldors,ltcrs}
    1, 65, 66, 67, 68, 69, 194,228,229,230,231,232,233,300,301: begin
      skpspc;
      sp := nil;
      if ch = 'l' then labelsearch(def, val, sp, blk) else parq;
      getexp(ep); ep^.fl := sp; attach(ep); pshstk(ep) 
    end;

    {indi,inda,indr,inds,indb,indc,indx,indrs}
    9, 85, 86, 87, 88, 89, 198, 302: begin parq;
      getexp(ep); attach(ep); popstk(ep^.l); pshstk(ep)
    end;

    {inci,inca,incb,incc,incx,deci,deca,decb,decc,decx}
    10, 90, 93, 94, 201, 57, 103, 104, 202: begin parq; 
      getexp(ep); attach(ep); popstk(ep^.l); pshstk(ep) 
    end;

    {mdc}
    254: begin parq; 
      getexp(ep); attach(ep); popstk(ep^.l); pshstk(ep) 
    end;

    {s2c}
    173: begin parq;
      getexp(ep); popstk(ep^.l); pshstk(ep)
    end;

    {ckvi,ckvb,ckvc,ckvx}
    175, 179, 180, 203: begin parq;
      getexp(ep); pshstk(ep)
    end;

    {cpc}
    177: begin
      getexp(ep); popstk(ep2); popstk(ep3);
      duptre(ep2, ep^.r); duptre(ep3, ep^.l); pshstk(ep3); pshstk(ep2);
      frereg := allreg; assreg(ep, frereg, rgnull, rgnull); 
      dmptre(ep); genexp(ep); deltre(ep)
    end;

    {lpa}
    114: begin getlvl(p); labelsearch(def, val, sp, blk); 
      q1 := -p*ptrsize; getexp(ep); ep^.fn := sp; pshstk(ep);
    end;

    {ldcs,ldci,ldcr,ldcn,ldcb,ldcc}
    7, 123, 124, 125, 126, 127: begin case op of

      123: begin getint(i); 
        getexp(ep); attach(ep); ep^.vi := i; pshstk(ep) 
      end;

      124: begin getreal(r); 
        getexp(ep); attach(ep);
        pshstk(ep); new(cstp); cstp^.ct := creal; 
        cstp^.r := r; realnum := realnum+1; 
        cstp^.realn := realnum; cstp^.next := csttbl; 
        csttbl := cstp; ep^.realn := realnum 
      end;

      125: begin
        getexp(ep); pshstk(ep) 
      end;

      126: begin getint(i); 
        getexp(ep); attach(ep); ep^.vi := i; pshstk(ep) 
      end;

      127: begin
        skpspc;
        if ch in ['0'..'9'] then begin i := 0;
          while ch in ['0'..'9'] do
            begin i := i*10+ord(ch)-ord('0'); getnxt end;
          c := chr(i)
        end else begin
          if ch <> '''' then error('illegal character');
          getnxt;  c := ch;
          getnxt;
          if ch <> '''' then error('illegal character')
        end;
        getexp(ep); attach(ep); ep^.vi := ord(c); pshstk(ep)
      end;

      7: begin skpspc;
        if ch <> '(' then error('ldcs() expected');
        s := [ ];  getnxt; 
        while ch<>')' do
          begin getint(s1); skpspc; s := s + [s1] end;
        getexp(ep); attach(ep); pshstk(ep);
        new(cstp); cstp^.ct := cset; cstp^.s := s;
        setnum := setnum+1; cstp^.setn := setnum;
        cstp^.next := csttbl; csttbl := cstp; ep^.setn := setnum
      end

      end (*case*)
    end;

    {chki,chks,chkb,chkc,ckla,chkx,chku}
    26, 97, 98, 99, 190, 199, 261: begin getint(lb); getint(ub);
      if op = 97 then getsiz(q); { size of set }
      getexp(ep); popstk(ep^.l); 
      pshstk(ep); ep^.vi := lb; ep^.vi2 := ub
    end;

    {chka}
    95: begin getint(lb); getint(ub);
      if lb <> 0 then begin getexp(ep); popstk(ep^.l); pshstk(ep) end
    end;

    {lca}
    56: begin getint(l); skpspc;
      for i := 1 to strlen do str[i] := ' ';
      if ch <> '''' then error('bad string format');
      i := 0;
      repeat
        if eolinp then error('unterminated string');
        getnxt;
        c := ch; dc := ch; { dc = the decoded char (ch is a function, read-only) }
        if (ch = '''') and (chla = '''') then begin getnxt; c := ' '; dc := '''' end
        else if ch = chr(92) then begin { backslash escape (see pcom wresc) }
          getnxt;
          if ch = chr(92) then dc := chr(92) { \\ -> backslash }
          else begin { \$NN -> control char }
            getnxt; { past '$' to first hex digit }
            if ch <= '9' then v := ord(ch)-ord('0') else v := ord(ch)-ord('a')+10;
            getnxt;
            if ch <= '9' then v := v*16+ord(ch)-ord('0')
                          else v := v*16+ord(ch)-ord('a')+10;
            dc := chr(v)
          end;
          c := ' '
        end;
        if c <> '''' then begin
          if i >= strlen then error('string overflow');
          str[i+1] := dc; { accumulate string }
          i := i+1
        end
      until c = '''';
      getexp(ep); attach(ep); pshstk(ep);
      new(cstp); cstp^.ct := cstr; cstp^.str := extract(str, 1, len(str)); 
      cstp^.strl := l; strnum := strnum+1; cstp^.strn := strnum;
      cstp^.next := csttbl; csttbl := cstp; ep^.strn := strnum
    end;

    {grts,less}
    158,170: error('Invalid operand');

    {equs,neqs,geqs,leqs}
    140, 146, 152, 164: begin
      getsiz(q); getsiz(q1); { sizes of the left and the right }
      { reverse order for leqs, and the sizes with it }
      if op = 164 then begin q2 := q; q := q1; q1 := q2 end;
      getexp(ep);
      if op = 164 then begin popstk(ep^.l); popstk(ep^.r) end
      else begin popstk(ep^.r); popstk(ep^.l) end;
      pshstk(ep)
    end;

    {equa,equi,equr,equb,equc}
    17, 137, 138, 139, 141,
    {neqa,neqi,neqr,neqb,neqc}
    18, 143, 144, 145, 147,
    {geqi,geqr,geqb,geqc}
    149, 150, 151, 153,
    {grti,grtr,grtb,grtc}
    20, 155, 156, 157, 159,
    {leqi,leqr,leqb,leqc}
    161, 162, 163, 165,
    {lesi,lesr,lesb,lesc}
    167, 168, 169, 171,
    {grtu,gequ,lesu,lequ}
    264, 265, 266, 267: begin
      getexp(ep); popstk(ep^.r); popstk(ep^.l);
      pshstk(ep)
    end;

    {brk}
    19: ; { unused }

    {ord}
    59, 134, 136, 200: begin
      getexp(ep); popstk(ep^.l); pshstk(ep);
    end;

    {lcp}
    135: begin
      getexp(ep); popstk(ep^.l); pshstk(ep) 
    end;

    {sgs}
    32: begin
      getsiz(q); { size of set }
      getexp(ep); popstk(ep^.r); popstk(ep^.l); pshstk(ep)
    end;

    {flt,fltu,flts}
    33, 262, 307: begin
      getexp(ep); popstk(ep^.l); pshstk(ep) 
    end;

    {flo,flou,flos}
    34, 263, 308: begin
      getexp(ep); popstk(ep2); popstk(ep^.l);
      pshstk(ep); pshstk(ep2)
    end;

    {trc}
    35: begin
      getexp(ep); popstk(ep^.l); pshstk(ep); 
    end;

    {ngi,ngr,nrrs}
    36,37,306: begin
      getexp(ep); popstk(ep^.l); pshstk(ep) 
    end;

    {sqi,sqr}
    38,39: begin
      getexp(ep); popstk(ep^.l); pshstk(ep)
    end;

    {abi,abr}
    40,41: begin
      getexp(ep); popstk(ep^.l); pshstk(ep) 
    end;

    {notb,odd,chr,rnd,noti}
    42,50,60,62,205: begin
      getexp(ep); popstk(ep^.l); pshstk(ep)
    end;

    {inn}
    48: begin
      getsiz(q); { size of set }
      getexp(ep); popstk(ep^.r); popstk(ep^.l); pshstk(ep)
    end;

    {and,ior,xor,mod,mpi,mpr,dvi,dvr,mpu,dvu,mdu,andu,ioru,xoru}
    43,44,49,51,52,53,54,206,258,259,260,268,269,270,
    311{mpsi},314{mpsu}: begin
      getexp(ep); popstk(ep^.r); popstk(ep^.l); pshstk(ep)
    end;

    {dif,int,uni,rgs}
    45,46,47,110: begin
      { rgs has the size of the set, the others the sizes of the left, the
        right and the result }
      getsiz(q); if op <> 110 then begin getsiz(q1); getsiz(q2) end;
      getexp(ep); popstk(ep^.x1); popstk(ep^.r); popstk(ep^.l); pshstk(ep)
    end;

    { 181-186: dup retired (reserved placeholders, see independent.pas) }
    181, 182, 183, 184, 185, 186: ;

    {cks}
    187: begin
      getexp(ep); pshstk(ep)
    end;

    {sfr}
    245: begin labelsearch(def, val, sp, blk);
      getexp(ep); pshstk(ep);
      ep^.lb := nil;
      if (def and (val <> 0)) or not def then ep^.lb := sp
    end;

    {cuf}
    246: begin labelsearch(def, val, sp, blk);
      getadr(q); getadr(q1); getadr(q2); getadr(q3);
      getexp(ep); ep^.fn := sp; ep^.pn := q; ep^.rc := q1; ep^.blk := blk;
      getpar(ep); pshstk(ep)
    end;

    {cif}
    247: begin 
      getadr(q); getadr(q1); getadr(q2); getadr(q3);
      getexp(ep); ep^.pn := q; ep^.rc := q1; popstk(ep^.l); getpar(ep);
      pshstk(ep)
    end;

    {cvf}
    249: begin
      skpspc;
      sp := nil;
      if ch = 'l' then begin
        labelsearch(def, val, sp, blk);
        getadr(q1); getadr(q2); getadr(q3); getadr(q4)
      end else begin getadr(q); getadr(q1); getadr(q2); getadr(q3); getadr(q4) end;
      getexp(ep); ep^.qs := sp; ep^.pn := q1; ep^.rc := q2;
      getpar(ep); pshstk(ep)
    end;

    {cke}
    188: begin
      getexp(ep);
      ep4 := estack;
      while ep4 <> nil do begin
        if estack^.op in [{cks}187,{ckvb}179,{ckvc}180,{ckvi}175,{ckvx}203] then begin
          popstk(ep5); 
          if ep5^.op <> 187 then begin ep5^.next := ep^.cl; ep^.cl := ep5 end
          else putexp(ep5);
          ep4 := estack
        end else ep4 := nil
      end;
      popstk(ep^.l); pshstk(ep)
    end;

    {wbs}
    243: begin
      getexp(ep);
      popstk(ep^.l);
      pshstk(ep)
    end;

    {cxs}
    211: begin parq;
      getexp(ep);
      popstk(ep^.r); popstk(ep^.l);
      pshstk(ep)
    end;

    {cxc}
    212: begin parqq;
      getexp(ep);
      popstk(ep^.r); popstk(ep^.l);
      pshstk(ep)
    end;

    {lft} 
    213: begin labelsearch(def, val, sp, blk);
      getexp(ep);
      popstk(ep^.l); ep^.lt := sp;
      pshstk(ep)
    end;

    {max} 
    214: begin parq;
      getexp(ep);
      popstk(ep^.r); popstk(ep^.l);
      pshstk(ep)
    end;

    {equv,neqv,lesv,grtv,leqv,geqv} 
    215,216,217,218,219,220: begin
      getexp(ep); popstk(ep^.r); popstk(ep^.l); pshstk(ep)
    end;

    {spc} 
    222: begin
      getexp(ep);
      popstk(ep^.l);
      pshstk(ep)
    end;

    {ccs} 
    223: begin parqq;
      getexp(ep);
      popstk(ep^.l);
      pshstk(ep)
    end;

    {ldp} 
    225: begin
      getexp(ep);
      popstk(ep^.l);
      pshstk(ep)
    end;

    {mpc}
    248: begin parqq;
      ep4 := nil; popstk(ep2); i := q;
      while i > 0 do begin
        ep2^.next := ep4;
        ep4 := ep2;
        popstk(ep2);
        i := i-1
      end;
      getexp(ep); popstk(ep3);
      if q1 = 0 then begin ep^.l := ep2; ep^.r := ep3 end
      else begin ep^.l := ep3; ep^.r := ep2 end;
      pshstk(ep);
      while ep4 <> nil do begin ep := ep4; ep4 := ep4^.next; pshstk(ep) end;
    end;

    { cpl }
    251: begin
      getexp(ep);
      popstk(ep2); duptre(ep2, ep3); pshstk(ep2);
      ep^.l := ep3; pshstk(ep)
    end;

    { *** calls can be terminal or non-terminal *** }

    {csp} 
    15: begin skpspc; getname(name);
      while name<>sfptab[q].sptable do begin 
        q := q+1; if q > maxsp then error('std proc/func not found')
      end; 
      getexp(ep); 
      if (ep^.q = 39{nwl}) or (ep^.q = 40{dsl}) then 
        begin getparn(ep, maxint); revpar(ep); ordpar(ep) end
      else getparc(ep, sfptab[q].sppar);
      if sfptab[q].spfunc then pshstk(ep) { non-terminal, stack it }
      else begin { terminal, execute here }
        frereg := allreg; assreg(ep, frereg, rgnull, rgnull);
        dmptre(ep); genexp(ep);
        deltre(ep)
      end
    end;

    { the long instructions: each is done by a system call of the same
      name, with the operands as its parameters }
    271,272,273,274,275,276,277,278,279,280,281,282,283,284,285,
    286,287,288,289,290,291,292,293,294,295,296,297,298: begin
      q := lngspb+(op-lnginsb); op := 15{csp};
      getexp(ep); getparc(ep, sfptab[q].sppar); pshstk(ep)
    end;

    {cuv}
    27: begin 
      skpspc;
      sp := nil;
      if ch = 'l' then begin 
        labelsearch(def, val, sp, blk);
        getadr(q1)
      end else begin getadr(q); getadr(q1) end;
      getexp(ep); ep^.qs := sp; ep^.pn := q1; getpar(ep);
      frereg := allreg; assreg(ep, frereg, rgnull, rgnull); dmptre(ep);
      genexp(ep); deltre(ep)
    end;

    { *** terminals *** }

    {cvbi,cvbx,cvbb,cvbc}
    100, 115, 116, 121,
    {ivti,ivtx,ivtb,ivtc,cta}
    192,101,102,111,191: begin getadr(q); getadr(q1);
      labelsearch(def, val, sp, blk); 
      getexp(ep); ep^.lt := sp; popstk(ep2); popstk(ep3); 
      duptre(ep2, ep^.r); duptre(ep3, ep^.l); pshstk(ep3); pshstk(ep2);
      frereg := allreg; assreg(ep, frereg, rgnull, rgnull); 
      dmptre(ep); genexp(ep); deltre(ep)
    end;

    {cup}
    12: begin labelsearch(def, val, sp, blk); getadr(q1);
      getexp(ep); ep^.fn := sp; ep^.pn := q1; ep^.blk := blk; getpar(ep);
      frereg := allreg; assreg(ep, frereg, rgnull, rgnull); dmptre(ep);
      genexp(ep); deltre(ep);
    end;

    {cip}
    113: begin parq;
      getexp(ep); ep^.pn := q; popstk(ep^.l); getpar(ep);
      frereg := allreg; assreg(ep, frereg, rgnull, rgnull); dmptre(ep);
      genexp(ep); deltre(ep);
    end;

    {rip}
    13: begin skpspc;
      if ch = 'l' then labelsearch(def, val, sp, blk)
      else parq
    end;

    {stri,stra}
    2,70: begin parpq;
      frereg := allreg;
      popstk(ep); attach(ep);
      if (p <> blkstk^.lvl) or inres(p, q) then getreg(r1, frereg); 
      assreg(ep, frereg, rgnull, rgnull); 
      dmptre(ep); genexp(ep);
      writeln(prr, '# generating: ', op:3, ': ', instab[op].instr);
      if inres(p, q) then begin
        resbase(p, q, r1, roff);
        wrtins(' movq %1,^0(%2) # store result qword', roff, ep^.r1, r1);
        defadr('s', intsize, roff, r1)
      end else if p <> blkstk^.lvl then begin
        wrtins(' movq ^0(%rbp),%1 # get display pointer', -p*ptrsize, r1);
        wrtins(' movq %1,@l(%2) # store qword', q, p, ep^.r1, r1);
        deflcl('s', intsize, q, p, r1)
      end else begin
        wrtins(' movq %1,@l(%rbp) # store qword', q, p, ep^.r1);
        deflcl('s', intsize, q, p, rgrbp)
      end;
      deltre(ep)
    end;

    {strx,strb,strc} 
    195,73,74: begin parpq;
      frereg := allreg;
      if (p <> blkstk^.lvl) or inres(p, q) then getreg(r1, frereg);
      popstk(ep); attach(ep); assreg(ep, frereg, rgnull, rgnull); 
      dmptre(ep); genexp(ep);
      writeln(prr, '# generating: ', op:3, ': ', instab[op].instr);
      if inres(p, q) then begin
        resbase(p, q, r1, roff);
        wrtins(' movb %1l,^0(%2) # store result byte', roff, ep^.r1, r1);
        defadr('s', 1, roff, r1)
      end else if p <> blkstk^.lvl then begin
        wrtins(' movq ^0(%rbp),%1 # get display pointer', -p*ptrsize, r1);
        wrtins(' movb %1l,@l(%2) # store byte', q, p, ep^.r1, r1);
        deflcl('s', 1, q, p, r1)
      end else begin
        wrtins(' movb %1l,@l(%rbp) # store byte', q, p, ep^.r1);
        deflcl('s', 1, q, p, rgrbp)
      end;
      deltre(ep)
    end;

    {strr}
    71: begin parpq;
      frereg := allreg;
      if (p <> blkstk^.lvl) or inres(p, q) then getreg(r1, frereg);
      popstk(ep); attach(ep); assreg(ep, frereg, rgnull, rgnull); 
      dmptre(ep); genexp(ep); 
      writeln(prr, '# generating: ', op:3, ': ', instab[op].instr);
      if inres(p, q) then begin
        resbase(p, q, r1, roff);
        wrtins(' movsd %1,^0(%2) # store result real', roff, ep^.r1, r1);
        defadr('s', realsize, roff, r1)
      end else if p <> blkstk^.lvl then begin
        wrtins(' movq ^0(%rbp),%1 # get display pointer', -p*ptrsize, r1);
        wrtins(' movsd %1,@l(%2) # store real', q, p, ep^.r1, r1);
        deflcl('s', realsize, q, p, r1)
      end else begin
        wrtins(' movsd %1,@l(%rbp) # store real', q, p, ep^.r1);
        deflcl('s', realsize, q, p, rgrbp)
      end;
      deltre(ep)
    end;

    {strrs}
    303: begin parpq;
      frereg := allreg;
      if (p <> blkstk^.lvl) or inres(p, q) then getreg(r1, frereg);
      popstk(ep); attach(ep); assreg(ep, frereg, rgnull, rgnull); 
      dmptre(ep); genexp(ep); 
      writeln(prr, '# generating: ', op:3, ': ', instab[op].instr);
      wrtins(' cvtsd2ss %1,%1 # round to sreal', ep^.r1);
      if inres(p, q) then begin
        resbase(p, q, r1, roff);
        wrtins(' movss %1,^0(%2) # store result sreal', roff, ep^.r1, r1);
        defadr('s', srealsize, roff, r1)
      end else if p <> blkstk^.lvl then begin
        wrtins(' movq ^0(%rbp),%1 # get display pointer', -p*ptrsize, r1);
        wrtins(' movss %1,@l(%2) # store sreal', q, p, ep^.r1, r1);
        deflcl('s', srealsize, q, p, r1)
      end else begin
        wrtins(' movss %1,@l(%rbp) # store sreal', q, p, ep^.r1);
        deflcl('s', srealsize, q, p, rgrbp)
      end;
      deltre(ep)
    end;

    {strs}
    72:begin parpq;
      frereg := allreg; popstk(ep); attach(ep); assreg(ep, frereg, rgrsi, rgnull);
      dmptre(ep); genexp(ep);
      writeln(prr, '# generating: ', op:3, ': ', instab[op].instr);
      if inres(p, q) then begin
        resbase(p, q, rgrdi, roff);
        wrtins(' leaq ^0(%rdi),%rdi # index result destination', roff)
      end else begin
        if p <> blkstk^.lvl then
          wrtins(' movq ^0(%rbp),%rdi # get display pointer', -p*ptrsize)
        else
          wrtins(' movq %rbp,%rdi # get display pointer', -p*ptrsize);
        wrtins(' leaq @l(%rdi),%rdi # index destination', q, p)
      end;
      defadr('s', setsize, 0, rgrdi);
      wrtins(' movsq # move set');
      wrtins(' movsq');
      wrtins(' movsq');
      wrtins(' movsq');
      deltre(ep)
    end;

    {sev}
    253: begin parpq;
      frereg := allreg-[rgrax];
      getreg(r1, frereg); 
      writeln(prr, '# generating: ', op:3, ': ', instab[op].instr);
      if windows then begin
        wrtins(' popq %rax # get exception vector'); 
        wrtins(' pushq %rax # replace')
      end else
        wrtcps(' call psystem_curvec # get exception vector');
      if p <> blkstk^.lvl then begin
        wrtins(' movq ^0(%rbp),%1 # get display pointer', -p*ptrsize, r1);
        wrtins(' movq %rax,@l(%1) # store qword', q, p, r1);
        deflcl('s', intsize, q, p, r1)
      end else begin
        wrtins(' movq %rax,@l(%rbp) # store qword', q, p);
        deflcl('s', intsize, q, p, rgrbp)
      end
    end;

    {mst}
    11: begin getlvl(p); labelsearch(def, val, lclspc, blk); 
      labelsearch(def2, val2, sp2, blk);
      if blkstk <> nil then
        if blkstk^.btyp in [btproc, btfunc] then begin
          write(prr, '        .globl   '); wrtblklng(blkstk); writeln(prr);
          if not windows then begin
            write(prr, '        .type    '); wrtblklng(blkstk);
            writeln(prr, ', @function')
          end;
          wrtblklabs(blkstk);
        end;
      if not windows then writeln(prr, '        .cfi_startproc');
      frereg := allreg;
      if p >= 32 then error('Too many nested levels');
      writeln(prr, '# generating: ', op:3, ': ', instab[op].instr);
      wrtins(' pushq $0 # place current ep');
      if not windows then writeln(prr, '        .cfi_adjust_cfa_offset 8');
      wrtins(' pushq $0 # place bottom of stack');
      if not windows then writeln(prr, '        .cfi_adjust_cfa_offset 8');
      wrtins(' pushq $0 # place previous ep');
      if not windows then writeln(prr, '        .cfi_adjust_cfa_offset 8');
      { the frame and its display: what ENTER builds, from the static link
        the caller passes in r10 (its frame base) instead of from rbp. The
        entries of the outer levels are copied from the caller's display,
        then our own base is placed as the entry of this level. A level 1
        routine copies nothing and needs no link. }
      wrtins(' pushq %rbp # save frame pointer');
      wrtins(' movq %rsp,%rbp # set frame');
      if not windows then begin
        writeln(prr, '        .cfi_def_cfa rbp, 40');
        writeln(prr, '        .cfi_offset rbp, -40')
      end;
      for i := 1 to p do
        wrtins(' pushq ^0(%r10) # copy display entry from static link', -i*ptrsize);
      wrtins(' pushq %rbp # place display entry for this level');
      { the result frame pointer the caller left in its frame; the program
        block is entered without a static link and has no result }
      if (p > 0) and not windows then begin
        wrtins(' movq ^0(%r10),%rax # result frame pointer from the caller', sfoslot);
        wrtins(' movq %rax,^0(%rbp) # keep it', resslot)
      end;
      if windows then begin
        { save integer parameter registers to known frame slots.
          The Windows convention has 4 positional parameter slots. Push in
          reverse order so that slot 1 (rcx) ends up at the lowest address,
          giving ascending layout for multi-slot params. }
        wrtins(' pushq %r9 # save int param reg 4');
        wrtins(' pushq %r8 # save int param reg 3');
        wrtins(' pushq %rdx # save int param reg 2');
        wrtins(' pushq %rcx # save int param reg 1');
        wrtins(' pushq %rax # save function result');
        { save float parameter registers to known frame slots }
        wrtins(' subq $0,%rsp # allocate float param save area', 4*realsize);
        wrtins(' movsd %xmm0,^0(%rsp) # save float param reg 1', 3*realsize);
        wrtins(' movsd %xmm1,^0(%rsp) # save float param reg 2', 2*realsize);
        wrtins(' movsd %xmm2,^0(%rsp) # save float param reg 3', 1*realsize);
        wrtins(' movsd %xmm3,^0(%rsp) # save float param reg 4', 0*realsize)
      end else begin
        { save integer parameter registers to known frame slots.
          Push in reverse order so that reg 1 (rdi) ends up at
          the lowest address, giving ascending layout for
          multi-slot params (e.g., container arrays via ldp). }
        wrtins(' pushq %r9 # save int param reg 6');
        wrtins(' pushq %r8 # save int param reg 5');
        wrtins(' pushq %rcx # save int param reg 4');
        wrtins(' pushq %rdx # save int param reg 3');
        wrtins(' pushq %rsi # save int param reg 2');
        wrtins(' pushq %rdi # save int param reg 1');
        wrtins(' pushq %rax # save function result');
        { save float parameter registers to known frame slots }
        wrtins(' subq $0,%rsp # allocate float param save area', 6*realsize);
        wrtins(' movsd %xmm0,^0(%rsp) # save float param reg 1', 5*realsize);
        wrtins(' movsd %xmm1,^0(%rsp) # save float param reg 2', 4*realsize);
        wrtins(' movsd %xmm2,^0(%rsp) # save float param reg 3', 3*realsize);
        wrtins(' movsd %xmm3,^0(%rsp) # save float param reg 4', 2*realsize);
        wrtins(' movsd %xmm4,^0(%rsp) # save float param reg 5', 1*realsize);
        wrtins(' movsd %xmm5,^0(%rsp) # save float param reg 6', 0*realsize)
      end;
      wrtins(' movq %rsp,%rax # copy sp');
      { find sp-locals }
      write(prr, '        subq    $'); write(prr, lclspc^); write(prr, '+');
      write(prr, blkstk^.tmpnam^); writeln(prr, ',%rax # find sp-locals');
      wrtins('1:', lclspc^);
      wrtins(' cmpq %rax,%rsp # check have reached stack');
      wrtins(' je 2f # skip if so');
      wrtins(' pushq $0 # push 0 word for locals');
      wrtins(' jmp 1b # loop', 7);
      wrtins('2:', lclspc^);
      { tell the runtime to keep disposed blocks, as the program starts }
      if defchk and (dochkrpt or donorecpar) and (p = 0) then
        wrtins(' movq $1,psystem_dochkrpt(%rip) # keep disposed blocks');
      if defchk then begin
        { The frame is undefined: its space was used by earlier calls. Then
          the parameters are defined, since the caller found them so: those
          saved from the registers, integer and real, and those past them on
          the stack. The function result lies between the two sets of
          registers, and stays undefined. }
        wrtins(' movq %rbp,%rax # undefined check: find length of frame');
        wrtins(' subq %rsp,%rax');
        wrtins(' pushq %rsp # pass address');
        wrtins(' pushq %rax # pass length');
        wrtins(' call psystem_clrdefs # set undefined');
        defadr('s', 6*intsize, -(p+1)*ptrsize-6*intsize, rgrbp);
        defadr('s', 6*realsize, -(p+1)*ptrsize-7*intsize-6*realsize, rgrbp);
        if blkovf(blkstk) > 0 then
          defadr('s', blkovf(blkstk), ovfbase, rgrbp)
      end;
      if windows then
        wrtins(' movq %rsp,^0(%rbp) # set bottom of stack', marksb);
      { note there is no way to know locals space in advance }
      wrtins(' andq $0xfffffffffffffff0,%rsp # align stack');
      { the non-local goto table and jump buffers, below the aligned frame
        and above the saved registers, so that the epilogue's pops find
        them where they are; armed after the pushes, where the stack is as
        the body leaves it at a label }
      ipjn := 0;
      if not windows then ipjn := ipjcount(p+1);
      if ipjn > 0 then begin
        ipjt := ((8+16*ipjn+15) div 16)*16; { table bytes, rounded }
        ipjs := ipjt+jmpbufsz*ipjn;
        wrtins(' subq $0,%rsp # non-local goto table and jump buffers', ipjs);
        wrtins(' movq %rsp,^0(%rbp) # non-local goto table pointer', ipjslot);
        wrtins(' movq $0,(%rsp) # table entries', ipjn);
        i := 0; ip := ipjpend;
        while ip <> nil do begin
          if ip^.lvl = p+1 then begin
            wrtins(' movq $0,^1(%rsp) # label key', ip^.key, 8+16*i);
            wrtins(' leaq ^0(%rsp),%rax # its jump buffer', ipjt+jmpbufsz*i);
            wrtins(' movq %rax,^0(%rsp)', 16+16*i);
            i := i+1
          end;
          ip := ip^.next
        end
      end;
      if windows then begin
        { save protected registers and keep aligned. The Windows convention
          adds rsi and rdi to the callee saved set. }
        wrtins(' pushq %rbx # save protected registers and keep aligned');
        wrtins(' pushq %r12');
        wrtins(' pushq %r13');
        wrtins(' pushq %r14');
        wrtins(' pushq %r15');
        wrtins(' pushq %rsi');
        wrtins(' pushq %rdi');
        wrtins(' pushq %rdi # second push aligns')
      end else begin
        { save protected registers and keep aligned }
        wrtins(' pushq %rbx # save protected registers and keep aligned');
        wrtins(' pushq %r12');
        wrtins(' pushq %r13');
        wrtins(' pushq %r14');
        wrtins(' pushq %r15');
        wrtins(' pushq %r15 # second push aligns')
      end;
      if ipjn > 0 then begin
        i := 0; ip := ipjpend;
        while ip <> nil do begin
          if ip^.lvl = p+1 then begin
            wrtins(' movq ^0(%rbp),%rax # non-local goto table', ipjslot);
            wrtins(' leaq ^0(%rax),%rdi # jump buffer', ipjt+jmpbufsz*i);
            wrtins(' call psystem_setjmp # arm the non-local goto target');
            wrtins(' testl %eax,%eax # entered by the goto');
            wrtins(' jnz @s # to its label', ip^.name^);
            i := i+1
          end;
          ip := ip^.next
        end
      end;
      tmpoff := -(p+1)*ptrsize;
      tmpspc := 0; { clear temps }
      stkadr := 0;
      inbody := true; strip := false; { routine body starts }
      { note ep is unused at this time }
      botstk;
      { the prologue is now complete (frame established, parameter registers
        spilled to their frame slots); flag the next source line so the
        debugger breaks past the prologue where parameters are valid. }
      prologue_pending := true
    end;

    {mov}
    55: begin parq;
      frereg := allreg; popstk(ep); popstk(ep2); dmptre(ep); dmptre(ep2);
      assreg(ep2, frereg, rgrdi, rgnull); frereg := frereg-[rgrdi];
      assreg(ep, frereg, rgrsi, rgnull);
      genexp(ep2); genexp(ep);
      wrtins(' movq $0,%rcx # load the length of move', q);
      defcpy(q);
      wrtins(' repnz # move/copy');
      wrtins(' movsb');
      deltre(ep); deltre(ep2);
      botstk
    end;

    {dmp}
    117: begin parq;
      { unfortunately case statements can jump to an expected dump }
      if estack <> nil then begin popstk(ep); deltre(ep) end
    end;

    {sroi,sroa,sror,srob,sroc,srox,srors}
    3, 75, 76, 78, 79, 196, 304: begin
      skpspc;
      sp := nil;
      if ch = 'l' then labelsearch(def, val, sp, blk) else parq;
      frereg := allreg;
      popstk(ep); attach(ep); assreg(ep, frereg, rgnull, rgnull); dmptre(ep); 
      genexp(ep);
      writeln(prr, '# generating: ', op:3, ': ', instab[op].instr);
      if (op = 78{srob}) or (op = 79){sroc} or (op = 196){srox} then begin
        if sp <> nil then
          wrtins(' movb %1l,@s(%rip) # store byte to global', ep^.r1, sp^)
        else
          wrtins(' movb %1l,@g(%rip) # store byte to global', q, ep^.r1)
      end else if op = 304{srors} then begin
        wrtins(' cvtsd2ss %1,%1 # round to sreal', ep^.r1);
        if sp <> nil then
          wrtins(' movss %1l,@s(%rip) # store sreal to global', ep^.r1, sp^)
        else
          wrtins(' movss %1l,@g(%rip) # store sreal to global', q, ep^.r1)
      end else if op = 76{sror} then begin
        if sp <> nil then
          wrtins(' movsd %1l,@s(%rip) # store real to global', ep^.r1, sp^)
        else
          wrtins(' movsd %1l,@g(%rip) # store real to global', q, ep^.r1)
      end else begin {sroi, sroa}
        if sp <> nil then
          wrtins(' movq %1,@s(%rip) # store quad to global', q, ep^.r1, sp^)
        else
          wrtins(' movq %1,@g(%rip) # store quad to global', q, ep^.r1)
      end;
      if (op = 78{srob}) or (op = 79){sroc} or (op = 196){srox} then
        defgbl('s', 1, q, sp)
      else if op = 304{srors} then defgbl('s', srealsize, q, sp)
      else defgbl('s', intsize, q, sp);
      deltre(ep)
    end;

    {sros}
    77: begin
      skpspc;
      sp := nil;
      if ch = 'l' then labelsearch(def, val, sp, blk) else parq;
      frereg := allreg;
      popstk(ep); attach(ep); assreg(ep, frereg, rgrsi, rgnull); dmptre(ep);
      genexp(ep);
      writeln(prr, '# generating: ', op:3, ': ', instab[op].instr);
      if sp <> nil then
        wrtins(' leaq @s(%rip),%rdi # index global destination', ep^.r1, sp^)
      else
        wrtins(' leaq @g(%rip),%rdi # index global destination', q, ep^.r1);
      defadr('s', setsize, 0, rgrdi);
      wrtins(' movsq # move');
      wrtins(' movsq');
      wrtins(' movsq');
      wrtins(' movsq');
      deltre(ep)
    end;

    {aps}
    178: begin parq;
      frereg := allreg; popstk(ep2); popstk(ep);
      assreg(ep, frereg, rgrdi, rgrcx); frereg := frereg-[rgrdi, rgrcx];
      assreg(ep2, frereg, rgrsi, rgnull);
      dmptre(ep); genexp(ep);
      dmptre(ep2); genexp(ep2);
      writeln(prr, '# generating: ', op:3, ': ', instab[op].instr);
      wrtins(' movq $0,%rax # get size', q);
      wrtins(' mulq %rcx # find len*size');
      wrtins(' movq %rax,%rcx # place size');
      defcpy(0);
      wrtins(' repnz # move data  ');
      wrtins(' movsb    ');
      dmptre(ep); deltre(ep2); deltre(ep); 
      botstk  
    end; 

    {pck}
    63: begin parqq;
      frereg := allreg; popstk(ep);
      popstk(ep2); popstk(ep3); dmptre(ep3); dmptre(ep2); dmptre(ep);
      if windows then begin
        { 5 C arguments: the unpacked array address (5) is pushed above the
          shadow space with a pad quad to preserve stack parity }
        assreg(ep, frereg, rgr8, rgnull); frereg := frereg-[rgr8];
        assreg(ep2, frereg, rgr9, rgnull); frereg := frereg-[rgr9];
        assreg(ep3, frereg-[rgrcx,rgrdx], rgnull, rgnull);
        genexp(ep); genexp(ep2); genexp(ep3);
        writeln(prr, '# generating: ', op:3, ': ', instab[op].instr);
        wrtins(' subq $0,%rsp # pad stacked arguments', ptrsize);
        wrtins(' pushq %1 # place unpacked array on stack', ep3^.r1);
        wrtins(' movq $0,%rcx # get size of packed array', q);
        wrtins(' movq $0,%rdx # get size of unpacked array', q1);
        wrtins(' subq $0,%rsp # allocate shadow space', shadowsize);
        wrtins(' call psystem_pack # pack the array');
        wrtins(' addq $0,%rsp # remove shadow space and arguments',
               shadowsize+2*intsize)
      end else begin
        assreg(ep, frereg, rgrdx, rgnull); frereg := frereg-[rgrdx];
        assreg(ep2, frereg, rgrcx, rgnull); frereg := frereg-[rgrcx];
        assreg(ep3, frereg, rgr8, rgnull);
        genexp(ep); genexp(ep2); genexp(ep3);
        writeln(prr, '# generating: ', op:3, ': ', instab[op].instr);
        wrtins(' movq $0,%rdi # get size of packed array', q);
        wrtins(' movq $0,%rsi # get size of unpacked array', q1);
        wrtins(' call psystem_pack # pack the array')
      end;
      deltre(ep); deltre(ep2); deltre(ep3);
      botstk
    end;

    {upk}
    64: begin parqq;
      frereg := allreg; popstk(ep);
      popstk(ep2); popstk(ep3); dmptre(ep3); dmptre(ep2); dmptre(ep);
      if windows then begin
        assreg(ep, frereg, rgr8, rgnull); frereg := frereg-[rgr8];
        assreg(ep2, frereg, rgr9, rgnull); frereg := frereg-[rgr9];
        assreg(ep3, frereg-[rgrcx,rgrdx], rgnull, rgnull);
        genexp(ep); genexp(ep2); genexp(ep3);
        writeln(prr, '# generating: ', op:3, ': ', instab[op].instr);
        wrtins(' subq $0,%rsp # pad stacked arguments', ptrsize);
        wrtins(' pushq %1 # place unpacked array on stack', ep3^.r1);
        wrtins(' movq $0,%rcx # load size of packed array', q);
        wrtins(' movq $0,%rdx # load size of unpacked array', q1);
        wrtins(' subq $0,%rsp # allocate shadow space', shadowsize);
        wrtins(' call psystem_unpack # unpack the array');
        wrtins(' addq $0,%rsp # remove shadow space and arguments',
               shadowsize+2*intsize)
      end else begin
        assreg(ep, frereg, rgrdx, rgnull); frereg := frereg-[rgrdx];
        assreg(ep2, frereg, rgrcx, rgnull); frereg := frereg-[rgrcx];
        assreg(ep3, frereg, rgr8, rgnull);
        genexp(ep); genexp(ep2); genexp(ep3);
        writeln(prr, '# generating: ', op:3, ': ', instab[op].instr);
        wrtins(' movq $0,%rdi # load size of packed array', q);
        wrtins(' movq $0,%rsi # load size of unpacked array', q1);
        wrtins(' call psystem_unpack # unpack the array')
      end;
      deltre(ep); deltre(ep2); deltre(ep3);
      botstk
    end;

    {ujp}
    23: begin labelsearch(def, val, sp, blk);
      wrtins(' jmp @s', sp^);
      if estack <> nil then begin { put in unresolved cache }
        getexp(ep); ep^.qs := sp;
        ep^.l := estack; estack := nil; ep^.next := jmpstr; jmpstr := ep;
      end
    end;

    {fjp,tjp}
    24,119: begin labelsearch(def, val, sp, blk);
      frereg := allreg; popstk(ep); 
      assreg(ep, frereg, rgnull, rgnull); dmptre(ep); genexp(ep); 
      writeln(prr, '# generating: ', op:3, ': ', instab[op].instr);
      wrtins(' orb %1l,%1l # move boolean to flags', ep^.r1);
      if op = 24{fjp} then wrtins(' jz @s # go if false', sp^)
      else {tjp} wrtins(' jnz @s # go if true', sp^);
      deltre(ep)
    end;

    {xjp}
    25: begin labelsearch(def, val, sp, blk);
      frereg := allreg; popstk(ep); getreg(r1, frereg);
      assreg(ep, frereg, rgnull, rgnull); 
      dmptre(ep); genexp(ep); 
      writeln(prr, '# generating: ', op:3, ': ', instab[op].instr);
      wrtins(' movq %1,%2 # make factoring copy of index', ep^.r1, r1);
      wrtins(' salq $2,%1 # *4', ep^.r1);
      wrtins(' addq %2,%1 # *5', ep^.r1, r1);
      wrtins(' leaq @s(%rip),%1 # index case jump table', r1, sp^);
      wrtins(' addq %2,%1 # add scaled index to base', ep^.r1, r1);
      wrtins(' jmp *%1', ep^.r1);
      deltre(ep); 
      botstk 
    end;

    {ipj}
    112: begin getlvl(p); labelsearch(def, val, sp, blk);
      writeln(prr, '# generating: ', op:3, ': ', instab[op].instr);
      if windows then begin
        wrtins(' movq ^0(%rbp),%rbp # get frame pointer for target', -p*ptrsize);
        wrtins(' movq ^0(%rbp),%rsp # get stack for target', marksb);
        wrtins(' andq $0xfffffffffffffff0,%rsp # align stack');
        wrtins(' jmp @s # goto jump target', sp^)
      end else begin
        { the frame of the routine that owns the label, through the display,
          and the label's key: the runtime longjmps to the entry its table
          holds for it }
        noteipj(sp, p);
        frereg := allreg;
        wrtins(' movq ^0(%rbp),%rdi # frame of the routine owning the label', -p*ptrsize);
        wrtins(' movq $0,%rsi # label key', labelkey(sp));
        wrtcps(' call psystem_llvm_ipj # non-local goto')
      end;
      botstk 
    end;

    {vbs}
    92: begin parq;
      frereg := allreg; popstk(ep);
      assreg(ep, frereg, argr(1), rgnull); dmptrel(ep, 19); genexp(ep);
      writeln(prr, '# generating: ', op:3, ': ', instab[op].instr);
      wrtins(' movq %1,%2 # set start of variable block', argr(1), argr(2));
      wrtins(' addq $0,%1 # set end of variable block', q-1, argr(2));
      wrtcps(' call psystem_varenter # establish variable reference block');
      deltre(ep);
      botstk
    end;

    {vbe}
    96: begin
      writeln(prr, '# generating: ', op:3, ': ', instab[op].instr);
      wrtcps(' call psystem_varexit # remove variable reference block');
      botstk
    end;

    {ret}
    22: begin
      frereg := allreg;
      wrtins(' ret      ');
      strip := false; { end of code strip }
      botstk
    end;

    {retp,retm}
    14,237: begin parq;
      frereg := allreg;
      inbody := false; { routine body ends }
      writeln(prr, '# generating: ', op:3, ': ', instab[op].instr);
      wrtrestore;
      wrtins(' popq %rcx # get return address');
      wrtins(' addq $0,%rsp # remove caller parameters', 0);
      if op = 237{retm} then
        wrtins(' movq %rsp,%rax # index result in rax');
      wrtins(' pushq %rcx # replace return address');
      wrtins(' ret # return to caller');
      if not windows then writeln(prr, '        .cfi_endproc');
      fnendcnt := fnendcnt+1; blkstk^.fnendlab := fnendcnt;
      writeln(prr, '.Lfnend_', fnendcnt:1, ':');
      write(prr, blkstk^.tmpnam^); writeln(prr, ' = ', tmpspc:1);
      botstk; deltmp
    end;

    {reti,reta,retx,retc,retb}
    128,132,204,130,131: begin parq;
      frereg := allreg;
      inbody := false; { routine body ends }
      writeln(prr, '# generating: ', op:3, ': ', instab[op].instr);
      { load function result from register pad before frame teardown }
      if windows then
        wrtins(' movq ^0(%rbp),%rax # load function result',
               -(blkstk^.lvl*ptrsize + 5*ptrsize))
      else
        wrtins(' movq ^0(%rbp),%rax # load function result',
               -(blkstk^.lvl*ptrsize + 7*ptrsize));
      { a function that ends without assigning its result is an error }
      if op in [204{retx},130{retc},131{retb}] then
        defadr('c', 1, -(blkstk^.lvl*ptrsize + 7*ptrsize), rgrbp)
      else defadr('c', intsize, -(blkstk^.lvl*ptrsize + 7*ptrsize), rgrbp);
      if op in [204{retx},130{retc},131{retb}] then
        wrtins(' andq $0,%rax # mask byte result', 255);
      wrtrestore;
      wrtins(' popq %rcx # get return address');
      wrtins(' addq $0,%rsp # remove caller parameters', 0);
      wrtins(' pushq %rcx # replace return address');
      wrtins(' ret # return to caller');
      if not windows then writeln(prr, '        .cfi_endproc');
      fnendcnt := fnendcnt+1; blkstk^.fnendlab := fnendcnt;
      writeln(prr, '.Lfnend_', fnendcnt:1, ':');
      write(prr, blkstk^.tmpnam^); writeln(prr, ' = ', tmpspc:1);
      botstk; deltmp
    end;

    {retr}
    129: begin parq;
      frereg := allreg;
      inbody := false; { routine body ends }
      writeln(prr, '# generating: ', op:3, ': ', instab[op].instr);
      { load function result from register pad before frame teardown }
      if windows then
        wrtins(' movsd ^0(%rbp),%xmm0 # load float result',
               -(blkstk^.lvl*ptrsize + 5*ptrsize))
      else
        wrtins(' movsd ^0(%rbp),%xmm0 # load float result',
               -(blkstk^.lvl*ptrsize + 7*ptrsize));
      defadr('c', realsize, -(blkstk^.lvl*ptrsize + 7*ptrsize), rgrbp);
      { restore protected registers }
      wrtrestore;
      wrtins(' popq %rcx # get return address');
      wrtins(' addq $0,%rsp # remove caller parameters', 0);
      wrtins(' pushq %rcx # restore return address');
      wrtins(' ret # return to caller');
      if not windows then writeln(prr, '        .cfi_endproc');
      fnendcnt := fnendcnt+1; blkstk^.fnendlab := fnendcnt;
      writeln(prr, '.Lfnend_', fnendcnt:1, ':');
      write(prr, blkstk^.tmpnam^); writeln(prr, ' = ', tmpspc:1);
      botstk; deltmp
    end;

    {rets}
    236: begin parq;
      frereg := allreg;
      inbody := false; { routine body ends }
      writeln(prr, '# generating: ', op:3, ': ', instab[op].instr);
      { restore protected registers }
      wrtrestore;
      wrtins(' popq %rcx # get return address');
      wrtins(' addq $0,%rsp # remove caller parameters', 0);
      wrtins(' pushq %rcx # restore return address');
      wrtins(' ret # return to caller');
      if not windows then writeln(prr, '        .cfi_endproc');
      fnendcnt := fnendcnt+1; blkstk^.fnendlab := fnendcnt;
      writeln(prr, '.Lfnend_', fnendcnt:1, ':');
      write(prr, blkstk^.tmpnam^); writeln(prr, ' = ', tmpspc:1);
      botstk; deltmp
    end;

    {stoi,stoa,stor,stob,stoc,stox,stors}
    6, 80, 81, 83, 84, 197, 305: begin
      frereg := allreg; popstk(ep2); popstk(ep); attach(ep);
      getreg(ep^.r1, frereg);
      assreg(ep, frereg, ep^.r1, rgnull);
      assreg(ep2, frereg, rgnull,  rgnull);
      dmptre(ep); dmptre(ep2);
      genexp(ep); genexp(ep2);
      writeln(prr, '# generating: ', op:3, ': ', instab[op].instr);
      case op of
        6{stoi},80{stoa}: wrtins(' movq %1,(%2) # store quad to address', q, ep2^.r1, ep^.r1);
        81{stor}: wrtins(' movsd %1,(%2) # store real to address', q, ep2^.r1, ep^.r1);
        305{stors}: begin
          wrtins(' cvtsd2ss %1,%1 # round to sreal', ep2^.r1);
          wrtins(' movss %1,(%2) # store sreal to address', q, ep2^.r1, ep^.r1)
        end;
        83{stob},84{stoc},197{stox}:
          wrtins(' movb %1l,(%2) # store byte to address', q, ep2^.r1, ep^.r1)
      end;
      if op = 305{stors} then defadr('s', srealsize, 0, ep^.r1)
      else if op in [83{stob},84{stoc},197{stox}] then defadr('s', 1, 0, ep^.r1)
      else defadr('s', intsize, 0, ep^.r1);
      deltre(ep); deltre(ep2)
    end;

    {stos}
    82: begin
      frereg := allreg; popstk(ep2); popstk(ep); attach(ep);
      assreg(ep, frereg, rgrdi, rgnull); frereg := frereg-[rgrdi];
      assreg(ep2, frereg, rgrsi,  rgnull);
      dmptre(ep); dmptre(ep2);
      genexp(ep); genexp(ep2);
      writeln(prr, '# generating: ', op:3, ': ', instab[op].instr);
      defadr('s', setsize, 0, rgrdi);
      wrtins(' movsq # store set to address');
      wrtins(' movsq');
      wrtins(' movsq');
      wrtins(' movsq');
      deltre(ep); deltre(ep2)
    end;

    {stom}
    235: begin parqq; 
      frereg := allreg; popstk(ep2); popstk(ep); attach(ep);
      assreg(ep, frereg, rgrdi, rgnull); frereg := frereg-[rgrdi];
      assreg(ep2, frereg, rgrsi,  rgnull);
      dmptre(ep); dmptre(ep2);
      genexp(ep); genexp(ep2);
      writeln(prr, '# generating: ', op:3, ': ', instab[op].instr);
      wrtins(' movq $0,%rcx # set length', q);
      defrun(rgrdi, rgrcx);
      wrtins(' repnz # move structure to address');
      wrtins(' movsb');
      puttmp(ep2^.r1a);
      deltre(ep); deltre(ep2)
    end;

    {stp}
    58: ; { unused }

    {inv} { a no-op in pgen, but for undefined checking }
    189: begin 
      frereg := allreg; popstk(ep);
      if defchk then begin
        { set the location undefined. As in the interpreters, it is the first
          location that is set, which is enough for any load of it to fail. }
        assreg(ep, frereg, rgnull, rgnull); dmptre(ep); genexp(ep);
        writeln(prr, '# generating: ', op:3, ': ', instab[op].instr);
        defadr('u', 1, 0, ep^.r1)
      end else dmptre(ep);
      deltre(ep); 
      botstk
    end;

    61 {ujc}: begin
      writeln(prr, '# generating: ', op:3, ': ', instab[op].instr);
      { A case table entry must be exactly as long as a plain jump (5 bytes)
        for the xjp table math to work out. psystem_caseerror is an assembly
        intermediate that exists for exactly this: it aligns its own stack,
        arranges the convention's arguments and never returns, so the call is
        NOT shadow-space wrapped (wrtcps would stretch the entry). }
      wrtins(' call psystem_caseerror');
      botstk
    end;

    {cjp}
    8: begin getadr(q); getadr(q1); labelsearch(def, val, sp, blk); 
      frereg := allreg; popstk(ep); 
      assreg(ep, frereg, rgnull, rgnull);
      dmptre(ep); genexp(ep);
      writeln(prr, '# generating: ', op:3, ': ', instab[op].instr);
      wrtins(' cmpq $0,%1 # check against low bound', q, ep^.r1);
      wrtins(' jl 1f # skip if lower');
      wrtins(' cmpq $0,%1 # check against high bound', q1, ep^.r1);
      wrtins(' jle @s # if less or equal, jump to target', sp^);
      wrtins('1:');
      pshstk(ep)
    end;

    {wbe}
    244: begin
      frereg := allreg;
      writeln(prr, '# generating: ', op:3, ': ', instab[op].instr);
      wrtcps(' call psystem_withexit # remove last with');
      botstk
    end;

    {vip}
    133: begin parqq;
      frereg := allreg;
      popstk(ep);
      writeln(prr, '# generating: ', op:3, ': ', instab[op].instr);
      pshexps(q);
      assreg(ep, frereg, argr(3), rgnull); dmptre(ep); genexp(ep);
      wrtins(' movq $0,%1 # load # levels', q, argr(1));
      wrtins(' movq $0,%1 # base element size', q1, argr(2));
      wrtins(' movq %rsp,%1 # load array dimension list', argr(4));
      wrtcps(' call psystem_vip # fill template and allocate variable');
      wrtins(' addq $0,%rsp # dump dimensions from stack', q*intsize);
      stkadr := stkadr+q*intsize;
      deltre(ep);
      botstk
    end;

    {vis}
    122: begin parqq;
      frereg := allreg;
      popstk(ep);
      writeln(prr, '# generating: ', op:3, ': ', instab[op].instr);
      pshexps(q);
      assreg(ep, frereg, argr(3), rgnull); dmptre(ep); genexp(ep);
      wrtins(' movq $0,%1 # index level', q, argr(1));
      wrtins(' movq $0,%1 # base element size', q1, argr(2));
      wrtins(' movq %rsp,%1 # load array dimension list', argr(4));
      wrtins(' pushq %1 # save variable address', argr(3));
      stkadr := stkadr-intsize;
      wrtcps(' call psystem_vis # fill template and allocate variable');
      wrtins(' popq %1 # restore variable address', argr(3));
      wrtins(' addq $0,%rsp # dump dimensions from stack', q*intsize);
      stkadr := stkadr+intsize+q*intsize;
      wrtins(' popq %rbx # get return address');
      wrtins(' subq %rax,%rsp # allocate vector on stack');
      wrtins(' movq %rsp,(%1) # set variable address', argr(3));
      wrtins(' andq $0xfffffffffffffff0,%rsp # align stack');
      wrtins(' pushq %rbx # replace return address');
      deltre(ep);
      botstk
    end;

    {vin}
    226: begin parqq;
      frereg := allreg;
      popstk(ep);
      writeln(prr, '# generating: ', op:3, ': ', instab[op].instr);
      pshexps(q);
      assreg(ep, frereg, argr(3), rgnull); dmptre(ep); genexp(ep);
      wrtins(' movq $0,%1 # load # levels', q, argr(1));
      wrtins(' movq $0,%1 # base element size', q1, argr(2));
      wrtins(' movq %rsp,%1 # load array dimension list', argr(4));
      wrtcps(' call psystem_vin # fill template and allocate variable');
      wrtins(' addq $0,%rsp # dump dimensions from stack', q*intsize);
      stkadr := stkadr+q*intsize;
      deltre(ep);
      botstk
    end;

    {suv}
    91: begin labelsearch(def, val, sp, blk); 
      skpspc;
      sp2 := nil;
      if ch = 'l' then labelsearch(def, val, sp2, blk) else getadr(q1); 
      writeln(prr, '# generating: ', op:3, ': ', instab[op].instr);
      wrtins(' leaq @s(%rip),%rax # get new vector address', sp^);

      if sp2 <> nil then wrtins(' movq %rax,@s(%rip) #  place new vector', sp2^)
      else wrtins(' movq %rax,@g(%rip) # place new vector', q1);
      defgbl('s', ptrsize, q1, sp2)
    end;

    {cal}
    21: begin labelsearch(def, val, sp, blk);
      writeln(prr, '# generating: ', op:3, ': ', instab[op].instr);
      wrtins(' call @s # call routine/initializer', sp^);
    end;

    {bge}
    207: begin labelsearch(def, val, sp, blk);
      writeln(prr, '# generating: ', op:3, ': ', instab[op].instr);
      if windows then begin
        wrtins(' pushq psystem_expadr(%rip) # save current exception frame');
        wrtins(' pushq psystem_expstk(%rip)');
        wrtins(' pushq psystem_expmrk(%rip)');          
        wrtins(' pushq $0 # place dummy vector');
        wrtins(' leaq @s(%rip),%rax # place new exception frame', sp^);
        wrtins(' movq %rax,psystem_expadr(%rip)');
        wrtins(' movq %rsp,psystem_expstk(%rip)');
        wrtins(' movq %rbp,psystem_expmrk(%rip)')
      end else begin
        { the exception frame on the stack, linked as the innermost by the
          shim, which keeps that link per thread; then its jump buffer set,
          whose second return is the handler }
        wrtins(' subq $0,%rsp # exception frame', expfrmsz);
        wrtins(' movq %rsp,%rdi # the frame');
        wrtcps(' call psystem_bge # link it as the innermost');
        wrtins(' movq %rsp,%rdi # its jump buffer');
        wrtcps(' call psystem_setjmp # arm it');
        wrtins(' testl %eax,%eax # thrown to');
        wrtins(' jnz @s # to the handler', sp^)
      end;
      botstk
    end;        

    {ede}
    208: begin
      writeln(prr, '# generating: ', op:3, ': ', instab[op].instr);
      if windows then begin
        wrtins(' popq %rax # Dispose vector');
        wrtins(' popq psystem_expmrk(%rip) # restore previous exception frame');
        wrtins(' popq psystem_expstk(%rip)');
        wrtins(' popq psystem_expadr(%rip)')
      end else begin
        wrtcps(' call psystem_ede # unlink the frame');
        wrtins(' addq $0,%rsp # remove exception frame', expfrmsz)
      end;
      botstk
    end;

    {mse}
    209: begin
      writeln(prr, '# generating: ', op:3, ': ', instab[op].instr);
      if windows then begin
        wrtins(' popq %rdx # get error vector');
        wrtins(' popq psystem_expmrk(%rip) # restore previous exception frame');
        wrtins(' popq psystem_expstk(%rip)');
        wrtins(' popq psystem_expadr(%rip)');
        wrtins(' movq psystem_expadr(%rip),%rax');
        wrtins(' orq %rax,%rax');
        wrtins(' jnz 1f # skip if less or equal');
        wrtins('1:');
        wrtins(' leaq modnam(%rip),%1 # load module name', argr(1));
        wrtins(' movq $0,%1 # load line number', sline, argr(2));
        { the error vector rides in rdx, which is argument 3 in the SYS V
          convention; the Windows convention takes it in r8 }
        wrtins(' movq %rdx,%r8 # place error vector argument');
        wrtcps(' call psystem_errorv # process error');
        wrtins(' movq psystem_expmrk(%rip),%rbp # throw to new frame');
        wrtins(' popq psystem_expstk(%rip)');
        wrtins(' popq psystem_expadr(%rip)');
        wrtins(' popq %rax # dump dummy vector for this frame');
        wrtins(' pushq %rdx # set new vector')
      end else begin
        { no handler matched: the shim unlinks the frame and rethrows to
          the enclosing one, or to the master handler; it does not return }
        wrtins(' leaq modnam(%rip),%rdi # load module name');
        wrtins(' movq $0,%rsi # load line number', sline);
        wrtcps(' call psystem_mse # rethrow to the enclosing frame')
      end;
      botstk
    end;

    {apc}
    210: begin parqq;
      frereg := allreg;
      popstk(ep); popstk(ep2);
      if windows then begin
        { 5 C arguments: the template address (5) is pushed above the shadow
          space with a pad quad to preserve stack parity }
        assreg(ep, frereg, rgr8, rgnull); frereg := frereg-[rgr8];
        assreg(ep2, frereg-[rgrcx,rgrdx], rgr9, rgnull);
        writeln(prr, '# generating: ', op:3, ': ', instab[op].instr);
        dmptre(ep2); genexp(ep2);
        dmptre(ep); genexp(ep);
        wrtins(' subq $0,%rsp # pad stacked arguments', ptrsize);
        wrtins(' pushq %1 # place template address on stack', ep2^.r2);
        wrtins(' movq $0,%rcx # load # levels ', q);
        wrtins(' movq $0,%rdx # base element size       ', q1);
        wrtins(' subq $0,%rsp # allocate shadow space', shadowsize);
        wrtins(' call psystem_apc # assign containers   ');
        wrtins(' addq $0,%rsp # remove shadow space and arguments',
               shadowsize+2*intsize)
      end else begin
        assreg(ep, frereg, rgrdx, rgnull); frereg := frereg-[rgrdx];
        assreg(ep2, frereg, rgrcx, rgr8);
        writeln(prr, '# generating: ', op:3, ': ', instab[op].instr);
        dmptre(ep2); genexp(ep2);
        dmptre(ep); genexp(ep);
        wrtins(' movq $0,%rdi # load # levels ', q, r1);
        wrtins(' movq $0,%rsi # base element size       ', q1);
        wrtins(' call psystem_apc # assign containers   ')
      end;
      deltre(ep); deltre(ep2);
      botstk
    end;

    {vdp,vdd}
    221,227: begin
      frereg := allreg;
      popstk(ep);
      assreg(ep, frereg, argr(1), rgnull);
      writeln(prr, '# generating: ', op:3, ': ', instab[op].instr);
      dmptre(ep); genexp(ep);
      wrtins(' movq $0,%1 # load size', 1, argr(2));
      wrtcps(' call psystem_dsp # dispose of vector');
      deltre(ep);
      botstk
    end;

    {scp} 
    224: begin
      frereg := allreg;
      { complex pointer, store address }
      popstk(ep2); popstk(ep);
      getreg(r1, frereg);
      assreg(ep, frereg, r1, rgnull);
      assreg(ep2, frereg, rgnull, rgnull);
      dmptre(ep); dmptre(ep2);
      genexp(ep); genexp(ep2);
      writeln(prr, '# generating: ', op:3, ': ', instab[op].instr);
      wrtins(' movq %1,(%2) # store array address', ep2^.r1, ep^.r1);
      wrtins(' addq $0,%1 # skip to template', intsize, ep^.r1);
      wrtins(' movq %1,(%2) # store template', ep2^.r2, ep^.r1)
    end;

    {ctb} 
    238: begin parqq;
      frereg := allreg;
      popstk(ep);
      frereg := frereg-[rgrdi,rgrsi,rgrcx];
      assreg(ep, frereg, rgnull, rgnull);
      dmptre(ep); genexp(ep);
      writeln(prr, '# generating: ', op:3, ': ', instab[op].instr);
      wrtins(' movq %1,%rdi # index destination', q, ep^.r1);
      wrtins(' movq %rsp,%rsi # index stack data', q);
      wrtins(' movq $0,%rcx # set length', q);
      defrun(rgrdi, rgrcx);
      wrtins(' repnz # copy to buffer');
      wrtins(' movsb    ');
      wrtins(' addq $0,%rsp # remove from stack', q1)
    end;

    {cps}
    176: begin
      getexp(ep); popstk(ep2); popstk(ep3);
      duptre(ep2, ep^.r); duptre(ep3, ep^.l); pshstk(ep3); pshstk(ep2);
      frereg := allreg; assreg(ep, frereg, rgnull, rgnull); 
      dmptre(ep); genexp(ep); deltre(ep)
    end;

    {cpp} 
    239: parqq; { this is a no-op to us }

    {cpr} 
    240: parqq; { this is a no-op to us }

    {sfs}
    252: begin parqq;
      frereg := allreg; popstk(ep2); popstk(ep); attach(ep);
      assreg(ep2, frereg, rgrdi, rgnull); frereg := frereg-[rgrdi];
      assreg(ep, frereg, rgrsi,  rgnull);
      dmptre(ep); dmptre(ep2);
      genexp(ep); genexp(ep2);
      writeln(prr, '# generating: ', op:3, ': ', instab[op].instr);
      wrtins(' movq $0,%rcx # set length', q);
      defrun(rgrdi, rgrcx);
      wrtins(' repnz # move structure to address');
      wrtins(' movsb');
      deltre(ep); deltre(ep2)
    end;

    {*** These instructions are stack arrangers in the interpreter and are ignored here *** }

    {lsa} 
    241: parq;

    {lsp}
    250: ;

  end; (*case*)
  { round the result of an instruction of sreal }
  if nrw then begin 
    op := 306{nrrs}; getexp(ep); popstk(ep^.l); pshstk(ep)
  end

end; (*assemble*)

begin (* main *)

  proginit; { perform independent init }

  inbody := false; strip := false; ipjpend := nil;

  convreq := true; { require a calling convention selection (SYS V/Windows) }

  write('P6 Pascal AMD64/gcc 64 bit code generator vs. ', majorver:1, '.', minorver:1);
  if experiment then write('.x');
  writeln;
  writeln;

  parcmdlin; { parse command line }

  rewrite(prr);

  writeln('Generating program');

  writeln(prr, '#');
  write(prr, '# File generated by P6 Pascal AMD64/gcc 64 bit code generator vs. ', majorver:1, '.', minorver:1);
  if experiment then write(prr, '.x');
  writeln(prr);
  writeln(prr, '#');
  writeln(prr);

  xlate; (* assembles and stores code *)

  if not (amd64_sysv or windows) then error('Calling convention mismatch');
  if amd64_sysv and windows then error('Calling convention mismatch');

  99 : { abort run }

  writeln;
  if errret then writeln('Program generation aborted')
  else writeln('Program generation complete');

  { return 0 on no error, 1 on error }
  seterr(ord(errret));

end.
