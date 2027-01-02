{*******************************************************************************
*                                                                              *
*                           Portable Pascal compiler                           *
*                           ************************                           *
*                                                                              *
*                                 Pascal P6                                    *
*                                                                              *
*                                 ETH May 76                                   *
*                                                                              *
* Authors:                                                                     *
*                                                                              *
*    Urs Ammann                                                                *
*    Kesav Nori                                                                *
*    Christian Jacobi                                                          *
*    K. Jensen                                                                 *
*    N. Wirth                                                                  *
*                                                                              *
* Address:                                                                     *
*                                                                              *
*    Institut Fuer Informatik                                                  *
*    Eidg. Technische Hochschule                                               *
*    CH-8096 Zuerich                                                           *
*                                                                              *
*  This code is fully documented in the book                                   *
*        "Pascal Implementation"                                               *
*   by Steven Pemberton and Martin Daniels                                     *
* published by Ellis Horwood, Chichester, UK                                   *
*         ISBN: 0-13-653-0311                                                  *
*       (also available in Japanese)                                           *
*                                                                              *
* Steven Pemberton, CWI/AA,                                                    *
* Kruislaan 413, 1098 SJ Amsterdam, NL                                         *
* Steven.Pemberton@cwi.nl                                                      *
*                                                                              *
* Adaption from Pascal-P5 to Pascal-P6 by:                                     *
*                                                                              *
*    Scott A. Franco                                                           *
*    samiam@moorecad.com                                                       *
*                                                                              *
* AMD64 code generator for GCC                                                 *
*                                                                              *
* This is the code generator backend for 64 bit AMD64 processor model running  *
* with a gcc code base. It generates GAS (GNU Assembler) source according to   *
* the System V Application Binary Interface, AMD64 Architecture Processor      *
* supplement.                                                                  *
*                                                                              *
* ---------------------------------------------------------------------------- *
*                                                                              *
*                                   LICENSE                                    *
*                                                                              *
* ---------------------------------------------------------------------------- *
*                                                                              *
* This software is unlicensed and exists in the public domain. It has:         *
*                                                                              *
* 1. Been acknowledged as public domain by the author, Niklaus Wirth at ETH    *
*    Zurich.                                                                   *
*                                                                              *
* 2. Has been freely distributed since 1976 with only charges for printing and *
*    shipping costs.                                                           *
*                                                                              *
* 3. Has been used as the basis for many projects, both paid and free, by      *
*    other authors.                                                            *
*                                                                              *
* I, Scott Franco, have extensively expanded the original software. I certify  *
* that all my changes and additions to it are also public domain.              *
*                                                                              *
* I respectfully request that this notice accompany the software even if it is *
* further modified.                                                            *
*                                                                              *
* If you receive a copy of this software without this notice, I suggest you    *
* obtain the original. It has been modified.                                   *
*                                                                              *
*******************************************************************************}

module independent(input,output);

joins services;

uses endian,    { endian mode }
     mpb,       { machine parameter block }
     version,   { current version number }
     parcmd,    { command line parsing }
     registers, { cpu specific registers }
     strings;   { string handling }

const

{ ************************************************************************

Program object sizes and characteristics, sync with pint. These define
the machine specific characteristics of the target.

The configurations are as follows:

type                  #bits 32  #bits 64
===========================================================
integer               32        64
real                  64        64
char                  8         8
boolean               8         8
set                   256       256
pointers              32        64
marks                 32        64
File logical number   8         8

Both endian types are supported. There is no alignment needed, but you
may wish to use alignment to tune the runtime speed.

The machine characteristics dependent on byte accessable machines. This
table is all you should need to adapt to any byte addressable machine.

}

{ internal constants }

maxstr      = maxint;  { maximum size of addressing for program/var }
maxdigh     = 6;       { number of digits in hex representation of maxstr }
maxdigd     = 8;       { number of digits in decimal representation of maxstr }

codemax     = maxstr;  { set size of code store to maximum possible }

maxlabel = 30000;      { total possible labels in intermediate }
resspc   = 0;          { reserve space in heap (if you want) }

{ locations of header files after program block mark, each header
  file is two values, a file number and a single character buffer }
inputoff  = 0;         { 'input' file address }
outputoff = 2;         { 'output' file address }
prdoff    = 4;         { 'prd' file address }
prroff    = 6;         { 'prr' file address }

{ assigned logical channels for header files }
inputfn    = 1;        { 'input' file no. }
outputfn   = 2;        { 'output' file no. }
prdfn      = 3;        { 'prd' file no. }
prrfn      = 4;        { 'prr' file no. }

{ locations of standard exceptions }
exceptionbase                      = 14;
ValueOutOfRange                    = 14;
ArrayLengthMatch                   = 15;
CaseValueNotFound                  = 16;
ZeroDivide                         = 17;
InvalidOperand                     = 18;
NilPointerDereference              = 19;
RealOverflow                       = 20;
RealUnderflow                      = 21;
RealProcessingFault                = 22;
TagValueNotActive                  = 23;
TooManyFiles                       = 24;
FileIsOpen                         = 25;
FileAlreadyNamed                   = 26;
FileNotOpen                        = 27;
FileModeIncorrect                  = 28;
InvalidFieldSpecification          = 29;
InvalidRealNumber                  = 30;
InvalidFractionSpecification       = 31;
InvalidIntegerFormat               = 32;
IntegerValueOverflow               = 33;
InvalidRealFormat                  = 34;
EndOfFile                          = 35;
InvalidFilePosition                = 36;
FilenameTooLong                    = 37;
FileOpenFail                       = 38;
FileSIzeFail                       = 39;
FileCloseFail                      = 40;
FileReadFail                       = 41;
FileWriteFail                      = 42;
FilePositionFail                   = 43;
FileDeleteFail                     = 44;
FileNameChangeFail                 = 45;
SpaceAllocateFail                  = 46;
SpaceReleaseFail                   = 47;
SpaceAllocateNegative              = 48;
CannotPerformSpecial               = 49;
CommandLineTooLong                 = 50;
ReadPastEOF                        = 51;
FileTransferLengthZero             = 52;
FileSizeTooLarge                   = 53;
FilenameEmpty                      = 54;
CannotOpenStandard                 = 55;
TooManyTemporaryFiles              = 56;
InputBufferOverflow                = 57;
TooManyThreads                     = 58;
CannotStartThread                  = 59;
InvalidThreadHandle                = 60;
CannotStopThread                   = 61;
TooManyIntertaskLocks              = 62;
InvalidLockHandle                  = 63;
LockSequenceFail                   = 64;
TooManySignals                     = 65;
CannotCreateSignal                 = 66;
InvalidSignalHandle                = 67;
CannotDeleteSignal                 = 68;
CannotSendSignal                   = 69;
WaitForSignalFail                  = 70;
FieldNotBlank                      = 71;
ReadOnWriteOnlyFile                = 72;
WriteOnReadOnlyFile                = 73;
FileBufferVariableUndefined        = 74;
NondecimalRadixOfNegative          = 75;
InvalidArgumentToLn                = 76;
InvalidArgumentToSqrt              = 77;
CannotResetOrRewriteStandardFile   = 78;
CannotResetWriteOnlyFile           = 79;
CannotRewriteReadOnlyFile          = 80;
SetElementOutOfRange               = 81;
RealArgumentTooLarge               = 82;
BooleanOperatorOfNegative          = 83;
InvalidDivisorToMod                = 84;
PackElementsOutOfBounds            = 85;
UnpackElementsOutOfBounds          = 86;
CannotResetClosedTempFile          = 87;
ReadCharacterMismatch              = 88;
exceptiontop                       = 88;

{ Exceptions that can't be caught.
  Note that these don't have associated exception variables. }

UndefinedLocationAccess            = 89;
FunctionNotImplemented             = 90;
InvalidInISO7185Mode               = 91;
HeapFormatInvalid                  = 92;
DisposeOfUninitalizedPointer       = 93;
DisposeOfNilPointer                = 94;
BadPointerValue                    = 95;
BlockAlreadyFreed                  = 96;
InvalidStandardProcedureOrFunction = 97;
InvalidInstruction                 = 98;
NewDisposeTagsMismatch             = 99;
PCOutOfRange                       = 100;
StoreOverflow                      = 101;
StackBalance                       = 102;
SetInclusion                       = 103;
UninitializedPointer               = 104;
DereferenceOfNilPointer            = 105;
PointerUsedAfterDispose            = 106;
VariantNotActive                   = 107;
InvalidCase                        = 108;
SystemError                        = 109;
ChangeToAllocatedTagfield          = 110;
UnhandledException                 = 111;
ProgramCodeAssertion               = 112;
VarListEmpty                       = 113;
ChangeToVarReferencedVariant       = 114;
DisposeOfVarReferencedBlock        = 115;
VarReferencedFileBufferModified    = 116;
ContainerMismatch                  = 117;
InvalidContainerLevel              = 118;
DisposeOfWithReferencedBlock       = 119;
WithBaseListEmpty                  = 120;
ExternalsNotEnabled                = 121;
privexceptiontop                   = 121;

strlen      = 1000;    { longest string length we can buffer }
maxsp       = 153;     { number of predefined procedures/functions }
maxins      = 315;     { maximum instruction code. Note that there is no
                         limit of a byte here as there is in the
                         interpreters, and the cardinal and long
                         instructions are placed above that. The last
                         entry is never matched. }
lnginsb     = 271;     { first of the long instructions }
lnginst     = 298;     { last of the long instructions }
lngspb      = 124;     { system call of the first long instruction. The
                         system calls for them are in the same order. }
lngspfll    = 149;     { system calls of the long instructions with a real }
lngspflk    = 150;     { result }
maxfil      = 100;     { maximum number of general (temp) files }
maxalfa     = 10;      { maximum number of characters in alfa type }
fillen      = 20000;   { maximum length of filenames }
lablen      = 100000;  { label maximum length }
varsqt      = 10;      { variable string quanta }
maxvartab   = 100;     { variant logical table maximum entries }
parfld      = 24;      { field length for intermediate parameters }
maxtmp      = 20;      { maximum number of template dimensions }
maxflen     = 200;     { maximum filename length }

{ coder parameters }
maxreg      = 1000;    { maximum virtual registers to allocate }
maxphy      = 6;       { maximum physical registers to allocate }
opcspc      = 8;       { tab spacing on assembly code }
parspc      = 16;      { tab spacing to parameters }
cmtspc      = 40;      { tab spacing to comments }

type

{ These equates define the instruction layout. I have choosen a 32 bit
  layout for the instructions defined by (4 bit) digit:

     byte 0:   Instruction code
     byte 1:   P parameter
     byte 2-5: Q parameter

  This means that there are 256 instructions, 256 procedure levels,
  and 2gb of total addressing. This could be 4gb if we get rid of the
  need for negatives. }
lvltyp      = 0..255;     { procedure/function level }
instyp      = 0..maxins;  { instruction }
sctyp       = 0..maxsp;   { system call }
address     = -maxstr..maxstr; { address }

beta        = packed array[1..25] of char; (*error message*)
settype     = set of setlow..sethigh;
alfainx     = 1..maxalfa; { index for alfa type }
alfa        = packed array[alfainx] of char;
byte        = 0..255; { 8-bit byte }
bytfil      = packed file of byte; { untyped file of bytes }
fileno      = 0..maxfil; { logical file number }
filnam      = packed array [1..fillen] of char; { filename strings }
labbuf      = packed array [1..lablen] of char; { label buffer }
strbuf      = packed array [1..strlen] of char;
filext      = packed array [1..4] of char; { filename extension }
ctype = (cstr, creal, cset, ctmp, ctab, cint, cchr, cbol, cvalx, crst,
         csrl);
cstptr = ^cstrec; { pointer to string constant entry table }
cstrec = record 
  next: cstptr; 
  case ct: ctype of
      cstr:  (str: pstring; strl: integer; strn: integer);
      creal: (r:   real; realn: integer);
      { a set constant is a list of base sets: sl is its size in bytes, and
        sx the entry for the members that follow those of this one }
      cset:  (s:   settype; setn: integer; sl: integer; sx: cstptr);
      ctmp:  (ta:  array [1..maxtmp] of integer; tsize: integer; tn: integer);
      ctab:  (tb:  cstptr; csize: integer; cs: pstring; cn: integer);
      cint:  (i:   integer; intn: integer);
      cchr:  (c:   integer; chrn: integer);
      cbol:  (b:   integer; boln: integer);
      cvalx: (x:   integer; valxn: integer);
      crst:  ();
      csrl:  (sr:  real; srn: integer); { sreal }
end;
psymbol     = ^symbol;
symbol      = record
                next:   psymbol; { next list symbol }
                name:   pstring; { name }
                { area type }
                styp:   (stglobal, stlocal, stparam, stfixg, stfixl);
                off:    address; { offset address }
                digest: pstring; { type digest }
              end;
pblock       = ^block;
block        = record
                 next:    pblock; { next list block }
                 incnxt:  pblock; { included blocks list }
                 parent:  pblock; { the parent of this block }
                 name:    pstring; { name of block, including type }
                 bname:   pstring; { name of block, not including type }
                 tmpnam:  pstring; { name of temp allocation space }
                 short:   boolean; { there is a short name }
                 symbols: psymbol; { symbol list for block }
                 { block type }
                 btyp:    (btprog, btmod, btproc, btfunc);
                 en:      integer; { encounter number }
                 lvl:     integer; { level of block }
                 fnendlab: integer; { function end label number for DWARF }
               end;
{ DWARF type deduplication entry }
pdwtyp       = ^dwtyp;
dwtyp        = record
                 next:    pdwtyp;
                 digest:  pstring; { digest string }
                 labnum:  integer; { DWARF label number }
               end;
{ DWARF string table entry }
pdwstr       = ^dwstr;
dwstr        = record
                 next:    pdwstr;
                 s:       pstring; { string content }
                 labnum:  integer; { label number in .debug_str }
               end;
{ DWARF digest parse control }
dwparctl     = record
                 b: pstring; { digest string }
                 l: integer; { length }
                 p: integer; { current position }
               end;
{ external descriptor }
pextdsc      = ^extdsc;
extdsc       = record
                 next:  pextdsc; { next in list }
                 name:  pstring; { full qualified name (module.symbol@type) }
                 etyp:  integer; { external type: 0=external, 1=cexternal, 2=mexternal }
                 conv:  integer; { conversion type: 0=none }
               end;
{ intermediate instruction table }
inspar = array [instyp] of record
  instr: alfa;    { mnemonic instruction codes }
  insr:  integer; { number of stack words in result }
  insf:  boolean  { result is real }
end;
{ standard functions and procedures table }
spfpar = array [sctyp] of record
  sptable : alfa; (*standard functions and procedures*)
  spfunc  : boolean; (*standard function or procedure is function*)
  sppar   : integer (*standard functions and procedures number of
                       parameters*)
end;
labelst  = (entered,defined); (*label situation*)
labelrg  = 0..maxlabel;       (*label range*)
vartabinx = 1..maxvartab;     { variant logical table index }
vartabty = array [vartabinx] of integer; { variant logical table }
labelrec = record
                 val: address;
                 st: labelst;
                 ref: pstring;
                 blk: pblock;
           end;
flabelp = ^flabel;
flabel = record
              next: flabelp;
              val: address;
              ref: pstring
            end;
{ stack and expression tree entries }
expptr = ^expstk;
expstk = record
           sn: integer; { serial number for entry }
           free: boolean; { allocated/free }
           next: expptr; { next entry link }
           op:   instyp; { operator type }
           p:   lvltyp; { p parameter } 
           q, q1, q2, q3, q4: address; { q parameters values }
           qs, qs1, qs2: pstring; { q parameters symbols }
           r1, r2, r3: reg; { result registers }
           t1, t2, t3: reg; { temporary registers }
           r1a, r2a, r3a: address; { set temp tracking addresses }
           t1a, t2a: address;
           l, r: expptr; { right and left links }
           x1: expptr; { extra link }
           pl: expptr; { parameter link for functions }
           sl: expptr; { sfr start link }
           cl: expptr; { cke chain }
           al: expptr; { attachment link }
           strn: integer; { string number }
           realn: integer; { real number }
           setn: integer; { set number }
           vi, vi2: integer; { integer value }
           rs: regset; { push/pop mask }
           fn: pstring; { function call name }
           lb: pstring; { label for sfr }
           lt: pstring; { label for table }
           fl: pstring; { far label (where needed) }
           pn: integer; { number of parameters for procedure/function }
           rc: integer; { return type code 0=integer, 1=real, 2=set }
           blk: pblock; { block called for cup }
           sline: integer; { source line }
           iline: integer; { intermediate line }
         end;
{ temp entries for sets }
tmpptr = ^tmpety;
tmpety = record
  next: tmpptr; { next set temp in line }
  occu: boolean; { occupied status }
  off: address; { stack offset }
  len: address { length }
end;

fixed
{

  Instruction parameters table

  Notes:
  1. Instructions marked with "*" are for internal use only.
     The "*" mark both shows in the listing, and also prevents
     their use in the intermediate file, since only alpha
     characters are allowed as opcode labels.
  2. "---" entries are no longer used, but left here to keep the
     original instruction numbers from P4. They could be safely
     assigned to other instructions if the space is needed.
}
instab: inspar = array
       { memonic       SW RReal }
  record 'lodi      ', 1, false end, { 0 }
  record 'ldoi      ', 1, false end, { 1 }
  record 'stri      ', 0, false end, { 2 }
  record 'sroi      ', 0, false end, { 3 }
  record 'lda       ', 1, false end, { 4 }
  record 'lao       ', 1, false end, { 5 }
  record 'stoi      ', 0, false end, { 6 }
  record 'ldcs      ', 1, false end, { 7 }
  record 'cjp       ', 0, false end, { 8 }
  record 'indi      ', 1, false end, { 9 }
  record 'inci      ', 1, false end, { 10 }
  record 'mst       ', 0, false end, { 11 }
  record 'cup       ', 0, false end, { 12 }
  record 'rip       ', 0, false end, { 13 }
  record 'retp      ', 0, false end, { 14 }
  record 'csp       ', 0, false end, { 15 }
  record 'ixa       ', 1, false end, { 16 }
  record 'equa      ', 1, false end, { 17 }
  record 'neqa      ', 1, false end, { 18 }
  record 'brk*      ', 0, false end, { 19 }
  record 'lnp*      ', 0, false end, { 20 }
  record 'cal       ', 1, false end, { 21 }
  record 'ret       ', 0, false end, { 22 }
  record 'ujp       ', 0, false end, { 23 }
  record 'fjp       ', 0, false end, { 24 }
  record 'xjp       ', 0, false end, { 25 }
  record 'chki      ', 1, false end, { 26 }
  record 'cuv       ', 0, false end, { 27 }
  record 'adi       ', 1, false end, { 28 }
  record 'adr       ', 1, true  end, { 29 }
  record 'sbi       ', 1, false end, { 30 }
  record 'sbr       ', 1, true  end, { 31 }
  record 'sgs       ', 1, false end, { 32 }
  record 'flt       ', 1, true  end, { 33 }
  record 'flo       ', 2, true  end, { 34 }
  record 'trc       ', 1, false end, { 35 }
  record 'ngi       ', 1, false end, { 36 }
  record 'ngr       ', 1, true  end, { 37 }
  record 'sqi       ', 1, false end, { 38 }
  record 'sqr       ', 1, true  end, { 39 }
  record 'abi       ', 1, false end, { 40 }
  record 'abr       ', 1, true  end, { 41 }
  record 'notb      ', 1, false end, { 42 }
  record 'and       ', 1, false end, { 43 }
  record 'ior       ', 1, false end, { 44 }
  record 'dif       ', 1, false end, { 45 }
  record 'int       ', 1, false end, { 46 }
  record 'uni       ', 1, false end, { 47 }
  record 'inn       ', 1, false end, { 48 }
  record 'mod       ', 1, false end, { 49 }
  record 'odd       ', 1, false end, { 50 }
  record 'mpi       ', 1, false end, { 51 }
  record 'mpr       ', 1, true  end, { 52 }
  record 'dvi       ', 1, false end, { 53 }
  record 'dvr       ', 1, true  end, { 54 }
  record 'mov       ', 0, false end, { 55 }
  record 'lca       ', 1, false end, { 56 }
  record 'deci      ', 1, false end, { 57 }
  record 'stp*      ', 0, false end, { 58 }
  record 'ordi      ', 1, false end, { 59 }
  record 'chr       ', 1, false end, { 60 }
  record 'ujc       ', 0, false end, { 61 }
  record 'rnd       ', 1, false end, { 62 }
  record 'pck       ', 0, false end, { 63 }
  record 'upk       ', 0, false end, { 64 }
  record 'ldoa      ', 1, false end, { 65 }
  record 'ldor      ', 1, true  end, { 66 }
  record 'ldos      ', 1, false end, { 67 }
  record 'ldob      ', 1, false end, { 68 }
  record 'ldoc      ', 1, false end, { 69 }
  record 'stra      ', 0, false end, { 70 }
  record 'strr      ', 0, false end, { 71 }
  record 'strs      ', 0, false end, { 72 }
  record 'strb      ', 0, false end, { 73 }
  record 'strc      ', 0, false end, { 74 }
  record 'sroa      ', 0, false end, { 75 }
  record 'sror      ', 0, true  end, { 76 }
  record 'sros      ', 0, false end, { 77 }
  record 'srob      ', 0, false end, { 78 }
  record 'sroc      ', 0, false end, { 79 }
  record 'stoa      ', 0, false end, { 80 }
  record 'stor      ', 0, false end, { 81 }
  record 'stos      ', 0, false end, { 82 }
  record 'stob      ', 0, false end, { 83 }
  record 'stoc      ', 0, false end, { 84 }
  record 'inda      ', 1, false end, { 85 }
  record 'indr      ', 1, true  end, { 86 }
  record 'inds      ', 1, false end, { 87 }
  record 'indb      ', 1, false end, { 88 }
  record 'indc      ', 1, false end, { 89 }
  record 'inca      ', 1, false end, { 90 }
  record 'suv       ', 0, false end, { 91 }
  record 'vbs       ', 0, false end, { 92 }
  record 'incb      ', 1, false end, { 93 }
  record 'incc      ', 1, false end, { 94 }
  record 'chka      ', 1, false end, { 95 }
  record 'vbe       ', 0, false end, { 96 }
  record 'chks      ', 1, false end, { 97 }
  record 'chkb      ', 1, false end, { 98 }
  record 'chkc      ', 1, false end, { 99 }
  record 'cvbi      ', 2, false end, { 100 }
  record 'ivtx      ', 2, false end, { 101 }
  record 'ivtb      ', 2, false end, { 102 }
  record 'decb      ', 1, false end, { 103 }
  record 'decc      ', 1, false end, { 104 }
  record 'loda      ', 1, false end, { 105 }
  record 'lodr      ', 1, true  end, { 106 }
  record 'lods      ', 1, false end, { 107 }
  record 'lodb      ', 1, false end, { 108 }
  record 'lodc      ', 1, false end, { 109 }
  record 'rgs       ', 1, false end, { 110 }
  record 'ivtc      ', 2, false end, { 111 }
  record 'ipj       ', 0, false end, { 112 }
  record 'cip       ', 0, false end, { 113 }
  record 'lpa       ', 2, false end, { 114 }
  record 'cvbx      ', 2, false end, { 115 }
  record 'cvbb      ', 2, false end, { 116 }
  record 'dmp       ', 0, false end, { 117 }
  record 'swp       ', 2, false end, { 118 }
  record 'tjp       ', 0, false end, { 119 }
  record 'lip       ', 2, false end, { 120 }
  record 'cvbc      ', 2, false end, { 121 }
  record 'vis       ', 1, false end, { 122 }
  record 'ldci      ', 1, false end, { 123 }
  record 'ldcr      ', 1, true  end, { 124 }
  record 'ldcn      ', 1, false end, { 125 }
  record 'ldcb      ', 1, false end, { 126 }
  record 'ldcc      ', 1, false end, { 127 }
  record 'reti      ', 1, false end, { 128 }
  record 'retr      ', 1, false end, { 129 }
  record 'retc      ', 1, false end, { 130 }
  record 'retb      ', 1, false end, { 131 }
  record 'reta      ', 1, false end, { 132 }
  record 'vip       ', 0, false end, { 133 }
  record 'ordb      ', 1, false end, { 134 }
  record 'lcp       ', 2, false end, { 135 }
  record 'ordc      ', 1, false end, { 136 }
  record 'equi      ', 1, false end, { 137 }
  record 'equr      ', 1, false end, { 138 }
  record 'equb      ', 1, false end, { 139 }
  record 'equs      ', 1, false end, { 140 }
  record 'equc      ', 1, false end, { 141 }
  record 'equm      ', 1, false end, { 142 }
  record 'neqi      ', 1, false end, { 143 }
  record 'neqr      ', 1, false end, { 144 }
  record 'neqb      ', 1, false end, { 145 }
  record 'neqs      ', 1, false end, { 146 }
  record 'neqc      ', 1, false end, { 147 }
  record 'neqm      ', 1, false end, { 148 }
  record 'geqi      ', 1, false end, { 149 }
  record 'geqr      ', 1, false end, { 150 }
  record 'geqb      ', 1, false end, { 151 }
  record 'geqs      ', 1, false end, { 152 }
  record 'geqc      ', 1, false end, { 153 }
  record 'geqm      ', 1, false end, { 154 }
  record 'grti      ', 1, false end, { 155 }
  record 'grtr      ', 1, false end, { 156 }
  record 'grtb      ', 1, false end, { 157 }
  record 'grts      ', 1, false end, { 158 }
  record 'grtc      ', 1, false end, { 159 }
  record 'grtm      ', 1, false end, { 160 }
  record 'leqi      ', 1, false end, { 161 }
  record 'leqr      ', 1, false end, { 162 }
  record 'leqb      ', 1, false end, { 163 }
  record 'leqs      ', 1, false end, { 164 }
  record 'leqc      ', 1, false end, { 165 }
  record 'leqm      ', 1, false end, { 166 }
  record 'lesi      ', 1, false end, { 167 }
  record 'lesr      ', 1, false end, { 168 }
  record 'lesb      ', 1, false end, { 169 }
  record 'less      ', 1, false end, { 170 }
  record 'lesc      ', 1, false end, { 171 }
  record 'lesm      ', 1, false end, { 172 }
  record 's2c       ', 1, false end, { 173 }
  record 'mrkl*     ', 0, false end, { 174 }
  record 'ckvi      ', 2, false end, { 175 }
  record 'cps       ', 3, false end, { 176 }
  record 'cpc       ', 3, false end, { 177 }
  record 'aps       ', 0, false end, { 178 }
  record 'ckvb      ', 2, false end, { 179 }
  record 'ckvc      ', 2, false end, { 180 }
  record '---       ', 0, false end, { 181 }
  record '---       ', 0, false end, { 182 }
  record '---       ', 0, false end, { 183 }
  record '---       ', 0, false end, { 184 }
  record '---       ', 0, false end, { 185 }
  record '---       ', 0, false end, { 186 }
  record 'cks       ', 2, false end, { 187 }
  record 'cke       ', 0, false end, { 188 }
  record 'inv       ', 0, false end, { 189 }
  record 'ckla      ', 1, false end, { 190 }
  record 'cta       ', 2, false end, { 191 }
  record 'ivti      ', 2, false end, { 192 }
  record 'lodx      ', 1, false end, { 193 }
  record 'ldox      ', 1, false end, { 194 }
  record 'strx      ', 0, false end, { 195 }
  record 'srox      ', 1, false end, { 196 }
  record 'stox      ', 0, false end, { 197 }
  record 'indx      ', 1, false end, { 198 }
  record 'chkx      ', 1, false end, { 199 }
  record 'ordx      ', 1, false end, { 200 }
  record 'incx      ', 1, false end, { 201 }
  record 'decx      ', 1, false end, { 202 }
  record 'ckvx      ', 2, false end, { 203 }
  record 'retx      ', 1, false end, { 204 }
  record 'noti      ', 1, false end, { 205 }
  record 'xor       ', 1, false end, { 206 }
  record 'bge       ', 4, false end, { 207 }
  record 'ede       ', 0, false end, { 208 }
  record 'mse       ', 0, false end, { 209 }
  record 'apc       ', 0, false end, { 210 }
  record 'cxs       ', 1, false end, { 211 }
  record 'cxc       ', 2, false end, { 212 }
  record 'lft       ', 2, false end, { 213 }
  record 'max       ', 1, false end, { 214 }
  record 'equv      ', 1, false end, { 215 }
  record 'neqv      ', 1, false end, { 216 }
  record 'lesv      ', 1, false end, { 217 }
  record 'grtv      ', 1, false end, { 218 }
  record 'leqv      ', 1, false end, { 219 }
  record 'geqv      ', 1, false end, { 220 }
  record 'vdp       ', 0, false end, { 221 }
  record 'spc       ', 2, false end, { 222 }
  record 'ccs       ', 2, false end, { 223 }
  record 'scp       ', 0, false end, { 224 }
  record 'ldp       ', 2, false end, { 225 }
  record 'vin       ', 0, false end, { 226 }
  record 'vdd       ', 0, false end, { 227 }
  { ltc and lto are aliases to ldo and lao instructions }
  record 'ltci      ', 1, false end, { 228 }
  record 'ltcr      ', 1, true  end, { 229 }
  record 'ltcs      ', 1, false end, { 230 }
  record 'ltcb      ', 1, false end, { 231 }
  record 'ltcc      ', 1, false end, { 232 }
  record 'ltcx      ', 1, false end, { 233 }
  record 'lto       ', 1, false end, { 234 }
  record 'stom      ', 0, false end, { 235 }
  record 'rets      ', 1, false end, { 236 }
  record 'retm      ', 1, false end, { 237 }
  record 'ctb       ', 0, false end, { 238 }
  record 'cpp       ', 1, false end, { 239 }
  record 'cpr       ', 1, false end, { 240 }
  record 'lsa       ', 1, false end, { 241 }
  record 'eext*     ', 0, false end, { 242 }
  record 'wbs       ', 1, false end, { 243 }
  record 'wbe       ', 0, false end, { 244 }
  record 'sfr       ', 0, false end, { 245 }
  record 'cuf       ', 0, false end, { 246 }
  record 'cif       ', 0, false end, { 247 }
  record 'mpc       ', 2, false end, { 248 }
  record 'cvf       ', 0, false end, { 249 }
  record 'lsp       ', 2, false end, { 250 }
  record 'cpl       ', 1, false end, { 251 }
  record 'sfs       ', 0, false end, { 252 }
  { sev is an alias for stra in pint. It has meaning to pgen. }
  record 'sev       ', 0, false end, { 253 }
  record 'mdc       ', 1, false end, { 254 }
  record '---       ', 0, false end, { 255 }
  { cardinal instructions }
  record 'adu       ', 1, false end, { 256 }
  record 'sbu       ', 1, false end, { 257 }
  record 'mpu       ', 1, false end, { 258 }
  record 'dvu       ', 1, false end, { 259 }
  record 'mdu       ', 1, false end, { 260 }
  record 'chku      ', 1, false end, { 261 }
  record 'fltu      ', 1, true  end, { 262 }
  record 'flou      ', 2, true  end, { 263 }
  record 'grtu      ', 1, false end, { 264 }
  record 'gequ      ', 1, false end, { 265 }
  record 'lesu      ', 1, false end, { 266 }
  record 'lequ      ', 1, false end, { 267 }
  record 'andu      ', 1, false end, { 268 }
  record 'ioru      ', 1, false end, { 269 }
  record 'xoru      ', 1, false end, { 270 }
  { The long integer and long cardinal instructions. The operands of these
    are the addresses of the longs, and where the result is a long, the
    address of the place for it is the last operand and is the result. They
    are each done by a system call of the same name. }
  record 'adl       ', 1, false end, { 271 }
  record 'sbl       ', 1, false end, { 272 }
  record 'mpl       ', 1, false end, { 273 }
  record 'dvl       ', 1, false end, { 274 }
  record 'mdl       ', 1, false end, { 275 }
  record 'adk       ', 1, false end, { 276 }
  record 'sbk       ', 1, false end, { 277 }
  record 'mpk       ', 1, false end, { 278 }
  record 'dvk       ', 1, false end, { 279 }
  record 'mdk       ', 1, false end, { 280 }
  record 'anl       ', 1, false end, { 281 }
  record 'orl       ', 1, false end, { 282 }
  record 'xrl       ', 1, false end, { 283 }
  record 'ngl       ', 1, false end, { 284 }
  record 'abl       ', 1, false end, { 285 }
  record 'eql       ', 1, false end, { 286 }
  record 'gtl       ', 1, false end, { 287 }
  record 'gtk       ', 1, false end, { 288 }
  record 'sxl       ', 1, false end, { 289 }
  record 'zxl       ', 1, false end, { 290 }
  record 'lti       ', 1, false end, { 291 }
  record 'ltu       ', 1, false end, { 292 }
  record 'kti       ', 1, false end, { 293 }
  record 'ktu       ', 1, false end, { 294 }
  record 'ltk       ', 1, false end, { 295 }
  record 'fll       ', 1, true  end, { 296 }
  record 'flk       ', 1, true  end, { 297 }
  record 'mkl       ', 1, false end, { 298 }
  { The sreal instructions. An sreal is four bytes in store, and is a real
    when loaded. The other sreal and lreal instructions are done as the real
    instruction, see rlname. }
  record 'lodrs     ', 1, true  end, { 299 }
  record 'ldors     ', 1, true  end, { 300 }
  record 'ltcrs     ', 1, true  end, { 301 }
  record 'indrs     ', 1, true  end, { 302 }
  record 'strrs     ', 0, false end, { 303 }
  record 'srors     ', 0, true  end, { 304 }
  record 'stors     ', 0, false end, { 305 }
  record 'nrrs      ', 1, true  end, { 306 }
  record 'flts      ', 1, true  end, { 307 }
  record 'flos      ', 2, true  end, { 308 }
  { The saturated add, subtract and multiply of integer and cardinal. A
    result that would overflow is the limit of the type on that side. }
  record 'adsi      ', 1, false end, { 309 }
  record 'sbsi      ', 1, false end, { 310 }
  record 'mpsi      ', 1, false end, { 311 }
  record 'adsu      ', 1, false end, { 312 }
  record 'sbsu      ', 1, false end, { 313 }
  record 'mpsu      ', 1, false end, { 314 }
  record '---       ', 0, false end { 315 }
end;

{ 

Standard functions and procedures table 

}
sfptab: spfpar = array
   record 'get       ', false, 1  end, { 0 }
   record 'put       ', false, 1  end, { 1 }
   record 'thw       ', false, 1  end, { 2 }
   record 'rln       ', false, 1  end, { 3 }
   record 'new       ', false, 2  end, { 4 }
   record 'wln       ', false, 1  end, { 5 }
   record 'wrs       ', false, 4  end, { 6 }
   record 'eln       ', true,  1  end, { 7 }
   record 'wri       ', false, 3  end, { 8 }
   record 'wrr       ', false, 3  end, { 9 }
   record 'wrc       ', false, 3  end, { 10 }
   record 'rdi       ', false, 2  end, { 11 }
   record 'rdr       ', false, 2  end, { 12 }
   record 'rdc       ', false, 2  end, { 13 }
   record 'sin       ', true,  1  end, { 14 }
   record 'cos       ', true,  1  end, { 15 }
   record 'exp       ', true,  1  end, { 16 }
   record 'log       ', true,  1  end, { 17 }
   record 'sqt       ', true,  1  end, { 18 }
   record 'atn       ', true,  1  end, { 19 }
   record '---       ', false, 1  end, { 20 }
   record 'pag       ', false, 1  end, { 21 }
   record 'rsf       ', false, 1  end, { 22 }
   record 'rwf       ', false, 1  end, { 23 }
   record 'wrb       ', false, 3  end, { 24 }
   record 'wrf       ', false, 4  end, { 25 }
   record 'dsp       ', false, 2  end, { 26 }
   record 'wbf       ', false, 3  end, { 27 }
   record 'wbi       ', false, 2  end, { 28 }
   record 'wbr       ', false, 2  end, { 29 }
   record 'wbc       ', false, 2  end, { 30 }
   record 'wbb       ', false, 2  end, { 31 }
   record 'rbf       ', false, 3  end, { 32 }
   record 'rsb       ', false, 1  end, { 33 }
   record 'rwb       ', false, 1  end, { 34 }
   record 'gbf       ', false, 2  end, { 35 }
   record 'pbf       ', false, 2  end, { 36 }
   record 'rib       ', false, 4  end, { 37 }
   record 'rcb       ', false, 4  end, { 38 }
   record 'nwl       ', false, 3  end, { special } { 39 }
   record 'dsl       ', false, 3  end, { special } { 40 }
   record 'eof       ', true,  1  end, { 41 }
   record 'efb       ', true,  1  end, { 42 }
   record 'fbv       ', false, 1  end, { 43 }
   record 'fvb       ', false, 2  end, { 44 }
   record 'wbx       ', false, 2  end, { 45 }
   record 'asst      ', false, 3  end, { 46 }
   record 'clst      ', false, 1  end, { 47 }
   record 'pos       ', false, 2  end, { 48 }
   record 'upd       ', false, 1  end, { 49 }
   record 'appt      ', false, 1  end, { 50 }
   record 'del       ', false, 2  end, { 51 }
   record 'chg       ', false, 4  end, { 52 }
   record 'len       ', true,  1  end, { 53 }
   record 'loc       ', true,  1  end, { 54 }
   record 'exs       ', true,  2  end, { 55 }
   record 'assb      ', false, 3  end, { 56 }
   record 'clsb      ', false, 1  end, { 57 }
   record 'appb      ', false, 1  end, { 58 }
   record 'hlt       ', false, 0  end, { 59 }
   record 'ast       ', false, 1  end, { 60 }
   record 'asts      ', false, 3  end, { 61 }
   record 'wrih      ', false, 3  end, { 62 }
   record 'wrio      ', false, 3  end, { 63 }
   record 'wrib      ', false, 3  end, { 64 }
   record 'wrsp      ', false, 3  end, { 65 }
   record 'wiz       ', false, 3  end, { 66 }
   record 'wizh      ', false, 3  end, { 67 }
   record 'wizo      ', false, 3  end, { 68 }
   record 'wizb      ', false, 3  end, { 69 }
   record 'rds       ', false, 3  end, { 70 }
   record 'ribf      ', false, 5  end, { 71 }
   record 'rdif      ', false, 3  end, { 72 }
   record 'rdrf      ', false, 3  end, { 73 }
   record 'rcbf      ', false, 5  end, { 74 }
   record 'rdcf      ', false, 3  end, { 75 }
   record 'rdsf      ', false, 4  end, { 76 }
   record 'rdsp      ', false, 3  end, { 77 }
   record 'aeft      ', false, 3  end, { 78 }
   record 'aefb      ', false, 3  end, { 79 }
   record 'rdie      ', false, 3  end, { 80 }
   record 'rdre      ', false, 3  end, { 81 }
   record 'rdx       ', false, 2  end, { 82 }
   record 'rdxf      ', false, 3  end, { 83 }
   record 'rxb       ', false, 4  end, { 84 }
   record 'rxbf      ', false, 5  end, { 85 }
   record 'rdsc      ', false, 3  end, { 86 }
   record 'rdih      ', false, 2  end, { 87 }
   record 'rdio      ', false, 2  end, { 88 }
   record 'rdib      ', false, 2  end, { 89 }
   record 'rifh      ', false, 3  end, { 90 }
   record 'rifo      ', false, 3  end, { 91 }
   record 'rifb      ', false, 3  end, { 92 }
   record 'ribh      ', false, 4  end, { 93 }
   record 'ribo      ', false, 4  end, { 94 }
   record 'ribb      ', false, 4  end, { 95 }
   record 'rbfh      ', false, 5  end, { 96 }
   record 'rbfo      ', false, 5  end, { 97 }
   record 'rbfb      ', false, 5  end, { 98 }
   record 'rdxh      ', false, 2  end, { 99 }
   record 'rdxo      ', false, 2  end, { 100 }
   record 'rdxb      ', false, 2  end, { 101 }
   record 'rxfh      ', false, 3  end, { 102 }
   record 'rxfo      ', false, 3  end, { 103 }
   record 'rxfb      ', false, 3  end, { 104 }
   record 'rxbh      ', false, 4  end, { 105 }
   record 'rxbo      ', false, 4  end, { 106 }
   record 'rxbb      ', false, 4  end, { 107 }
   record 'rbxh      ', false, 5  end, { 108 }
   record 'rbxo      ', false, 5  end, { 109 }
   record 'rbxb      ', false, 5  end, { 110 }
   record 'sete      ', false, 1  end, { 111 }
   { cardinal read and write, the radix is the last parameter }
   record 'wru       ', false, 4  end, { 112 }
   record 'wuz       ', false, 4  end, { 113 }
   record 'rdu       ', false, 3  end, { 114 }
   record 'rduf      ', false, 4  end, { 115 }
   { long read and write, the long is by address, and the radix is the last
     parameter }
   record 'wrl       ', false, 4  end, { 116 }
   record 'wlz       ', false, 4  end, { 117 }
   record 'wrk       ', false, 4  end, { 118 }
   record 'wkz       ', false, 4  end, { 119 }
   record 'rdl       ', false, 3  end, { 120 }
   record 'rdlf      ', false, 4  end, { 121 }
   record 'rdk       ', false, 3  end, { 122 }
   record 'rdkf      ', false, 4  end, { 123 }
   { the long instructions }
   record 'adl       ', true,  3  end, { 124 }
   record 'sbl       ', true,  3  end, { 125 }
   record 'mpl       ', true,  3  end, { 126 }
   record 'dvl       ', true,  3  end, { 127 }
   record 'mdl       ', true,  3  end, { 128 }
   record 'adk       ', true,  3  end, { 129 }
   record 'sbk       ', true,  3  end, { 130 }
   record 'mpk       ', true,  3  end, { 131 }
   record 'dvk       ', true,  3  end, { 132 }
   record 'mdk       ', true,  3  end, { 133 }
   record 'anl       ', true,  3  end, { 134 }
   record 'orl       ', true,  3  end, { 135 }
   record 'xrl       ', true,  3  end, { 136 }
   record 'ngl       ', true,  2  end, { 137 }
   record 'abl       ', true,  2  end, { 138 }
   record 'eql       ', true,  2  end, { 139 }
   record 'gtl       ', true,  2  end, { 140 }
   record 'gtk       ', true,  2  end, { 141 }
   record 'sxl       ', true,  2  end, { 142 }
   record 'zxl       ', true,  2  end, { 143 }
   record 'lti       ', true,  1  end, { 144 }
   record 'ltu       ', true,  1  end, { 145 }
   record 'kti       ', true,  1  end, { 146 }
   record 'ktu       ', true,  1  end, { 147 }
   record 'ltk       ', true,  1  end, { 148 }
   record 'fll       ', true,  1  end, { 149 }
   record 'flk       ', true,  1  end, { 150 }
   record 'mkl       ', true,  3  end, { 151 }
   record 'rsr       ', false, 2  end, { 152 }
   record 'rsrf      ', false, 3  end { 153 }
end;

var   

op : instyp; p : lvltyp; q : address;  (*instruction register*)
q1, q2, q3, q4 : address; { extra parameters }
gblsiz: address; { size of globals }
hexdig      : integer; { digits in unsigned hex }
decdig      : integer; { digits in unsigned decimal }
octdig      : integer; { digits in unsigned octal }
bindig      : integer; { digits in unsigned binary }
maxpow16    : integer; { maximum power of 16 }
maxpow10    : integer; { maximum power of 10 }
maxpow8     : integer; { maximum power of 8 }
maxpow2     : integer; { maximum power of 2 }

{ check flags: these turn on runtime checks }
dochkovf: boolean; { check arithmetic overflow }

{ debug flags: turn these on for various dumps and traces }
dodmplab: boolean; { dump label definitions }
dotrcrot: boolean; { trace routine executions }
dotrcins: boolean; { trace instruction executions }
dosrclin: boolean; { add source line sets to code }
dotrcsrc: boolean; { trace source line executions (requires dosrclin) }
dorecycl: boolean; { obey heap space recycle requests }
dodebug:  boolean; { start up debug on entry }
dodbgflt: boolean; { enter debug on fault }
{ Don't set this option unless you have file language extensions!
  It will just cause the run to fail }
dodbgsrc: boolean; { do source file debugging }
{ invoke a special recycle mode that creates single word entries on
  recycle of any object, breaking off and recycling the rest. Once
  allocated, each entry exists forever, and accesses to it can be
  checked. }
dochkrpt: boolean; { check reuse of freed entry (automatically
                     invokes dorecycl = false }
donorecpar: boolean; { companion flag to dochkrpt: break returned blocks
                       as occupied, not free. This essentially converts
                       disposed blocks to flagged but dead entries that
                       generate errors on use. }
dochkdef: boolean; { check undefined accesses }
dosrcprf: boolean; { do source level profiling }
dochkcov: boolean; { do code coverage }
doanalys: boolean; { do analyze }
dodckout: boolean; { do output code deck }
dochkvbk: boolean; { do check VAR blocks }
dodbgchk: boolean; { do debug checks }
doechlin: boolean; { echo input command line }
domrklin: boolean; { mark source line translations in assembly }
prologue_pending: boolean; { next source line marks a routine's prologue end }
amd64_sysv: boolean; { use SYS V AMD64 ABI calling convention }
windows: boolean; { use Windows calling convention }
convreq: boolean; { code generator requires an x86 calling convention selection }
convarm: boolean; { code generator requires the AAPCS64 calling convention }
arm64_sysv: boolean; { use the AAPCS64 (ARM64) calling convention }
arm64_mac: boolean; { the machine is an Apple arm64 one (LLVM target) }

{ other flags }
iso7185: boolean; { iso7185 standard flag }

prd,prr     : text; (*prd for read only, prr for write only *)
csttbl      : cstptr; { constants table }
strnum      : integer; { string constant label count }
realnum     : integer; { real constants label count }
setnum      : integer; { set constants label count }
blkstk      : pblock; { stack of symbol blocks }
blklst      : pblock; { discard list of symbols blocks }
level       : integer; { level count of active blocks }
modnam      : pstring; { block name }
prdval      : boolean; { input source file parsed }
prrval      : boolean; { output source file parsed }
lindig      : boolean; { line diagnostic for gdb encountered }
errret      : boolean; { error flagged }
{ DWARF debug info state }
dwtyps      : pdwtyp;  { type deduplication list }
dwstrs      : pdwstr;  { string table list }
extlst      : pextdsc; { external descriptor list }
dwlabnum    : integer; { DWARF label counter }
fnendcnt    : integer; { function end label counter }
{ pre-assigned label numbers for base types }
dwlint      : integer; { integer type label }
dwlcrd      : integer; { cardinal type label }
dwllng      : integer; { long integer type label }
dwllcd      : integer; { long cardinal type label }
dwlbool     : integer; { boolean type label }
dwlchar     : integer; { char type label }
dwlreal     : integer; { real type label }
dwlsreal    : integer; { sreal type label }

word:           array[alfainx] of char;
labeltab:       array[labelrg] of labelrec;
labelvalue:     address;
sline:          integer; { line number of Pascal source file }
iline:         integer; { line number of intermediate file }
sn:             labbuf;
snl:            1..lablen;
flablst:        flabelp; { list of far labels }
estack, efree:  expptr; { expression stack }
jmpstr:         expptr; { unresolved jump cache }
frereg: regset;
stacklvl:       integer;
expsn:          integer; { expression entries sn }
tmpoff:         address; { starting address of set temps offset in stack }
tmpspc:         address; { size of temps area }
tmplst:         tmpptr; { list of active temps }
tmpfre:         tmpptr; { free temp entries }
lclspc:         pstring; { label for locals space }
inplin:         linbuf; { buffer for input line }
inpinx:         lininx; { current input line position }
inplen:         0..maxlin; { length of input line }

function digits(i: integer): integer;
var dc: integer;
begin
  dc := 0; if i < 0 then begin i := -i; dc := dc+1 end;
  if i = 0 then dc := 1
  else while i > 0 do begin i := i div 10; dc := dc+1 end;
  digits := dc
end;

procedure lftjst(fl: integer);
begin
  if fl > 0 then write(prr, ' ':fl)
end;

{ write string with escaped quotes to file }
procedure writeq(var f: text; view s: string; fl: integer);
var i: integer; c: char;
begin i := 1;
  while fl > 0 do begin
    c := ' '; if i <= max(s) then begin c := s[i]; i := i+1 end;
    if (c = '"') or (c = '\\') then write(f, '\\', c)
    { Emit control characters as 3-digit octal. GAS '\x' hex escapes are greedy
      (they consume every following hex digit), so '\x0d'+'C' would merge into
      one wrong byte and swallow the 'C'; '\NNN' octal stops at three digits. }
    else if c < ' ' then
      write(f, '\\', chr(ord('0')+(ord(c) div 64)),
                     chr(ord('0')+(ord(c) div 8 mod 8)),
                     chr(ord('0')+(ord(c) mod 8)))
    else write(f, c);
    fl := fl-1
  end
end;

{ align address, upwards }
procedure alignu(algn: address; var flc: address);
  var l: integer;
begin
  l := flc-1;
  flc := l + algn  -  (algn+l) mod algn
end (*align*);

{ align address, downwards }
procedure alignd(algn: address; var flc: address);
  var l: integer;
begin
  l := flc+1;
  flc := l - algn  +  (algn-l) mod algn
end (*align*);

(*--------------------------------------------------------------------*)

procedure init;
   var i: integer;
begin 
      for i:= 1 to 10 do word[i]:= ' ';
      for i:= 0 to maxlabel do
          with labeltab[i] do begin val:=-1; st:= entered; ref := nil; blk := nil end;

      { !!! remove this next statement for self compile }
      reset(prd);

      sline := 0; { set no line of source }
      iline := 0; { set no line of intermediate }
      flablst := nil; { clear far label list }
      expsn := 0; { expression entries serial number start }
      tmpoff := 0; { set temps stack offset }
      tmpspc := 0; { set temps total size }
      tmplst := nil; { clear temps list }
      tmpfre := nil; { clear temps free list }
      estack := nil; stacklvl := 0; efree := nil; jmpstr := nil;
      frereg := allreg;
end;(*init*)

virtual procedure abort;

begin

  writeln('*** Abort procedure not defined');
  halt

end;

procedure wrtlin;
begin
  writeln(sline:6, ': ', iline:6, ': ', inplin:inplen);
  writeln(' ':6+2+6+2, '^': inpinx)
end;

procedure error(view es: string); (*error in loading*)
begin writeln; wrtlin;
   writeln('*** pgen: Program translation error: ', es);
   errret := true; { set there was an error }
   abort
end; (*errorl*)

procedure dmplabs; { dump label table }

var i: labelrg;

begin

   writeln;
   writeln('Label table');
   writeln;
   for i := 1 to maxlabel do if labeltab[i].val <> -1 then begin

      write('Label: ', i:5, ' value: ', labeltab[i].val, ' ');
      if labeltab[i].st = entered then writeln('Entered')
      else writeln('Defined')

   end;
   writeln

end;

procedure putlabel(x: labelrg);
var p: integer; digit: boolean; sc: packed array [1..1] of char;
begin
  labeltab[x].ref := cat(extract(sn, 1, len(sn)), '.');
  p := maxpow10;
  digit := false;
  while p > 0 do begin
    if ((x div p) mod 10 <> 0) or (p = 1) or digit then begin
      sc[1] := chr((x div p) mod 10+ord('0'));
      labeltab[x].ref := cat(labeltab[x].ref, sc); 
      digit := true
    end;
    p := p div 10
  end
end;

procedure getexp(var ep: expptr);
begin
  if efree <> nil then begin ep := efree; efree := ep^.next end
  else begin new(ep); expsn := expsn+1; ep^.sn := expsn end;
  ep^.next := nil; ep^.op := op; ep^.p := p; ep^.q := q; ep^.q1 := q1;
  ep^.q2 := q2; ep^.q3 := q3; ep^.q4 := q4;
  ep^.l := nil; ep^.r := nil; ep^.x1 := nil; ep^.sl := nil;
  ep^.cl := nil; ep^.al := nil; ep^.pl := nil; 
  ep^.r1 := rgnull; ep^.r2 := rgnull; ep^.r3 := rgnull; 
  ep^.t1 := rgnull; ep^.t2 := rgnull; ep^.rs := []; 
  ep^.fn := nil; ep^.blk := nil; ep^.lb := nil; ep^.lt := nil; 
  ep^.fl := nil; ep^.pn := 0; ep^.rc := 0; ep^.free := false; 
  ep^.r1a := 0; ep^.r2a := 0; ep^.r3a := 0; ep^.t1a := 0; ep^.t2a := 0;
  ep^.sline := sline; ep^.iline := iline;
end;
   
procedure putexp(ep: expptr);
begin
  if ep^.free then error('System fault: dbl free');
  ep^.next := efree; efree := ep; ep^.free := true
end;

{ search and attach expression stack to jump cache }
procedure schjmp(view s: string);
var ep, lp, fp: expptr;
begin
  ep := jmpstr; lp := nil; fp := nil;
  while ep <> nil do begin
    if compcp(ep^.qs^, s) then begin fp := ep; ep := nil end
    else begin lp := ep; ep := ep^.next end
  end;
  if fp <> nil then if fp^.l <> nil then begin
    estack := fp^.l;
    if lp = nil then jmpstr := fp^.next else lp^.next := fp^.next;
    putexp(fp)
  end
end;

{ define a label in the output: a code label (pc) or a value label. The
  default is the assembler form, a label or an equate; targets whose labels
  are not assembler labels override. }
virtual procedure deflabel(x: labelrg; pc: boolean);
begin
   write(prr, labeltab[x].ref^);
   if pc then writeln(prr, ':')
   else writeln(prr, ' = ', labeltab[x].val:1)
end;

procedure update(x: labelrg; pc: boolean); (*when a label definition lx is found*)
begin
   if labeltab[x].st=defined then error('Duplicated label')
   else begin
     labeltab[x].st := defined;
     labeltab[x].val:= labelvalue;
     putlabel(x);
     labeltab[x].blk := blkstk;
     deflabel(x, pc);
     schjmp(labeltab[x].ref^);
   end
end;(*update*)

{ echo the intermediate line just read into the output, as a comment. The
  default is the assembler comment form; targets with another comment
  syntax override. }
virtual procedure emitecho;
begin
   writeln(prr, '# ', sline:6, ': ', iline:6, ': ', inplin:inplen)
end;

procedure getlin;
var i: lininx;
begin
 for i := 1 to maxlin do inplin[i] := ' ';
 inpinx := 1;
 inplen := 0;
 if not eof(prd) then begin
   while not eoln(prd) do begin
     read(prd, inplin[inpinx]); 
     if inpinx = maxlin-1 then begin
       writeln; 
       writeln('*** ', sline:6, ': ', iline:6, 
               ': Input line too long, truncated');
       abort
     end else begin inplen := inplen+1; inpinx := inpinx+1 end
   end;
   readln(prd); 
   inpinx := 1;
   iline := iline+1; { next intermediate line }
!;writeln(sline:6, ': ', iline:6, ': ', inplin:inplen);
   emitecho
 end
end;

function eofinp: boolean;
begin
  eofinp := (inplen = 0) and eof(prd)
end;

function eolinp: boolean;
begin
  if eofinp then eolinp := true
  else if inpinx > inplen then eolinp := true
  else eolinp := false
end;

function ch: char;
begin
  if not eolinp then ch := inplin[inpinx] else ch := ' '
end;

procedure getnxt; { get next character }
begin
  if not eolinp then inpinx := inpinx+1
end;

function chla: char;
var l: lininx;
begin
  l := inpinx; getnxt; chla := ch; inpinx := l
end;

procedure skpspc; { skip spaces }
begin
  while (ch = ' ') and not eolinp do getnxt
end;

procedure getint(var i: integer); { get integer }
var s: integer;
begin
  skpspc; i := 0; s := +1;
  if ch = '-' then s := -1;
  if ch in ['-', '+'] then getnxt;
  if not (ch in ['0'..'9']) then error('Number expected');
  { The number is gathered as a negative, and made positive if that is its
    sign. This is because the most negative integer has no positive, and it
    appears as the pattern of a cardinal. }
  while ch in ['0'..'9'] do begin
    i := i*10-(ord(ch)-ord('0'));
    getnxt
  end;
  if s > 0 then i := -i
end;

{ Get the size of a set from a set instruction. Intermediate written before
  sets of any size does not carry it, and the size is then that of the base
  set. }
procedure getsiz(var a: address);
var i: integer;
begin
  skpspc;
  if ch in ['0'..'9'] then begin getint(i); a := i end else a := setsize
end;

{ Get a set constant, as its size and its members between "(" and ")". The
  size is left out for a base set. A run of members is given as "l..h", and
  the list can continue over lines. The constant is a list of entries, one
  for each base set in it. }
procedure getcset(var cp: cstptr);
var sz: address; i, j, m, n: integer; p, l: cstptr;

{ skip to the next member, on this line or a following one }
procedure nxtmbr;
begin
  skpspc;
  while eolinp and not eofinp do begin getlin; skpspc end;
  if eofinp then error('Set constant not complete')
end;

begin
  getsiz(sz); skpspc;
  if ch <> '(' then error('''('' expected for set');
  getnxt;
  cp := nil; l := nil;
  for n := 1 to sz div setsize do begin
    new(p); p^.ct := cset; p^.next := nil; p^.s := [ ]; p^.setn := 0;
    p^.sl := sz; p^.sx := nil;
    if l = nil then cp := p else l^.sx := p;
    l := p
  end;
  nxtmbr;
  while ch <> ')' do begin
    getint(i); j := i;
    if (ch = '.') and (chla = '.') then begin getnxt; getnxt; getint(j) end;
    if (i < 0) or (j < i) or (j >= sz*8) then
      error('Set constant out of range')
    else begin
      { p is the entry for base set n of the constant }
      p := cp; n := 0;
      for m := i to j do begin
        while n < m div (sethigh+1) do begin p := p^.sx; n := n+1 end;
        p^.s := p^.s+[m mod (sethigh+1)]
      end
    end;
    nxtmbr
  end
end;

{ Get real, correctly rounded.

  Reads a decimal real and converts it to the nearest double using exact big
  integer arithmetic, identical to the conversion in the runtime (psystem.c
  cvt_bits) so that every execution mode loads the same value. The decimal is
  value = D*10^E for D the significant digits as a big integer; the significand
  is normalized into [2^52,2^53) by powers of two, extracted by exact long
  division, and rounded to nearest with ties to even on the exact remainder.
  Normal, subnormal, underflow and overflow are handled. The big integer uses
  32 bit limbs held in 64 bit integers (all products stay below 2^63). Original
  implementation; no third party conversion code is used. }
procedure getreal(var r: real);
const cvtnl = 120;             { big integer limbs of 32 bits }
      cvtcap = 768;            { max significant digits kept }
      cbase = 4294967296;      { 2^32, the limb base }
      p52 = 4503599627370496;  { 2^52 }
      p53 = 9007199254740992;  { 2^53 }
      infbits = 9218868437227405312; { 2047*2^52, +infinity }
type cvtbn = record v: array [0..cvtnl-1] of integer; nn: integer end;
var i, e, d: integer;
    s, seen: boolean;
    sticky, ndig, bitv: integer;
    dig: cvtbn;
    ovl: record case boolean of    { overlay to read the bits back as a real }
           true:  (rv: real);
           false: (iv: integer)
         end;

  function p2(k: integer): integer; { 2^k }
  var t: integer;
  begin t := 1; while k > 0 do begin t := t*2; k := k-1 end; p2 := t end;

  procedure cvtnorm(var a: cvtbn);
  begin while (a.nn > 1) and (a.v[a.nn-1] = 0) do a.nn := a.nn-1 end;

  function cvtzero(var a: cvtbn): boolean;
  begin cvtzero := (a.nn = 1) and (a.v[0] = 0) end;

  procedure cvtset(var a: cvtbn; x: integer);
  var j: integer;
  begin
    for j := 0 to cvtnl-1 do a.v[j] := 0;
    a.nn := 0;
    repeat a.v[a.nn] := x mod cbase; x := x div cbase; a.nn := a.nn+1 until x = 0
  end;

  function cvtcmp(var a, b: cvtbn): integer; { sign of a-b }
  var j, res: integer;
  begin
    if a.nn <> b.nn then begin if a.nn < b.nn then res := -1 else res := 1 end
    else begin
      res := 0; j := a.nn-1;
      while (j >= 0) and (res = 0) do begin
        if a.v[j] < b.v[j] then res := -1
        else if a.v[j] > b.v[j] then res := 1;
        j := j-1
      end
    end;
    cvtcmp := res
  end;

  procedure cvtmuls(var a: cvtbn; sm: integer); { a := a*sm, sm small }
  var j, t, carry: integer;
  begin carry := 0;
    for j := 0 to a.nn-1 do
      begin t := a.v[j]*sm+carry; a.v[j] := t mod cbase; carry := t div cbase end;
    while (carry > 0) and (a.nn < cvtnl) do
      begin a.v[a.nn] := carry mod cbase; carry := carry div cbase; a.nn := a.nn+1 end
  end;

  procedure cvtadd(var a: cvtbn; dd: integer); { a := a+dd, dd small }
  var j, t, carry: integer;
  begin carry := dd; j := 0;
    while (carry > 0) and (j < cvtnl) do
      begin t := a.v[j]+carry; a.v[j] := t mod cbase; carry := t div cbase; j := j+1 end;
    if j > a.nn then a.nn := j
  end;

  procedure cvtmul10(var a: cvtbn; p: integer); { a := a*10^p }
  begin while p > 0 do begin cvtmuls(a, 10); p := p-1 end end;

  procedure cvtshl(var a: cvtbn; bits2: integer); { a := a*2^bits2 }
  var word, bit, j, t, carry, mul: integer;
  begin
    word := bits2 div 32; bit := bits2 mod 32;
    if word > 0 then begin
      for j := a.nn-1 downto 0 do a.v[j+word] := a.v[j];
      for j := 0 to word-1 do a.v[j] := 0;
      a.nn := a.nn+word
    end;
    if bit > 0 then begin
      mul := p2(bit); carry := 0;
      for j := word to a.nn-1 do
        begin t := a.v[j]*mul+carry; a.v[j] := t mod cbase; carry := t div cbase end;
      if (carry > 0) and (a.nn < cvtnl) then begin a.v[a.nn] := carry; a.nn := a.nn+1 end
    end;
    cvtnorm(a)
  end;

  procedure cvtsub(var a, b: cvtbn); { a := a-b, requires a >= b }
  var j, t, borrow: integer;
  begin borrow := 0;
    for j := 0 to a.nn-1 do begin
      t := a.v[j]-borrow; if j < b.nn then t := t-b.v[j];
      if t < 0 then begin t := t+cbase; borrow := 1 end else borrow := 0;
      a.v[j] := t
    end;
    cvtnorm(a)
  end;

  { value = vd*10^ex -> nearest double bit pattern (magnitude) }
  function cvtbits(var vd: cvtbn; ex, stk0, nd: integer): integer;
  var num, den, tt, r2: cvtbn;
      e2, j, biased, dx, remnz, c, shift, qq, mm, rbit, stky, res: integer;
      done: boolean;
  begin
    res := 0;
    if not cvtzero(vd) then begin
      dx := ex+nd-1;
      if dx > 309 then res := infbits          { overflow -> +inf }
      else if dx < -330 then res := 0          { underflow -> +0 }
      else begin
        num := vd; cvtset(den, 1);
        if ex >= 0 then cvtmul10(num, ex) else cvtmul10(den, -ex);
        { normalize so num/den lies in [2^52, 2^53) }
        e2 := 0; done := false;
        repeat tt := den; cvtshl(tt, 53);
          if cvtcmp(num, tt) >= 0 then begin cvtshl(den, 1); e2 := e2+1 end
          else done := true
        until done;
        done := false;
        repeat tt := den; cvtshl(tt, 52);
          if cvtcmp(num, tt) < 0 then begin cvtshl(num, 1); e2 := e2-1 end
          else done := true
        until done;
        { extract the 53-bit significand by long division }
        qq := 0;
        for j := 52 downto 0 do begin
          tt := den; cvtshl(tt, j); qq := qq*2;
          if cvtcmp(num, tt) >= 0 then begin cvtsub(num, tt); qq := qq+1 end
        end;
        remnz := 0; if not cvtzero(num) then remnz := 1;
        biased := e2+1075;
        if biased >= 1 then begin { normal: round at the unit, ties to even }
          r2 := num; cvtmuls(r2, 2); c := cvtcmp(r2, den);
          if (c > 0) or ((c = 0) and ((stk0 <> 0) or odd(qq))) then qq := qq+1;
          if qq = p53 then begin qq := qq div 2; biased := biased+1 end;
          if biased >= 2047 then res := infbits
          else res := biased*p52+(qq mod p52)
        end else begin { subnormal: round at a coarser position }
          shift := 1-biased;
          if shift > 53 then res := 0
          else begin
            rbit := (qq div p2(shift-1)) mod 2;
            stky := 0;
            if (stk0 <> 0) or ((qq mod p2(shift-1)) <> 0) or (remnz <> 0) then stky := 1;
            mm := qq div p2(shift);
            if (rbit <> 0) and ((stky <> 0) or odd(mm)) then mm := mm+1;
            res := mm mod p53 { overflow to 2^52 becomes the smallest normal }
          end
        end
      end
    end;
    cvtbits := res
  end;

begin
  e := 0; s := false; seen := false; sticky := 0; ndig := 0;
  cvtset(dig, 0);
  { skip leading spaces }
  while (ch = ' ') and not eolinp do getnxt;
  { get any sign from number }
  if ch = '-' then begin getnxt; s := true end
  else if ch = '+' then getnxt;
  if not (ch in ['0'..'9']) then error('Invalid real number');
  while (ch in ['0'..'9']) do begin { parse integer digit }
     d := ord(ch)-ord('0');
     if seen or (d <> 0) then begin seen := true; { skip leading zeros }
       if ndig < cvtcap then begin cvtmuls(dig, 10); cvtadd(dig, d); ndig := ndig+1 end
       else begin e := e+1; if d <> 0 then sticky := 1 end
     end;
     getnxt
  end;
  if ch in ['.', 'e', 'E'] then begin { it's a real }
     if ch = '.' then begin { decimal point }
        getnxt; { skip '.' }
        if not (ch in ['0'..'9']) then error('Invalid real number');
        while (ch in ['0'..'9']) do begin { parse fractional digit }
           d := ord(ch)-ord('0');
           if (not seen) and (d = 0) then e := e-1 { leading fractional zero }
           else begin seen := true;
             if ndig < cvtcap then
               begin cvtmuls(dig, 10); cvtadd(dig, d); ndig := ndig+1; e := e-1 end
             else begin if d <> 0 then sticky := 1 end
           end;
           getnxt
        end
     end;
     if ch in ['e', 'E'] then begin { exponent }
        getnxt; { skip 'e' }
        if not (ch in ['0'..'9', '+', '-']) then
           error('Invalid real number');
        getint(i); { get exponent }
        e := e+i
     end
  end;
  if ndig = 0 then ndig := 1;
  bitv := cvtbits(dig, e, sticky, ndig); { correctly rounded bit pattern }
  ovl.iv := bitv; r := ovl.rv;           { reinterpret as real }
  if s then r := -r                      { apply sign }
end;

procedure getlab;
var i: 1..lablen;
begin skpspc; for i := 1 to lablen do sn[i] := ' '; snl := 1;
  if not (ch in ['a'..'z','A'..'Z','_']) then
    error('Symbols format error');
  while ch in ['a'..'z','A'..'Z','0'..'9','_'] do begin
    if snl >= lablen then error('Symbols format error');
    sn[snl] := ch; getnxt; snl := snl+1
  end;
  snl := snl-1
end;

procedure getsds;
var i: 1..lablen;
begin skpspc; for i := 1 to lablen do sn[i] := ' '; snl := 1;
  if ch = ' ' then error('Symbols format error');
  while ch <> ' ' do begin
    if snl >= lablen then error('Symbols format error');
    sn[snl] := ch; getnxt; snl := snl+1
  end;
  snl := snl-1
end;

procedure coinfunc;
type inslab = packed array [1..6] of char;
  procedure insert(s: inslab);
  var cl, fl, i, d: integer;
  begin
    cl := 1; while (cl < 6) and (s[cl] <> ' ') do cl := cl+1;
    if (cl > 1) and (s[cl] = ' ') then cl := cl-1;
    fl := 1; while (fl < lablen) and (sn[fl] <> '@') do fl := fl+1;
    if (fl > 1) and (sn[fl] = '@') then fl := fl-1;
    d := abs(cl-fl);
    if cl-fl < 0 then for i := cl+1 to lablen-1 do sn[i] := sn[i+d]
    else if cl-fl > 0 then for i := lablen downto cl+1 do sn[i] := sn[i-d]; 
    for i := 1 to cl do sn[i] := s[i];
    snl := snl+(cl-fl)
  end;
begin
  case sn[1] of
    '<':
      if sn[2] = '>' then insert('$neq  ')
      else if sn[2] = '=' then insert('$leq  ')
      else insert('$ltn  ');
    '>':
       if sn[2] = '=' then insert('$geq  ')
       else insert('$gtr  ');
    '=':
      if sn[2] = '>' then insert('$geq  ')
      else if sn[2] = '<' then insert('$leq  ')
      else insert('$equ  ');
    '+': insert('$plus ');;
    '-': insert('$minus');
    ':': if sn[2] = '=' then insert('$bcms ');
    '/':
      if sn[2] = '+' then insert('$sadd ')
      else if sn[2] = '-' then insert('$ssub ')
      else if sn[2] = '*' then insert('$smul ')
      else insert('$rdiv ');
    '*': insert('$times');
  end
end;

procedure cvtsds;
var i: 1..lablen;
begin
  i := 1;
  if sn[i] in ['<','>','=','+','-',':','*','/'] then coinfunc;
  { skip to type signature }
  while (i <= snl) and (sn[i] <> '@') do i := i+1;
  while i <= snl do begin
    { translate '@' to '$' for type spagetti demarcate, and 
      characters in the set ['(',')',',',':','-','+'] to '$' 
      because they are invalid }
    if sn[i] = '@' then sn[i] := '$'
    else 
      if sn[i] in ['(',')',',',':','-','+'] then sn[i] := '$';
    i := i+1
  end;
end;

procedure parlab(var x: integer; var fl: pstring);
var j: integer; cs: packed array [1..1] of char;
begin fl := nil;
  getlab; if ch <> '.' then error('Symbols format error');
  getnxt;
  if ch in ['0'..'9'] then getint(x) { near label }
  else begin { far label }
    fl := cat(extract(sn, 1, len(sn)), '.');
    getsds; cvtsds;
    for j := 1 to snl do begin cs[1] := sn[j]; fl := cat(fl, cs) end
  end
end;

virtual procedure preamble;
begin
   writeln('*** Preamble procedure not defined');
   halt
end;

virtual procedure postamble;
begin
   writeln('*** Postamble procedure not defined');
   halt
end;

{ jump forward over the inline constants in the code section; the default
  is the x86 mnemonic, targets with another branch instruction override }
virtual procedure jmpfwd;
begin
   writeln(prr, '        jmp     1f')
end;

{ align the resumption of code after the inline constants; fixed-width
  instruction targets (arm64) require the label to be word aligned, the
  data constants above it are variable width. The default emits nothing
  (x86 has no such requirement), targets override as needed. }
virtual procedure codealign;
begin
end;

{ DWARF register number for frame base (e.g., 6 for rbp on AMD64) }
virtual function dwarf_fbreg: integer;
begin dwarf_fbreg := 0 end;

{ address size in bytes (e.g., 8 for 64-bit) }
virtual function dwarf_addr_size: integer;
begin dwarf_addr_size := ptrsize end;

{ source line marker for the debugger: x is the source line, pend marks the
  first line after a routine's prologue. The default is the assembler .loc
  directive; targets that carry line information another way override. }
virtual procedure emitline(x: integer; pend: boolean);
begin
   write(prr, '        .loc 1 ', x:1, ' 1');
   if pend then write(prr, ' prologue_end');
   writeln(prr)
end;

{ source file declaration for the debugger: srcfil is the full path, n and
  e the name and extension. The default opens the .debug_line section and
  names the file to the assembler. }
virtual procedure emitfile(view srcfil, n, e: string);
begin
   { the ELF section attributes are not accepted by the COFF assembler on
     Windows, which uses "dr" (read-only data) }
   if windows then
     writeln(prr, '        .section .debug_line,"dr"')
   else
     writeln(prr, '        .section .debug_line,"",@progbits');
   writeln(prr, '.Ldw_line_start:');
   writeln(prr, '        .text');
   writeln(prr, '        .file   "',n:*, '.', e:*, '"');
   writeln(prr, '        .file   1 "',srcfil:*, '"')
end;

{ variant logical table: label x heads a table of vl entries. The default
  defines the label and lays the table out in place as assembler words. }
virtual procedure emitvartab(x: labelrg; view vt: vartabty; vl: integer);
var vi: integer;
begin
   update(x, true);
   write(prr, '        .quad   ', vl:1);
   for vi := 1 to vl do write(prr, ',', vt[vi]:1);
   writeln(prr)
end;

procedure errorcode;
begin

  writeln(prr, '# Error codes');
  writeln(prr, 'ValueOutOfRange                    = 0');
  writeln(prr, 'ArrayLengthMatch                   = 1');
  writeln(prr, 'CaseValueNotFound                  = 2');
  writeln(prr, 'ZeroDivide                         = 3');
  writeln(prr, 'InvalidOperand                     = 4');
  writeln(prr, 'NilPointerDereference              = 5');
  writeln(prr, 'RealOverflow                       = 6');
  writeln(prr, 'RealUnderflow                      = 7');
  writeln(prr, 'RealProcessingFault                = 8');
  writeln(prr, 'TagValueNotActive                  = 9');
  writeln(prr, 'TooManyFiles                       = 10');
  writeln(prr, 'FileIsOpen                         = 11');
  writeln(prr, 'FileAlreadyNamed                   = 12');
  writeln(prr, 'FileNotOpen                        = 13');
  writeln(prr, 'FileModeIncorrect                  = 14');
  writeln(prr, 'InvalidFieldSpecification          = 15');
  writeln(prr, 'InvalidRealNumber                  = 16');
  writeln(prr, 'InvalidFractionSpecification       = 17');
  writeln(prr, 'InvalidIntegerFormat               = 18');
  writeln(prr, 'IntegerValueOverflow               = 19');
  writeln(prr, 'InvalidRealFormat                  = 20');
  writeln(prr, 'EndOfFile                          = 21');
  writeln(prr, 'InvalidFilePosition                = 22');
  writeln(prr, 'FilenameTooLong                    = 23');
  writeln(prr, 'FileOpenFail                       = 24');
  writeln(prr, 'FileSIzeFail                       = 25');
  writeln(prr, 'FileCloseFail                      = 26');
  writeln(prr, 'FileReadFail                       = 27');
  writeln(prr, 'FileWriteFail                      = 28');
  writeln(prr, 'FilePositionFail                   = 29');
  writeln(prr, 'FileDeleteFail                     = 30');
  writeln(prr, 'FileNameChangeFail                 = 31');
  writeln(prr, 'SpaceAllocateFail                  = 32');
  writeln(prr, 'SpaceReleaseFail                   = 33');
  writeln(prr, 'SpaceAllocateNegative              = 34');
  writeln(prr, 'CannotPerformSpecial               = 35');
  writeln(prr, 'CommandLineTooLong                 = 36');
  writeln(prr, 'ReadPastEOF                        = 37');
  writeln(prr, 'FileTransferLengthZero             = 38');
  writeln(prr, 'FileSizeTooLarge                   = 39');
  writeln(prr, 'FilenameEmpty                      = 40');
  writeln(prr, 'CannotOpenStandard                 = 41');
  writeln(prr, 'TooManyTemporaryFiles              = 42');
  writeln(prr, 'InputBufferOverflow                = 43');
  writeln(prr, 'TooManyThreads                     = 44');
  writeln(prr, 'CannotStartThread                  = 45');
  writeln(prr, 'InvalidThreadHandle                = 46');
  writeln(prr, 'CannotStopThread                   = 47');
  writeln(prr, 'TooManyIntertaskLocks              = 48');
  writeln(prr, 'InvalidLockHandle                  = 49');
  writeln(prr, 'LockSequenceFail                   = 50');
  writeln(prr, 'TooManySignals                     = 51');
  writeln(prr, 'CannotCreateSignal                 = 52');
  writeln(prr, 'InvalidSignalHandle                = 53');
  writeln(prr, 'CannotDeleteSignal                 = 54');
  writeln(prr, 'CannotSendSignal                   = 55');
  writeln(prr, 'WaitForSignalFail                  = 56');
  writeln(prr, 'FieldNotBlank                      = 57');
  writeln(prr, 'ReadOnWriteOnlyFile                = 58');
  writeln(prr, 'WriteOnReadOnlyFile                = 59');
  writeln(prr, 'FileBufferVariableUndefined        = 60');
  writeln(prr, 'NondecimalRadixOfNegative          = 61');
  writeln(prr, 'InvalidArgumentToLn                = 62');
  writeln(prr, 'InvalidArgumentToSqrt              = 63');
  writeln(prr, 'CannotResetOrRewriteStandardFile   = 64');
  writeln(prr, 'CannotResetWriteOnlyFile           = 65');
  writeln(prr, 'CannotRewriteReadOnlyFile          = 66');
  writeln(prr, 'SetElementOutOfRange               = 67');
  writeln(prr, 'RealArgumentTooLarge               = 68');
  writeln(prr, 'BooleanOperatorOfNegative          = 69');
  writeln(prr, 'InvalidDivisorToMod                = 70');
  writeln(prr, 'PackElementsOutOfBounds            = 71');
  writeln(prr, 'UnpackElementsOutOfBounds          = 72');
  writeln(prr, 'CannotResetClosedTempFile          = 73');
  writeln(prr, 'ReadCharacterMismatch              = 74');
  
  writeln(prr, 'UndefinedLocationAccess            = 75');
  writeln(prr, 'FunctionNotImplemented             = 76');
  writeln(prr, 'InvalidInISO7185Mode               = 77');
  writeln(prr, 'HeapFormatInvalid                  = 78');
  writeln(prr, 'DisposeOfUninitalizedPointer       = 79');
  writeln(prr, 'DisposeOfNilPointer                = 80');
  writeln(prr, 'BadPointerValue                    = 81');
  writeln(prr, 'BlockAlreadyFreed                  = 82');
  writeln(prr, 'InvalidStandardProcedureOrFunction = 83');
  writeln(prr, 'InvalidInstruction                 = 84');
  writeln(prr, 'NewDisposeTagsMismatch             = 85');
  writeln(prr, 'PCOutOfRange                       = 86');
  writeln(prr, 'StoreOverflow                      = 87');
  writeln(prr, 'StackBalance                       = 88');
  writeln(prr, 'SetInclusion                       = 89');
  writeln(prr, 'UninitializedPointer               = 90');
  writeln(prr, 'DereferenceOfNilPointer            = 91');
  writeln(prr, 'PointerUsedAfterDispose            = 92');
  writeln(prr, 'VariantNotActive                   = 93');
  writeln(prr, 'InvalidCase                        = 94');
  writeln(prr, 'SystemError                        = 95');
  writeln(prr, 'ChangeToAllocatedTagfield          = 96');
  writeln(prr, 'UnhandledException                 = 97');
  writeln(prr, 'ProgramCodeAssertion               = 98');
  writeln(prr, 'VarListEmpty                       = 99');
  writeln(prr, 'ChangeToVarReferencedVariant       = 100');
  writeln(prr, 'DisposeOfVarReferencedBlock        = 101');
  writeln(prr, 'VarReferencedFileBufferModified    = 102');
  writeln(prr, 'ContainerMismatch                  = 103');
  writeln(prr, 'InvalidContainerLevel              = 104');
  writeln(prr, 'DisposeOfWithReferencedBlock       = 105');
  writeln(prr, 'WithBaseListEmpty                  = 106');
  writeln(prr, 'ExternalsNotEnabled                = 107');
  writeln(prr, 'MasterException                    = 108');
  writeln(prr);

end;

procedure mpb;
begin
  writeln(prr, '# machine parameters');
  writeln(prr, 'lendian     = ', lendian:10,     ' /* endian mode */');
  writeln(prr, 'intsize     = ', intsize:10,     ' /* size of integer */');
  writeln(prr, 'intal       = ', intal:10,       ' /* alignment of integer */');
  writeln(prr, 'intdig      = ', intdig:10,      ' /* number of decimal digits in integer */');
  writeln(prr, 'inthex      = ', inthex:10,      ' /* number of hex digits of integer */');
  writeln(prr, 'realsize    = ', realsize:10,    ' /* size of real */');
  writeln(prr, 'realal      = ', realal:10,      ' /* alignment of real */');
  writeln(prr, 'charsize    = ', charsize:10,    ' /* size of char */');
  writeln(prr, 'charal      = ', charal:10,      ' /* alignment of char */');
  writeln(prr, 'boolsize    = ', boolsize:10,    ' /* size of boolean */');
  writeln(prr, 'boolal      = ', boolal:10,      ' /* alignment of boolean */');
  writeln(prr, 'ptrsize     = ', ptrsize:10,     ' /* size of pointer */');
  writeln(prr, 'adrsize     = ', adrsize:10,     ' /* size of address */');
  writeln(prr, 'adral       = ', adral:10,       ' /* alignment of address */');
  writeln(prr, 'setsize     = ', setsize:10,     ' /* size of set */');
  writeln(prr, 'setal       = ', setal:10,       ' /* alignment of set */');
  writeln(prr, 'filesize    = ', filesize:10,    ' /* required runtime space for file (lfn) */');
  writeln(prr, 'fileidsize  = ', fileidsize:10,  ' /* size of the lfn only */');
  writeln(prr, 'exceptsize  = ', exceptsize:10,  ' /* size of exception variable */');
  writeln(prr, 'exceptal    = ', exceptal:10,    ' /* alignment of exception */');
  writeln(prr, 'stackal     = ', stackal:10,     ' /* alignment of stack */');
  writeln(prr, 'stackelsize = ', stackelsize:10, ' /* stack element size */');
  writeln(prr, 'maxsize     = ', maxsize:10,     ' /* this is the largest type that can be on the stack */');
  writeln(prr, 'heapal      = ', heapal:10,      ' /* alignment for each heap arena */');
  writeln(prr, 'gbsal       = ', gbsal:10,       ' /* globals area alignment */');
  writeln(prr, 'sethigh     = ', sethigh:10,     ' /* set highest value */');
  writeln(prr, 'setlow      = ', setlow:10,      ' /* set lowest value */');
  writeln(prr, 'ordmaxchar  = ', ordmaxchar:10,  ' /* character highest value */');
  writeln(prr, 'ordminchar  = ', ordminchar:10,  ' /* character lowest value */');
  writeln(prr, 'marksize    = ', marksize:10,    ' /* size of mark */');
  writeln(prr, 'maxexp      = ', maxexp:10,      ' /* maximum exponent of real */');
  writeln(prr, 'nilval      = ', nilval:10,      ' /* value of nil */');
  writeln(prr, 'maxint      = ', maxint:10,      ' /* value of maxint on target machine */');
  writeln(prr, 'markep      = ', markep:10,      ' /* (old) maximum frame size */');
  writeln(prr, 'marksb      = ', marksb:10,      ' /* stack bottom */');
  writeln(prr, 'market      = ', market:10,      ' /* current ep */');
end;

{ output file header, what precedes the code. The default writes the
  assembler equates the generated code and the runtime rely on: the header
  file offsets and numbers, the error codes and the machine parameters, then
  opens the code section. }
virtual procedure emithdr;
begin
   writeln(prr, '# Header file locations');
   writeln(prr, 'inputoff = 0');
   writeln(prr, 'outputoff = 2');
   writeln(prr, 'prdoff = 4');
   writeln(prr, 'prroff = 6');
   writeln(prr, 'erroroff = 8');
   writeln(prr, 'listoff = 10');
   writeln(prr, 'commandoff = 12');
   writeln(prr);
   writeln(prr, '# Logical file numbers for header files');
   writeln(prr, 'inputfn = 1');
   writeln(prr, 'outputfn = 2');
   writeln(prr, 'prdfn = 3');
   writeln(prr, 'prrfn = 4');
   writeln(prr, 'errorfn = 5');
   writeln(prr, 'listfn = 6');
   writeln(prr, 'commandfn = 7');
   writeln(prr);
   errorcode;
   writeln(prr);
   mpb;
   writeln(prr);
   writeln(prr, '        .text');
   writeln(prr, '#');
   writeln(prr, '# Code section');
   writeln(prr, '#')
end;

{ write short block name with field }
procedure wrtblksht(bp: pblock; var fl: integer);
begin
  write(prr, bp^.bname^); fl := fl+max(bp^.bname^);
  if bp^.en > 1 then begin write(prr, '$', bp^.en:1); fl := fl+1+digits(bp^.en) end
end;

{ write module/block scope reference with optional short and field}
procedure wrtblks(bp: pblock; s: boolean; var fl: integer);
begin
  if bp <> nil then begin
    wrtblks(bp^.parent, s, fl);
    if s then wrtblksht(bp, fl)
    else begin write(prr, bp^.name^); fl := fl+len(bp^.name^) end;
    write(prr, '.'); fl := fl+1
  end
end;

function anyshort(bp: pblock): boolean;
var short: boolean;
begin
  short := false;
  while bp <> nil do begin
    if bp^.short then short := true;
    bp := bp^.next
  end;
  anyshort := short
end;

{ search overloads for max number }
function fndovrmax(view bn: string; bp: pblock): integer;
var ovrmax: integer;
begin
  ovrmax := 0;
  while bp <> nil do begin
    if compcp(bn, bp^.bname^) and (bp^.en > ovrmax) then ovrmax := bp^.en;
    bp := bp^.incnxt
  end;
  fndovrmax := ovrmax 
end;

procedure wrtblklng(bp: pblock);
var fl: integer;
begin
  if bp <> nil then begin
    wrtblks(bp^.next, false, fl);
    write(prr, bp^.name^)
  end
end;

{ write both short and long form labels }
procedure wrtblklabs(bp: pblock);
var fl: integer;
begin
  if bp <> nil then begin
    if anyshort(bp) then begin
      wrtblks(bp^.parent, true, fl);
      write(prr, bp^.bname^); 
      if bp^.en > 1 then write(prr, '$', bp^.en:1);
      writeln(prr, ':')
    end;
    wrtblklng(bp);
    writeln(prr, ':')
  end
end;

{ find external descriptor for a far label name.
  Matches z name as prefix: z has module.name$t, cup has module.name$t_params.
  We match up to and including the $ type marker. }
function fndext(s: pstring): pextdsc;
var ep: pextdsc; i, el: integer; m: boolean;
begin fndext := nil;
  ep := extlst;
  while ep <> nil do begin
    el := max(ep^.name^);
    m := true;
    if el > max(s^) then m := false
    else for i := 1 to el do
      if ep^.name^[i] <> s^[i] then m := false;
    if m then begin fndext := ep; ep := nil end
    else ep := ep^.next
  end
end;

{ transform far label for assembly output based on external type }
procedure wrtextnam(var f: text; s: pstring; var fl: integer);
var ep: pextdsc; i: integer; c: char;
begin
  ep := fndext(s);
  if ep = nil then begin { not external, write as-is }
    write(f, s^); fl := fl+max(s^)
  end else case ep^.etyp of
    0: begin { external: module.name, no change }
      write(f, s^); fl := fl+max(s^)
    end;
    1: begin { cexternal: strip module prefix and type digest }
      i := 1;
      while (i <= max(s^)) and (s^[i] <> '.') do i := i+1;
      i := i+1; { skip dot }
      while (i <= max(s^)) and (s^[i] <> '$') do begin
        write(f, s^[i]); fl := fl+1; i := i+1
      end
    end;
    2: begin { mexternal: replace dot with underscore, strip type digest }
      i := 1;
      while (i <= max(s^)) and (s^[i] <> '$') do begin
        c := s^[i];
        if c = '.' then write(f, '_')
        else write(f, c);
        fl := fl+1; i := i+1
      end
    end
  end
end;

procedure wrtgbl(var f: text; a: address; var fl: integer);
var bp, fbp: pblock; sp, fsp: psymbol;
begin
  bp := blkstk; fbp := nil; fsp := nil;
  while bp <> nil do begin
    if bp^.btyp in [btprog, btmod] then fbp := bp;
    bp := bp^.next
  end;
  if fbp <> nil then begin
    sp := fbp^.symbols;
    while sp <> nil do begin
      if (sp^.off = a) and (sp^.styp = stglobal) then fsp := sp;
      sp := sp^.next
    end
  end;
  if fsp <> nil then begin
    write(f, fbp^.bname^); write(f, '.'); write(f, fsp^.name^); 
    fl := fl+len(fbp^.bname^)+1+len(fsp^.name^)
  end else begin 
    write(f, 'globals_start+', a:1); fl := fl+14+digits(a) 
  end
end;

procedure wrtlcl(var f: text; p: lvltyp; a: address; var fl: integer);
var bp, fbp: pblock; sp, fsp: psymbol;
begin
  bp := blkstk; fbp := nil; fsp := nil;
  while bp <> nil do begin
    if (bp^.btyp in [btproc, btfunc]) and (bp^.lvl = p) then fbp := bp;
    bp := bp^.next
  end;
  if fbp <> nil then begin
    sp := fbp^.symbols;
    while sp <> nil do begin
      if (sp^.off = a) and (sp^.styp in [stlocal, stparam]) then fsp := sp;
      sp := sp^.next
    end
  end;
  if fsp <> nil then begin
    wrtblks(fbp, true, fl); write(f, fsp^.name^); 
    fl := fl+max(fsp^.name^)
  end else begin 
    write(f, a:1); fl := fl+digits(a) 
  end
end;

{ symbol definition: symbol sp of block bp, of kind k ('g' global, 'l'
  local, 'p' parameter; other kinds define nothing). The default emits the
  assembler equates the generated code and the debugger use, in the short
  and long block-qualified forms. }
virtual procedure emitsym(bp: pblock; sp: psymbol; k: char);
var fl: integer;
begin
   if anyshort(bp) and (k in ['g','l','p']) then begin
     wrtblks(bp, true, fl);
     if k = 'g' then
       writeln(prr, sp^.name^, ' = globals_start+', sp^.off:1)
     else
       writeln(prr, sp^.name^, ' = ', sp^.off:1)
   end;
   if k = 'g' then begin
     write(prr, '        .globl   ');
     wrtblks(bp, false, fl);
     writeln(prr, sp^.name^);
     wrtblks(bp, false, fl);
     writeln(prr, sp^.name^, ' = globals_start+', sp^.off:1)
   end else if k in ['l','p'] then begin
     wrtblks(bp, false, fl);
     writeln(prr, sp^.name^, ' = ', sp^.off:1)
   end
end;

virtual procedure assemble;

begin

  writeln('*** Procedure assemble not defined');
  halt

end;

procedure generate; (*generate segment of code*)
   var x: integer; (* label number *)
       again: boolean;
       ch1: char;
       ls: pstring;    
       ispc: boolean;  
       i, l: integer;   
       bp: pblock;
       sp: psymbol;
       ep: pextdsc;
       sgn: boolean;
       sn2: labbuf;
       snl2: 1..lablen;
       vt: vartabty;
       vi, vl: integer;
       ts: alfa;
       os: optstr;
       oi: 1..maxopt;
       ti: 1..maxtmp;
       tv: integer;
       cstp, cstp2, cstp3: cstptr;
       csttab: boolean;
       v: integer;
       r: real;
       s: settype;
       cs: packed array [1..1] of char;
       srcfil(maxflen): string; { name of input source file }
       p(fillen), n(fillen), e(fillen): string; { filename components }
       ad: address;
begin
   again := true; csttab := false;
   while again and not eofinp do begin
     getlin; { load next intermediate line }
     if not (ch in ['!', 'l', 'q', ' ', ':', 'o', 'g', 'b', 'e', 's', 'f',
                    'v', 't', 'n', 'x', 'c', 'p', 'r', 'z']) then
       error('unexpected line start');
     ch1 := ch; getnxt;
     case ch1 of
       '!': ;
       'l': begin parlab(x,ls); 
                  if ls <> nil then
                    error('Invalid intermediate');
                  if ch='=' then 
                    begin getnxt; getint(i); labelvalue := i; ispc := false end
                  else ispc := true;
                  update(x, ispc);
            end;
       'q': again := false;
       ' ': begin skpspc;
                  if not eolinp and (ch <> ' ') then assemble
            end;
       ':': begin { source line }
               getint(x); { get source line number }
               sline := x;
               if lindig then begin { gdb line diagnostic active }
                 { the first source line after a routine's prologue is
                   flagged so the debugger places routine breakpoints there,
                   where parameters have already been stored to the frame,
                   instead of at the routine entry where they read as
                   garbage }
                 emitline(x, prologue_pending);
                 prologue_pending := false
               end
            end;
       'o': begin { option }
              skpspc;
              repeat
                if not (ch in ['a'..'z', 'A'..'Z', '_']) then
                  error('No valid option found');
                getlab; if snl > optlen then error('Option is too long');
                for i := 1 to optlen do os[i] := sn[i];
                oi := 1;
                while (oi < maxopt) and (os <> opts[oi]) and (os <> optsl[oi]) do
                  oi := oi+1;
                if (os = opts[oi]) or (os = optsl[oi]) then begin
                  ch1 := chr(oi+ord('a')-1);
                  option[oi] := true; 
                  if ch = '-' then option[oi] := false;
                  if (ch = '-') or (ch = '+') then getnxt;
                  case oi of
                    7:  dodmplab   := option[oi];
                    8:  dosrclin   := option[oi];
                    11: doechlin   := option[oi];
                    14: dorecycl   := option[oi];
                    15: dochkovf   := option[oi];
                    16: dochkrpt   := option[oi];
                    13: donorecpar := option[oi];
                    17: dochkdef   := option[oi];
                    19: iso7185    := option[oi];
                    23: dodebug    := option[oi];
                    1:  dodbgflt   := option[oi];
                    6:  dodbgsrc   := option[oi];
                    5:  dodckout   := option[oi];
                    9:  dochkvbk   := option[oi];
                    28: domrklin   := option[oi];
                    29: amd64_sysv := option[oi];
                    31: begin
                          { the windows flag affects emission before this
                            point (the .debug_line section header written
                            for the source file line), so it must arrive on
                            the command line; the intermediate option only
                            validates it }
                          if option[oi] <> windows then
                            error('win64 option must be given on command line');
                          windows := option[oi]
                        end;
                    32: arm64_sysv := option[oi];
                    2:; 3:; 4:; 12:; 20:; 21:; 22:;
                    24:; 25:; 26:; 10:; 18:; 27:; 30:; 33:;
                  end
                end else error('No valid option found');
                skpspc
              until not (ch in ['a'..'z']);
              { each code generator declares the calling convention family
                it requires (amd64: exactly one of SYS V or Windows x64;
                arm64: AAPCS64) or the plain stack model parameter layout;
                reject a mismatched intermediate up front, before any code
                is generated, rather than emitting a mismatched object that
                crashes at run }
              if convreq then begin
                if not (amd64_sysv or windows) then
                  error('Calling convention mismatch');
                if amd64_sysv and windows then
                  error('Calling convention mismatch');
                if arm64_sysv then
                  error('Calling convention mismatch')
              end else if convarm then begin
                if not arm64_sysv then
                  error('Calling convention mismatch');
                if amd64_sysv or windows then
                  error('Calling convention mismatch')
              end else begin
                if amd64_sysv or windows or arm64_sysv then
                  error('Calling convention mismatch')
              end
            end;
       'g': begin getint(i); gblsiz := i end; { set globals space }
       'b': begin { block start }
              skpspc;
              if not (ch in ['p', 'm', 'r', 'f']) then
                error('Block type is invalid');
              ch1 := ch; { save block type }
              getnxt; skpspc; getsds; sn2 := sn; snl2 := snl; cvtsds;
              new(bp); bp^.name := extract(sn, 1, len(sn));
              { get basename, without type }
              l := 2; bp^.short := true;
              while (l < lablen) and (sn[l] <> '$') do l := l+1;
              if sn[l] = '$' then bp^.bname := extract(sn, 1, l-1)
              else begin
                bp^.bname := extract(sn, 1, len(sn)); { just use whole name }
                bp^.short := false
              end;
              bp^.tmpnam := copy(bp^.bname^); { copy to temp id }
              ts := '$_tmpspc  '; l := max(bp^.tmpnam^);
              for i := 1 to 8 do begin cs[1] := ts[i]; bp^.tmpnam := cat(bp^.tmpnam, cs) end; 
              bp^.symbols := nil;
              bp^.incnxt := nil;
              bp^.fnendlab := 0;
              case ch1 of { block type }
                'p': bp^.btyp := btprog;
                'm': bp^.btyp := btmod;
                'r': bp^.btyp := btproc;
                'f': bp^.btyp := btfunc
              end;
              bp^.en := 1; { set default encounter number }
              if blkstk <> nil then begin
                { process block inclusions }
                bp^.en := fndovrmax(bp^.bname^, blkstk^.incnxt)+1;
                bp^.incnxt := blkstk^.incnxt; { insert to list }
                blkstk^.incnxt := bp
              end;
              bp^.parent := blkstk; { set parent entry }
              { put onto block stack }
              bp^.next := blkstk; blkstk := bp;
              if ch1 in ['p', 'm'] then begin
                modnam := bp^.bname;
                preamble
              end;
              level := level+1; { count block levels }
              bp^.lvl := level { set }
            end;
       'e': begin 
              skpspc;
              if not (ch in ['p', 'm', 'r', 'f']) then
                error('Block type is invalid');
              if ch = 'p' then postamble;
              if blkstk = nil then error('System error');
              bp := blkstk;
              blkstk := blkstk^.next;
              bp^.next := blklst;
              blklst := bp;
              level := level-1 { count block levels }
            end;
      's': begin { symbol }
             getlab;
             new(sp); sp^.name := extract(sn, 1, len(sn));
             sn2 := sn; snl2 := snl;
             skpspc;
             if not (ch in ['g', 'l','p','f','c']) then
               error('Symbol type is invalid');
             if ch = 'g' then sp^.styp := stglobal
             else if ch = 'p' then sp^.styp := stparam
             else sp^.styp := stlocal;
             ch1 := ch;
             getnxt;
             skpspc;
             if not (ch in ['0'..'9','-']) then
               error('No offset found');
             sgn := ch = '-'; if ch = '-' then getnxt;
             ad := 0; while ch in ['0'..'9'] do
               begin
                 if ad <= maxstr div 10 then
                   ad := ad*10+ord(ch)-ord('0')
                 else error('Symbol offset > max');
                 getnxt
               end;
             if sgn then ad := -ad;
             sp^.off := ad; getsds;
             sp^.digest := extract(sn, 1, len(sn));
             emitsym(blkstk, sp, ch1);
             { place in block symbol list }
             sp^.next := blkstk^.symbols;
             blkstk^.symbols := sp
           end;
       'f': ; { source error count (unused) }
       'v': begin { variant logical table }
             skpspc;
             if ch <> 'l' then error('Label format error');
             getnxt; parlab(x,ls); 
             getint(vl);
             for vi := 1 to vl do getint(vt[vi]);
             emitvartab(x, vt, vl)
            end;
       't': begin { template }
             skpspc;
             if ch <> 'l' then
               error('Label format error');
             getnxt; parlab(x,ls);
             if ls <> nil then
               error('Invalid intermediate');
             getint(l);
             new(cstp2); cstp2^.ct := ctmp; cstp2^.next := csttbl; 
             csttbl := cstp2;
             cstp2^.tsize := l; cstp2^.tn := x; ti := 1;
             while not eolinp do begin
               if ti = maxtmp then error('Too many template indexes');
               getint(tv); cstp2^.ta[ti] := tv; 
               ti := ti+1;
               { dump remainer }
               while not eolinp and (ch <= ' ') do getnxt
             end
           end;
      'n': begin { start constant table }
             if csttab then
               error('Already in constant table');
             csttab := true; { flag in table }
             skpspc;
             if ch <> 'l' then error('Label format error');
             getnxt; parlab(x,ls);
             getint(l); { note the size is unused }
             new(cstp); cstp^.ct := ctab; cstp^.tb := nil; 
             cstp^.next := csttbl; csttbl := cstp;
             cstp^.csize := l; cstp^.cn := x; cstp^.cs := ls
             { note mixed constants with other operands is
               neither encouraged nor forbidden }
           end;
      'x': begin
             if not csttab then
               error('No constant table active');
             cstp2 := cstp^.tb; cstp^.tb := nil;
             while cstp2 <> nil do begin
               cstp3 := cstp2; cstp2 := cstp2^.next;
               cstp3^.next := cstp^.tb; cstp^.tb := cstp3
             end;
             csttab := false
           end;
      'c': begin
             if not csttab then error('No constant table active');
             skpspc;
             if not (ch in ['i','r','h','p','s','c','b','x'])
               then error('Invalid const table type');
             ch1 := ch; getnxt;
             case ch1 of { constant type }
               'i': begin
                      getint(v); new(cstp2); 
                      cstp2^.ct := cint; cstp2^.next := cstp^.tb; 
                      cstp^.tb := cstp2; cstp2^.i := v; cstp2^.intn := 0
                    end;
               'r': begin
                      getreal(r); new(cstp2); 
                      cstp2^.ct := creal; cstp2^.next := cstp^.tb; 
                      cstp^.tb := cstp2; cstp2^.r := r; cstp2^.realn := 0
                    end;
               'h': begin { sreal }
                      getreal(r); new(cstp2); 
                      cstp2^.ct := csrl; cstp2^.next := cstp^.tb; 
                      cstp^.tb := cstp2; cstp2^.sr := r; cstp2^.srn := 0
                    end;
               'p': begin
                      getcset(cstp2);
                      cstp2^.next := cstp^.tb; cstp^.tb := cstp2
                    end;
               's': begin
                      skpspc;
                      if ch <> '''' then error('quote expected for string');
                      getnxt; i := 1;
                      while ch<>'''' do
                        begin sn[i] := ch; i := i+1; getnxt end;
                      new(cstp2); cstp2^.ct := cstr;
                      cstp2^.next := cstp^.tb; cstp^.tb := cstp2;
                      cstp2^.str := extract(sn, 1, len(sn)); cstp2^.strl := i-1; 
                      cstp2^.strn := 0
                    end;
               'c': begin
                      { chars are output as values }
                      getint(i); new(cstp2); 
                      cstp2^.ct := cchr; cstp2^.next := cstp^.tb; 
                      cstp^.tb := cstp2; cstp2^.c := i; cstp2^.chrn := 0
                    end;
               'b': begin
                      { booleans are output as values }
                      getint(i); new(cstp2); 
                      cstp2^.ct := cbol; cstp2^.next := cstp^.tb; 
                      cstp^.tb := cstp2; cstp2^.b := i; cstp2^.boln := 0
                    end;
               'x': begin
                      getint(v); new(cstp2); 
                      cstp2^.ct := cvalx; cstp2^.next := cstp^.tb; 
                      cstp^.tb := cstp2; cstp2^.x := v; cstp2^.valxn := 0
                    end;
             end
           end;
      'r': begin
             if not csttab then error('No constant table active');
             new(cstp2); cstp2^.ct := crst; 
             cstp2^.next := cstp^.tb; cstp^.tb := cstp2
           end;
      'p': begin { filename and path }
             skpspc;
             for i := 1 to max(srcfil) do srcfil[i] := ' ';
             skpspc; i := 1;
             while ch <> ' ' do begin
               srcfil[i] := ch; getnxt; i := i+1;
               if i = max(srcfil) then error('filename to long')
             end;
             services.brknam(srcfil, p, n, e);
             { the assembler treats a backslash in a string as an escape
               lead-in, which garbles windows paths ("\t" becomes a tab
               character); emit forward slashes, which the assembler, gdb
               and windows itself all accept }
             for i := 1 to max(srcfil) do
               if srcfil[i] = chr(92) then srcfil[i] := '/';
             if domrklin then begin
               emitfile(srcfil, n, e);
               lindig := true { set line diagnostic active for gdb }
             end
           end;
      'z': begin { external descriptor }
             skpspc; getint(x); { get external type }
             skpspc; getint(i); { get conversion type }
             skpspc; getsds; cvtsds; { get qualified name }
             new(ep); ep^.name := extract(sn, 1, snl);
             ep^.etyp := x; ep^.conv := i;
             ep^.next := extlst; extlst := ep
           end;
    end
  end
end; (*generate*)

procedure dmptmp(var f: text);
var p: tmpptr;
begin 
  write(f, 'Temps list: ');
  p := tmplst;
  while p <> nil do begin write(f, p^.off); p := p^.next end;
  writeln(f)
end;

procedure gettmp(var a: address; len: address);
var p, fp: tmpptr;
begin
  fp := nil; p := tmplst; alignu(stackal, len);
  while p <> nil do begin if not p^.occu and (p^.len = len) then fp := p; p := p^.next end;
  if fp = nil then begin
    if tmpfre <> nil then begin fp := tmpfre; tmpfre := tmpfre^.next end
    else new(fp); 
    fp^.next := tmplst; tmplst := fp;
    tmpspc := tmpspc+len; tmpoff := tmpoff-len; fp^.off := tmpoff;
    fp^.len := len
  end;
  fp^.occu := true; 
  a := fp^.off;
  { uncomment for diagnostic }
  {
  writeln(prr, '# gettmp: address: ', a:1)
  }
end;

procedure puttmp(a: address);
var p, fp: tmpptr;
begin
  { uncomment for diagnostic }
  {
  writeln(prr, '# puttmp: address: ', a:1);
  }
  fp := nil; p := tmplst;
  while p <> nil do begin if p^.off = a then fp := p; p := p^.next end;
  if fp = nil then error('System error: tmp addr');
  fp^.occu := false
end;

procedure deltmp;
var p: tmpptr;
begin
  if tmplst <> nil then begin
    p := tmplst;
    while p^.next <> nil do p := p^.next;
    p^.next := tmpfre
  end else tmpfre := tmplst;
  tmplst := nil
end;

procedure pshstk(ep: expptr);
begin
  ep^.next := estack; estack := ep; stacklvl := stacklvl+1
end;

procedure popstk(var ep: expptr);
begin
  if estack = nil then error('Expression underflow');
  ep := estack; estack := estack^.next; ep^.next := nil; 
  stacklvl := stacklvl-1
end;

function depth: integer;
var ep: expptr; c: integer;
begin
  c := 0; ep := estack;
  while ep <> nil do begin c := c+1; ep := ep^.next end;
  depth := c
end;

procedure labelsearch(var def: boolean; var val: integer; var sp: pstring; 
                     var blk: pblock);
var x: integer; flp: flabelp;
begin def := false; val := 0; flp := nil; blk := nil; skpspc; 
 if ch <> 'l' then error('Label format error');
 getnxt; parlab(x,sp);
 if sp <> nil then begin { far label }
   new(flp); flp^.next := flablst; flablst := flp; flp^.ref := sp
 end else begin { near label }
   if labeltab[x].ref = nil then putlabel(x);
   sp := labeltab[x].ref; def := labeltab[x].st = defined; 
   val := labeltab[x].val; blk := labeltab[x].blk
 end
end;(*labelsearch*)

procedure getname(var name: alfa);
var i: alfainx;
begin
 if eofinp then error('Unexpected eof on input');
 for i := 1 to maxalfa do word[i] := ' ';
 i := 1; { set 1st character of word }
 if not (ch in ['a'..'z']) then error('No operation label');
 while ch in ['a'..'z','0'..'9'] do begin
   if i = maxalfa then error('Opcode label is too long');
   word[i] := ch;
   i := i+1;
   getnxt { next character }
 end;
 pack(word,1,name)
end; (*getname*)

{ The real instructions have a form for sreal, with s after the name, and a
  form for lreal, with l after the name. Here the lreal is a real, so its
  instructions are the real ones. The sreal is a real when loaded, so only
  its instructions that load and store it, that convert to it and that give
  a result of it are different, and the others are the real ones. This finds
  the name to generate for. An instruction of sreal whose result is to be
  rounded to what an sreal holds returns as the real instruction with nrw
  set, and nrrs is generated after it. An instruction that does nothing
  returns as lsp, which generates nothing. }
procedure rlname(var name: alfa; var nrw: boolean);
var n: integer; c: char; b: alfa; i: alfainx;
function isb(view s: string): boolean;
var i: integer; m: boolean;
begin
  m := true;
  for i := 1 to maxalfa do
    if i <= max(s) then begin if b[i] <> s[i] then m := false end
    else if b[i] <> ' ' then m := false;
  isb := m
end;
procedure setn(view s: string);
var i: integer;
begin
  for i := 1 to maxalfa do if i <= max(s) then name[i] := s[i]
                           else name[i] := ' '
end;
begin
  nrw := false;
  n := 0; for i := 1 to maxalfa do if name[i] <> ' ' then n := i;
  if n >= 4 then begin
    c := name[n];
    if (c = 's') or (c = 'l') then begin
      b := name; b[n] := ' '; { base name }
      if isb('wdr') or isb('wdo') or (isb('nrr') and (c = 'l')) then
        setn('lsp')
      else if isb('equr') or isb('neqr') or isb('geqr') or isb('grtr') or
              isb('leqr') or isb('lesr') or isb('ngr') or isb('abr') or
              isb('retr') or isb('trc') or isb('rnd') then name := b
      else if isb('adr') or isb('sbr') or isb('mpr') or isb('dvr') or
              isb('sqr') or isb('ldcr') then begin
        name := b; nrw := c = 's'
      end else if (c = 'l') and 
                  (isb('lodr') or isb('ldor') or isb('ltcr') or isb('indr') or
                   isb('strr') or isb('sror') or isb('stor') or isb('flt') or
                   isb('flo')) then name := b
    end
  end
end;

procedure deltre(ep: expptr);
begin
 if ep^.l <> nil then deltre(ep^.l); 
 if ep^.r <> nil then deltre(ep^.r);
 if ep^.x1 <> nil then deltre(ep^.x1);
 if ep^.sl <> nil then deltre(ep^.sl);
 if ep^.cl <> nil then deltre(ep^.cl);
 if ep^.al <> nil then deltre(ep^.al);
 if ep^.pl <> nil then deltre(ep^.pl);
 if ep^.next <> nil then deltre(ep^.next);
 putexp(ep)
end;

procedure dmpety(var f: text; ep: expptr; r1, r2: reg);
begin
 write(prr, ep^.sline:6, ': ', ep^.iline:6, ': ');
 write(f, ep^.op:3, ': ', instab[ep^.op].instr:4, ' ');
 if ep^.op = 15{csp} then write(f, ep^.q:1, ': ', sfptab[ep^.q].sptable:4) 
 else if ep^.op in [123{ldci},126{ldcb},127{lccc}] then write(f, ep^.vi:1)
 else write(f, ep^.q:1);
 if r1 <> rgnull then begin write(prr, ' dr1: '); wrtreg(prr, r1) end;
 if r2 <> rgnull then begin write(prr, ' dr2: '); wrtreg(prr, r2) end;
 if ep^.r1 <> rgnull then begin write(f, ' r1: '); wrtreg(f, ep^.r1) end;
 if ep^.r1a <> 0 then write(f, ' r1a: ', ep^.r1a:1); 
 if ep^.r2 <> rgnull then begin write(f, ' r2: '); wrtreg(f, ep^.r2) end;
 if ep^.r2a <> 0 then write(f, ' r2a: ', ep^.r2a:1);
 if ep^.r3 <> rgnull then begin write(f, ' r3: '); wrtreg(f, ep^.r3) end;
 if ep^.r3a <> 0 then write(f, ' r3a: ', ep^.r3a:1);
 if ep^.t1 <> rgnull then begin write(f, ' t1: '); wrtreg(f, ep^.t1) end;
 if ep^.t1a <> 0 then write(f, ' t1a: ', ep^.t1a:1);
 if ep^.t2 <> rgnull then begin write(f, ' t2: '); wrtreg(f, ep^.t2) end;
 if ep^.t2a <> 0 then write(f, ' t2a: ', ep^.t2a:1);
 write(f, ' rs: '); wrtregs(f, ep^.rs, true) 
end;

overload procedure dmpety(var f: text; ep: expptr);
begin dmpety(f, ep, rgnull, rgnull) end;

overload procedure dmpety(var f: text; ep: expptr; r1: reg);
begin dmpety(f, ep, r1, rgnull) end;

procedure dmptrel(ep: expptr; lvl: integer);
var l: expptr;
begin
 write(prr, '# ', ' '); dmpety(prr, ep); writeln(prr);
 if ep^.l <> nil then begin
   writeln(prr, '# ', ' ': lvl, 'Left:');
   dmptrel(ep^.l, lvl+3);
 end;
 if ep^.r <> nil then begin
   writeln(prr, '# ', ' ': lvl, 'right:');
   dmptrel(ep^.r, lvl+3);
 end;
 if ep^.x1 <> nil then begin
   writeln(prr, '# ', ' ': lvl, 'xtra1:');
   dmptrel(ep^.x1, lvl+3);
 end;
 if ep^.sl <> nil then begin
   writeln(prr, '# ', ' ': lvl, 'call start:');
   dmptrel(ep^.sl, lvl+3);
 end;
 if ep^.cl <> nil then begin
   writeln(prr, '# ', ' ': lvl, 'tag checks:');
    l := ep^.cl;
    while l <> nil do begin
      dmptrel(l, lvl+3);
      l := l^.next
    end
 end;
 if ep^.al <> nil then begin
   writeln(prr, '# ', ' ': lvl, 'attached:');
   dmptrel(ep^.al, lvl+3);
 end;
 if ep^.pl <> nil then begin
   l := ep^.pl;
   while l <> nil do begin
     writeln(prr, '# ', ' ': lvl, 'Parameter:');
     dmptrel(l, lvl+3);
     l := l^.next
   end
 end
end;

procedure dmptre(ep: expptr);
begin
 writeln(prr, '#    expr:');
 dmptrel(ep, 1)
end;

procedure dmplst(ep: expptr);
begin
 while ep <> nil do begin
   dmptre(ep);
   ep := ep^.next
 end
end;

procedure dmpstk(var f: text);
var ep: expptr; sl: integer;
begin
 ep := estack; sl := -1;
 while ep <> nil do begin
   write(f, 'Stack ', sl:3); dmpety(f, ep); writeln(f);
   ep := ep^.next; sl := sl-1
 end
end;

procedure botstk;
begin
 if estack <> nil then begin
   writeln;
   writeln('*** Program translation error: [', sline:1, ',', iline:1, '] Stack balance');
   writeln;
   writeln('Contents of stack:');
   dmpstk(output);
   errret := true; { set there was an error }
   abort
 end
end;

{ Interpret instruction macro string and write to output.
 The macros are:
 $0 - Immediate integer 1
 $1 - Immediate integer 2
 $s - Immediate symbol
 %1 - Register 1, l postfix means lower
 %2 - register 2, l postfix means lower
 ^0 - Immediate integer 1 without leader
 ^1 - Immediate integer 2 without leader
 @s - Symbol
 @g - Global symbol from integer 1 (by offset)
 @l - Local symbol from integer 1 (by offset)

 A '#' followed by a space starts the comment field (the x86 dialect); a
 '#' followed by anything else is literal text (the arm64 immediate
 prefix; arm64 templates comment with '//', which passes through as
 ordinary text). Literal '+' and '-' likewise pass through, so arm64
 immediates such as #-16 emit as written.
}
procedure wrtins(view si: string; i1, i2: integer; r1, r2: reg; view sn: string);
var i, j: integer;

function cur: char;
begin if i > max(si) then cur := ' ' else cur := si[i] end;

function looka: char;
begin if i+1 > max(si) then looka := ' ' else looka := si[i+1] end;

procedure next;
begin if i > max(si) then error('Error in instruction     '); i := i+1 end;
 
begin
 i := 1; j := 1;
 { write any label }
 while cur <> ' ' do begin write(prr, cur); next; j := j+1 end;
 write(prr, ' '); j := j+1;
 while j <= opcspc do begin write(prr, ' '); j := j+1 end;
 while (cur = ' ') and (i < max(si)) do next; { skip spaces }
 { write opcode }
 while cur <> ' ' do begin write(prr, cur); next; j := j+1 end;
 write(prr, ' '); j := j+1;
 while j <= parspc do begin write(prr, ' '); j := j+1 end;
 while (cur = ' ') and (i < max(si)) do next; { skip spaces }
 { parse parameters and macros }
 while i <= max(si) do begin
   { a '#' followed by a space starts the comment field; a '#' followed by
     anything else is literal text (an arm64 immediate prefix, where the
     template comments use '//' instead) and macro processing continues }
   if (cur = '#') and (looka = ' ') then begin
     while j <= cmtspc do begin write(prr, ' '); j := j+1 end;
     j := max(si);
     while (si[j] = ' ') and (j > 1) do j := j-1;
     while i <= j do begin write(prr, cur); next end;
     i := max(si)+1;
   end else begin
     if cur = '$' then begin next; write(prr, '$'); j := j+1;
       if cur = '0' then begin write(prr, i1:1); j := j+digits(i1) end
       else if cur = '1' then begin write(prr, i2:1); j := j+digits(i2) end
       else if cur = 's' then begin write(prr, sn); j := j+len(sn) end
       else begin write(prr, cur); j := j+1 end
     end else if cur = '%' then begin next; 
       if regprefix then begin write(prr, '%'); j := j+1 end;
       if cur = '1' then begin
         if looka = 'l' then begin wrtbreg(prr, r1); next; j := j+bregl(r1) end
         else begin wrtreg(prr, r1); j := j+regl(r1) end
       end else if cur = '2' then begin
         if looka = 'l' then begin wrtbreg(prr, r2); next; j := j+bregl(r2) end
         else begin wrtreg(prr, r2); j := j+regl(r2) end
       end else begin write(prr, cur); j := j+1 end
     end else if cur = '^' then begin next;
       if cur = '0' then begin write(prr, i1:1); j := j+digits(i1) end
       else if cur = '1' then begin write(prr, i2:1); j := j+digits(i1) end
       else begin write(prr, cur);  j := j+1 end
     end else if cur = '@' then begin next;
       if cur = 's' then begin write(prr, sn); j := j+len(sn) end
       else if cur = 'g' then wrtgbl(prr, i1, j)
       else if cur = 'l' then wrtlcl(prr, i2, i1, j)
       else begin write(prr, cur); j := j+1 end
     end else begin write(prr, cur);  j := j+1 end;
     next
   end
 end;
 writeln(prr)
end;

overload procedure wrtins(view si: string);
begin wrtins(si, 0, 0, rgnull, rgnull, '') end;

overload procedure wrtins(view si: string; i1, i2: integer);
begin wrtins(si, i1, i2, rgnull, rgnull, '') end;

overload procedure wrtins(view si: string; i1, i2: integer; r1, r2: reg);
begin wrtins(si, i1, i2, r1, r2, '') end;

overload procedure wrtins(view si: string; r1, r2: reg; view sn: string);
begin wrtins(si, 0, 0, r1, r2, sn) end;

overload procedure wrtins(view si: string; r1, r2: reg);
begin wrtins(si, 0, 0, r1, r2, '') end;

overload procedure wrtins(view si: string; r1: reg);
begin wrtins(si, 0, 0, r1, rgnull, '') end;

overload procedure wrtins(view si: string; i1, i2: integer; r1: reg);
begin wrtins(si, i1, i2, r1, rgnull, '') end;

overload procedure wrtins(view si: string; r1: reg; view sn: string);
begin wrtins(si, 0, 0, r1, rgnull, sn) end;

overload procedure wrtins(view si: string; i1: integer);
begin wrtins(si, i1, 0, rgnull, rgnull, '') end;

overload procedure wrtins(view si: string; i1: integer; r1, r2: reg);
begin wrtins(si, i1, 0, r1, r2, '') end;

overload procedure wrtins(view si: string; i1: integer; r1: reg);
begin wrtins(si, i1, 0, r1, rgnull, '') end;

overload procedure wrtins(view si: string; i1: integer; r1, r2: reg; view sn: string);
begin wrtins(si, i1, 0, r1, r2, sn) end;

overload procedure wrtins(view si: string; i1: integer; r1: reg; view sn: string);
begin wrtins(si, i1, 0, r1, rgnull, sn) end;

overload procedure wrtins(view si: string; view sn: string);
begin wrtins(si, 0, 0, rgnull, rgnull, sn) end;

overload procedure wrtins(view si: string; i1, i2: integer; view sn: string);
begin wrtins(si, i1, i2, rgnull, rgnull, sn) end;

overload procedure wrtins(view si: string; i1: integer; view sn: string);
begin wrtins(si, i1, 0, rgnull, rgnull, sn) end;

procedure gencst;
var r: record case boolean of

       true:  (s: settype);
       false: (b: packed array [1..setsize] of byte);

    end;
procedure gencstlst(cp: cstptr); forward;
procedure gencstety(cp: cstptr);
var i: integer;
    sp: cstptr;
    ti: 1..maxtmp;
    { overlay a real onto an integer to emit its exact IEEE bit pattern }
    ro: record case boolean of
          true:  (rv: real);
          false: (iv: integer)
        end;
begin
  case cp^.ct of
    cstr: begin
      write(prr, '        .ascii  "');
      writeq(prr, cp^.str^, cp^.strl);
      writeln(prr, '"') 
    end;
    { Emit the real as its exact 8 byte IEEE bit pattern via .quad rather than
      as decimal text via .double. Decimal text at the default precision does
      not round trip a double (17 significant figures are needed), which shifts
      constants near the ends of the range by up to one ulp. .quad of the bits
      and .double of the value occupy the same 8 bytes, so this is exact. }
    creal: begin
      ro.rv := cp^.r;
      writeln(prr, '        .quad   ', ro.iv:1, ' /* double ', cp^.r, ' */')
    end;
    csrl: writeln(prr, '        .float  ', cp^.sr);
    cset: begin
      sp := cp;
      while sp <> nil do begin
        write(prr, '        .byte   ');
        r.s := sp^.s;
        for i := 1 to setsize do begin
          write(prr, r.b[i]:1); if i < setsize then write(prr, ',') 
        end;
        writeln(prr);
        sp := sp^.sx
      end
    end;
    ctmp: begin
      for ti := 1 to cp^.tsize do
        writeln(prr, '        .quad    ', cp^.ta[ti])
    end;
    ctab: gencstlst(cp^.tb);
    cint: writeln(prr, '        .quad   ', cp^.i:1);
    cchr: writeln(prr, '        .byte   ', cp^.c:1);
    cbol: writeln(prr, '        .byte   ', cp^.b:1);
    cvalx: writeln(prr, '        .byte   ', cp^.x:1);
    crst: ;
  end
end;
procedure gencstlst(cp: cstptr);
var ad: address;
procedure align(a: integer);
begin
  while (ad mod a) <> 0 do begin
    writeln(prr, '        .byte   0');
    ad := ad+1
  end
end;
begin { gencstlst }
  ad := 0;
  while cp <> nil do begin
    case cp^.ct of
      cstr: ad := ad+cp^.strl;
      creal: begin align(realal); ad := ad+realsize end;
      csrl: begin align(srealal); ad := ad+srealsize end;
      cset: begin align(setal); ad := ad+cp^.sl end;
      ctmp: ad := ad+(cp^.tsize+1)*intsize;
      ctab: ad := ad+cp^.csize;
      cint: begin align(intal); ad := ad+intsize end;
      cchr: begin align(charal); ad := ad+charsize end;
      cbol: begin align(boolal); ad := ad+boolsize end;
      cvalx: ad := ad+1;
      crst: ad := 0;
    end;
    gencstety(cp);
    cp := cp^.next
  end
end;
begin
  while csttbl <> nil do begin
    case csttbl^.ct of
      cstr: writeln(prr, 'string', csttbl^.strn:1, ':');
      creal: writeln(prr, 'real', csttbl^.realn:1, ':');
      cset: writeln(prr, 'set', csttbl^.setn:1, ':');
      ctmp: begin
        writeln(prr, 'template', csttbl^.tn:1, ':');
        write(prr, modnam^); writeln(prr, '.', csttbl^.tn:1, ':')
      end;
      ctab: begin
        { a table with a name has no number of its own }
        if csttbl^.cs <> nil then begin
          writeln(prr, '        .globl  ', csttbl^.cs^);
          writeln(prr, csttbl^.cs^, ':')
        end else begin 
          writeln(prr, 'constant_table', csttbl^.cn:1, ':');
          write(prr, modnam^); write(prr, '.'); write(prr, csttbl^.cn:1, ':')
        end
      end;
      cint: writeln(prr, 'value', csttbl^.intn:1, ':');
      cchr: writeln(prr, 'character', csttbl^.chrn:1, ':');
      cbol: writeln(prr, 'boolean', csttbl^.boln:1, ':');
      cvalx: writeln(prr, 'byte_value', csttbl^.valxn:1, ':');
      crst: ;
    end;
    gencstety(csttbl);
    csttbl := csttbl^.next
  end
end;

{ translate intermediate file }
{ constants section, what follows the code. The default jumps over the
  constants placed in the code section, writes the module name and the real
  constants the generated code references, the constant tables from the
  intermediate (gencst), then realigns and lands the jump. }
virtual procedure emitcst;
begin
   writeln(prr, '#');
   writeln(prr, '# Constants section');
   writeln(prr, '#');
   jmpfwd;
   writeln(prr, 'modnam:');
   write(prr, '        .string  "'); write(prr, modnam^); writeln(prr, '"');
   writeln(prr, 'real_zero:');
   writeln(prr, '        .double  0.0');
   writeln(prr, 'real_int_max:');
   writeln(prr, '        .double  9223372036854775807');
   writeln(prr, 'real_int_min:');
   writeln(prr, '        .double  -9223372036854775807');
   gencst;
   codealign;
   writeln(prr, '1:')
end;

{ globals section: the zeroed area the program's globals occupy. }
virtual procedure emitgbl;
begin
   writeln(prr, '        .bss');
   writeln(prr, '#');
   writeln(prr, '# Globals section');
   writeln(prr, '#');
   writeln(prr, 'globals_start:');
   writeln(prr, '        .zero ', gblsiz:1)
end;

{ *************************************************************************** }
{                                                                             }
{                         DWARF debug info generation                         }
{                                                                             }
{ *************************************************************************** }

{ get next DWARF label number }
function dwlnxt: integer;
begin
  dwlabnum := dwlabnum+1; dwlnxt := dwlabnum
end;

{ write a DWARF label definition }
procedure dwldef(n: integer);
begin
  write(prr, '.Ldw', n:1, ':')
end;

{ write a DWARF label reference (4-byte section-relative) }
procedure dwlref(n: integer);
begin
  writeln(prr, '        .long   .Ldw', n:1, ' - .Ldw_info_start')
end;

{ find or add string to DWARF string table, return label number }
function dwaddstr(s: pstring): integer;
var p: pdwstr; fnd: boolean;
begin
  p := dwstrs; fnd := false;
  while (p <> nil) and not fnd do begin
    if compcp(p^.s^, s^) then begin dwaddstr := p^.labnum; fnd := true end
    else p := p^.next
  end;
  if not fnd then begin
    { not found, add new entry }
    new(p); p^.s := s; p^.labnum := dwlnxt;
    p^.next := dwstrs; dwstrs := p;
    dwaddstr := p^.labnum
  end
end;

{ write a string reference attribute (DW_FORM_strp) }
{ A reference into another debug section must be section relative on
  windows/COFF (.secrel32): a .long there is a 32 bit absolute relocation,
  which the linker faults when the debug sections land beyond 32 bit range. }
procedure dwstrref(s: pstring);
begin
  if windows then
    writeln(prr, '        .secrel32   .Ldw', dwaddstr(s):1)
  else
    writeln(prr, '        .long   .Ldw', dwaddstr(s):1)
end;

{ DWARF abbreviation table constants }
const
  { abbreviation codes }
  dwab_cu          = 1;  { compile unit }
  dwab_bastyp      = 2;  { base type }
  dwab_subprog     = 3;  { subprogram with children }
  dwab_gvar        = 4;  { global variable }
  dwab_lvar        = 5;  { local variable }
  dwab_fparam      = 6;  { formal parameter }
  dwab_ptrtyp      = 7;  { pointer type }
  dwab_arrtyp      = 8;  { array type with children }
  dwab_subrntyp    = 9;  { subrange type }
  dwab_structyp    = 10; { structure/record type with children }
  dwab_member      = 11; { record member }
  dwab_enumtyp     = 12; { enumeration type with children }
  dwab_enumer      = 13; { enumerator }
  dwab_settyp      = 14; { set type }
  dwab_filetyp     = 15; { file type }
  dwab_varpart     = 16; { variant part with children }
  dwab_variant     = 17; { variant with children }
  dwab_subprogn    = 18; { subprogram without children }
  dwab_unspectyp   = 19; { unspecified type }
  dwab_subrntyp8   = 20; { subrange type, data8 bounds }
  dwab_ptrtyp_void = 21; { pointer type, void (no target type) }

  { DWARF tag numbers }
  dwtag_cu           = 17;  { DW_TAG_compile_unit: $11 }
  dwtag_bastyp       = 36;  { DW_TAG_base_type: $24 }
  dwtag_subprog      = 46;  { DW_TAG_subprogram: $2e }
  dwtag_var          = 52;  { DW_TAG_variable: $34 }
  dwtag_fparam       = 5;   { DW_TAG_formal_parameter: $05 }
  dwtag_ptrtyp       = 15;  { DW_TAG_pointer_type: $0f }
  dwtag_arrtyp       = 1;   { DW_TAG_array_type: $01 }
  dwtag_subrntyp     = 33;  { DW_TAG_subrange_type: $21 }
  dwtag_structyp     = 19;  { DW_TAG_structure_type: $13 }
  dwtag_member       = 13;  { DW_TAG_member: $0d }
  dwtag_enumtyp      = 4;   { DW_TAG_enumeration_type: $04 }
  dwtag_enumer       = 40;  { DW_TAG_enumerator: $28 }
  dwtag_settyp       = 32;  { DW_TAG_set_type: $20 }
  dwtag_filetyp      = 41;  { DW_TAG_file_type: $29 }
  dwtag_varpart      = 51;  { DW_TAG_variant_part: $33 }
  dwtag_variant      = 25;  { DW_TAG_variant: $19 }
  dwtag_unspectyp    = 59;  { DW_TAG_unspecified_type: $3b }

  { DWARF attribute numbers }
  dwat_name          = 3;   { DW_AT_name: $03 }
  dwat_byte_size     = 11;  { DW_AT_byte_size: $0b }
  dwat_low_pc        = 17;  { DW_AT_low_pc: $11 }
  dwat_high_pc       = 18;  { DW_AT_high_pc: $12 }
  dwat_language      = 19;  { DW_AT_language: $13 }
  dwat_discr         = 21;  { DW_AT_discr: $15 }
  dwat_discr_value   = 22;  { DW_AT_discr_value: $16 }
  dwat_encoding      = 62;  { DW_AT_encoding: $3e }
  { nb: DW_AT_encoding = $3e = 62 decimal }
  dwat_frame_base    = 64;  { DW_AT_frame_base: $40 }
  dwat_location      = 2;   { DW_AT_location: $02 }
  dwat_type          = 73;  { DW_AT_type: $49 }
  dwat_upper_bound   = 47;  { DW_AT_upper_bound: $2f }
  dwat_lower_bound   = 34;  { DW_AT_lower_bound: $22 }
  dwat_data_member_location = 56; { DW_AT_data_member_location: $38 }
  dwat_const_value   = 28;  { DW_AT_const_value: $1c }
  dwat_producer      = 37;  { DW_AT_producer: $25 }
  dwat_stmt_list     = 16;  { DW_AT_stmt_list: $10 }

  { DWARF form numbers }
  dwform_addr        = 1;   { DW_FORM_addr: $01 }
  dwform_data1       = 11;  { DW_FORM_data1: $0b }
  dwform_data2       = 5;   { DW_FORM_data2: $05 }
  dwform_data8       = 7;   { DW_FORM_data8: $07 }
  dwform_sdata       = 13;  { DW_FORM_sdata: $0d }
  dwform_udata       = 15;  { DW_FORM_udata: $0f }
  dwform_ref4        = 19;  { DW_FORM_ref4: $13 }
  dwform_strp        = 14;  { DW_FORM_strp: $0e }
  dwform_exprloc     = 24;  { DW_FORM_exprloc: $18 }
  dwform_sec_offset  = 23;  { DW_FORM_sec_offset: $17 }

  { DWARF encoding values }
  dwate_addr         = 1;   { DW_ATE_address }
  dwate_boolean      = 2;   { DW_ATE_boolean }
  dwate_float        = 4;   { DW_ATE_float }
  dwate_signed       = 5;   { DW_ATE_signed }
  dwate_unsigned     = 7;   { DW_ATE_unsigned }
  dwate_unsigned_char = 8;  { DW_ATE_unsigned_char }

  { DWARF children flag }
  dw_children_no     = 0;
  dw_children_yes    = 1;

  { DWARF language }
  dwlang_pascal83    = 2;   { DW_LANG_Pascal83 }

  { DWARF ops }
  dwop_addr          = 3;   { DW_OP_addr: $03 }
  dwop_fbreg         = 145; { DW_OP_fbreg: $91 }
  dwop_regx          = 144; { DW_OP_regx: $90 }

{ emit .debug_abbrev section }
procedure genabbrev;

  { write one abbreviation entry: code, tag, children flag }
  procedure abbhdr(code, tag, children: integer);
  begin
    writeln(prr, '        .uleb128 ', code:1, ' /* abbreviation code */');
    writeln(prr, '        .uleb128 ', tag:1, ' /* tag */');
    writeln(prr, '        .byte   ', children:1, ' /* children */')
  end;

  { write one attribute spec: attribute, form }
  procedure abbattr(attr, form: integer);
  begin
    writeln(prr, '        .uleb128 ', attr:1);
    writeln(prr, '        .uleb128 ', form:1)
  end;

  { terminate attribute list }
  procedure abbend;
  begin
    writeln(prr, '        .byte   0');
    writeln(prr, '        .byte   0')
  end;

begin { genabbrev }
  writeln(prr);
  writeln(prr, '#');
  writeln(prr, '# DWARF abbreviation table');
  writeln(prr, '#');
  if windows then
    writeln(prr, '        .section .debug_abbrev,"dr"')
  else
    writeln(prr, '        .section .debug_abbrev,"",@progbits');
  writeln(prr, '.Ldw_abbrev_start:');

  { 1: compile unit }
  abbhdr(dwab_cu, dwtag_cu, dw_children_yes);
  abbattr(dwat_producer, dwform_strp);
  abbattr(dwat_language, dwform_data2);
  abbattr(dwat_name, dwform_strp);
  abbattr(dwat_low_pc, dwform_addr);
  abbattr(dwat_high_pc, dwform_addr);
  abbattr(dwat_stmt_list, dwform_sec_offset);
  abbend;

  { 2: base type }
  abbhdr(dwab_bastyp, dwtag_bastyp, dw_children_no);
  abbattr(dwat_name, dwform_strp);
  abbattr(dwat_encoding, dwform_data1);
  abbattr(dwat_byte_size, dwform_data1);
  abbend;

  { 3: subprogram with children }
  abbhdr(dwab_subprog, dwtag_subprog, dw_children_yes);
  abbattr(dwat_name, dwform_strp);
  abbattr(dwat_frame_base, dwform_exprloc);
  abbattr(dwat_low_pc, dwform_addr);
  abbattr(dwat_high_pc, dwform_addr);
  abbend;

  { 4: global variable }
  abbhdr(dwab_gvar, dwtag_var, dw_children_no);
  abbattr(dwat_name, dwform_strp);
  abbattr(dwat_type, dwform_ref4);
  abbattr(dwat_location, dwform_exprloc);
  abbend;

  { 5: local variable }
  abbhdr(dwab_lvar, dwtag_var, dw_children_no);
  abbattr(dwat_name, dwform_strp);
  abbattr(dwat_type, dwform_ref4);
  abbattr(dwat_location, dwform_exprloc);
  abbend;

  { 6: formal parameter }
  abbhdr(dwab_fparam, dwtag_fparam, dw_children_no);
  abbattr(dwat_name, dwform_strp);
  abbattr(dwat_type, dwform_ref4);
  abbattr(dwat_location, dwform_exprloc);
  abbend;

  { 7: pointer type }
  abbhdr(dwab_ptrtyp, dwtag_ptrtyp, dw_children_no);
  abbattr(dwat_type, dwform_ref4);
  abbattr(dwat_byte_size, dwform_data1);
  abbend;

  { 8: array type with children }
  abbhdr(dwab_arrtyp, dwtag_arrtyp, dw_children_yes);
  abbattr(dwat_type, dwform_ref4);
  abbend;

  { 9: subrange type }
  abbhdr(dwab_subrntyp, dwtag_subrntyp, dw_children_no);
  abbattr(dwat_type, dwform_ref4);
  abbattr(dwat_lower_bound, dwform_sdata);
  abbattr(dwat_upper_bound, dwform_sdata);
  abbend;

  { 10: structure type with children }
  abbhdr(dwab_structyp, dwtag_structyp, dw_children_yes);
  abbattr(dwat_name, dwform_strp);
  abbattr(dwat_byte_size, dwform_udata);
  abbend;

  { 11: member }
  abbhdr(dwab_member, dwtag_member, dw_children_no);
  abbattr(dwat_name, dwform_strp);
  abbattr(dwat_type, dwform_ref4);
  abbattr(dwat_data_member_location, dwform_udata);
  abbend;

  { 12: enumeration type with children }
  abbhdr(dwab_enumtyp, dwtag_enumtyp, dw_children_yes);
  abbattr(dwat_byte_size, dwform_data1);
  abbend;

  { 13: enumerator }
  abbhdr(dwab_enumer, dwtag_enumer, dw_children_no);
  abbattr(dwat_name, dwform_strp);
  abbattr(dwat_const_value, dwform_sdata);
  abbend;

  { 14: set type }
  abbhdr(dwab_settyp, dwtag_settyp, dw_children_no);
  abbattr(dwat_byte_size, dwform_data1);
  abbattr(dwat_type, dwform_ref4);
  abbend;

  { 15: file type }
  abbhdr(dwab_filetyp, dwtag_filetyp, dw_children_no);
  abbattr(dwat_byte_size, dwform_data1);
  abbattr(dwat_type, dwform_ref4);
  abbend;

  { 16: variant part with children }
  abbhdr(dwab_varpart, dwtag_varpart, dw_children_yes);
  abbattr(dwat_discr, dwform_ref4);
  abbend;

  { 17: variant with children }
  abbhdr(dwab_variant, dwtag_variant, dw_children_yes);
  abbattr(dwat_discr_value, dwform_sdata);
  abbend;

  { 18: subprogram without children }
  abbhdr(dwab_subprogn, dwtag_subprog, dw_children_no);
  abbattr(dwat_name, dwform_strp);
  abbattr(dwat_frame_base, dwform_exprloc);
  abbattr(dwat_low_pc, dwform_addr);
  abbattr(dwat_high_pc, dwform_addr);
  abbend;

  { 19: unspecified type }
  abbhdr(dwab_unspectyp, dwtag_unspectyp, dw_children_no);
  abbattr(dwat_name, dwform_strp);
  abbend;

  { 20: subrange type with 8-byte bounds (for values too large for sdata) }
  abbhdr(dwab_subrntyp8, dwtag_subrntyp, dw_children_no);
  abbattr(dwat_type, dwform_ref4);
  abbattr(dwat_lower_bound, dwform_data8);
  abbattr(dwat_upper_bound, dwform_data8);
  abbend;

  { 21: void pointer type (forward-referenced target, no DW_AT_type) }
  abbhdr(dwab_ptrtyp_void, dwtag_ptrtyp, dw_children_no);
  abbattr(dwat_byte_size, dwform_data1);
  abbend;

  { terminate abbreviation table }
  writeln(prr, '        .byte   0 /* end abbreviation table */')
end; { genabbrev }

{ emit .debug_str section }
procedure gendbgstr;
var p: pdwstr;
begin
  writeln(prr);
  writeln(prr, '#');
  writeln(prr, '# DWARF string table');
  writeln(prr, '#');
  if windows then
    writeln(prr, '        .section .debug_str,"dr"')
  else
    writeln(prr, '        .section .debug_str,"MS",@progbits,1');
  writeln(prr, '.Ldw_str_start:');
  p := dwstrs;
  while p <> nil do begin
    dwldef(p^.labnum); writeln(prr);
    write(prr, '        .asciz  "'); write(prr, p^.s^); writeln(prr, '"');
    p := p^.next
  end
end; { gendbgstr }

{ digest parse helpers }
function dwchk(var pc: dwparctl): char;
begin
  if pc.p <= pc.l then dwchk := pc.b^[pc.p]
  else dwchk := ' '
end;

procedure dwnxt(var pc: dwparctl);
begin
  if pc.p <= pc.l then pc.p := pc.p+1
end;

procedure dwsetpar(var pc: dwparctl; s: pstring);
begin
  pc.b := s; pc.l := max(s^); pc.p := 1
end;

procedure dwexpect(var pc: dwparctl; c: char);
begin
  if dwchk(pc) = c then dwnxt(pc)
end;

procedure dwskpspc(var pc: dwparctl);
begin
  while (dwchk(pc) = ' ') and (pc.p <= pc.l) do dwnxt(pc)
end;

function dwchkend(var pc: dwparctl): boolean;
begin
  dwchkend := pc.p > pc.l
end;

{ get integer from digest }
procedure dwgetnum(var pc: dwparctl; var n: integer);
var neg: boolean; d: integer;
begin
  n := 0; dwskpspc(pc); neg := false;
  if dwchk(pc) = '-' then begin neg := true; dwnxt(pc) end;
  while dwchk(pc) in ['0'..'9'] do begin
    d := ord(dwchk(pc))-ord('0');
    if n <= (maxint-d) div 10 then n := n*10+d
    else n := maxint; { cap on overflow }
    dwnxt(pc)
  end;
  if neg then n := -n
end;

{ get identifier from digest into sn buffer, return length }
procedure dwgetsym(var pc: dwparctl; var sl: integer);
var i: integer;
begin
  for i := 1 to lablen do sn[i] := ' '; sl := 0; dwskpspc(pc);
  while dwchk(pc) in ['a'..'z', 'A'..'Z', '0'..'9', '_'] do begin
    sl := sl+1; if sl <= lablen then sn[sl] := dwchk(pc);
    dwnxt(pc)
  end
end;

{ parse subrange/enum: returns enum flag, start and end values.
  For enums, emits the enumeration type DIE and returns its label. }
procedure dwgetrng(var pc: dwparctl; var enum: boolean; var s, e: integer;
                   var enumlab: integer);
var c: char; sl, vi, el: integer; ns: pstring;
begin
  enum := false; enumlab := 0;
  if dwchk(pc) = 'b' then begin s := 0; e := 1 end
  else if dwchk(pc) = 'c' then begin s := ordminchar; e := ordmaxchar end
  else if dwchk(pc) = 'i' then begin s := setlow; e := sethigh end
  else begin
    dwexpect(pc, 'x'); dwexpect(pc, '(');
    if dwchk(pc) in ['0'..'9', '-'] then begin { subrange }
      dwgetnum(pc, s); dwexpect(pc, ','); dwgetnum(pc, e); dwexpect(pc, ')')
    end else begin { enumeration }
      enum := true; s := 0; e := 0; vi := 0;
      { emit enumeration type DIE }
      el := dwlnxt; enumlab := el;
      dwldef(el); writeln(prr);
      writeln(prr, '        .uleb128 ', dwab_enumtyp:1, ' /* DW_TAG_enumeration_type */');
      writeln(prr, '        .byte   ', intsize:1, ' /* byte_size */');
      { emit enumerators }
      while dwchk(pc) <> ')' do begin
        dwgetsym(pc, sl);
        ns := extract(sn, 1, sl);
        writeln(prr, '        .uleb128 ', dwab_enumer:1, ' /* DW_TAG_enumerator */');
        dwstrref(ns);
        writeln(prr, '        .sleb128 ', vi:1, ' /* const_value */');
        vi := vi+1;
        c := dwchk(pc); if c = ',' then dwnxt(pc)
      end;
      dwexpect(pc, ')');
      e := vi-1;
      writeln(prr, '        .byte   0 /* end enumeration children */')
    end
  end
end;

{ emit subrange type DIE, choosing data8 for large bounds }
procedure dwsubrange(btl: integer; s, e: integer);
begin
  { note a subrange of cardinal that reaches above maxint has an upper bound
    that is below the lower as an integer }
  if (s < -(maxint div 2)) or (s > maxint div 2) or
     (e < -(maxint div 2)) or (e > maxint div 2) or (e < s) then begin
    writeln(prr, '        .uleb128 ', dwab_subrntyp8:1,
                 ' /* DW_TAG_subrange_type */');
    dwlref(btl);
    writeln(prr, '        .quad   ', s:1, ' /* lower_bound */');
    writeln(prr, '        .quad   ', e:1, ' /* upper_bound */')
  end else begin
    writeln(prr, '        .uleb128 ', dwab_subrntyp:1,
                 ' /* DW_TAG_subrange_type */');
    dwlref(btl);
    writeln(prr, '        .sleb128 ', s:1, ' /* lower_bound */');
    writeln(prr, '        .sleb128 ', e:1, ' /* upper_bound */')
  end
end;

{ forward declaration }
procedure dwparsedigest(var pc: dwparctl; var labnum: integer); forward;

{ compute size of type from digest (without emitting anything) }
function dwsiztyp(var pc: dwparctl): integer;
var sz, s, e: integer; enum: boolean; enumlab: integer;
    savepc: dwparctl;
begin
  sz := 0;
  if dwchk(pc) = 'i' then begin dwnxt(pc); sz := intsize end
  else if dwchk(pc) = 'u' then begin dwnxt(pc); sz := intsize end
  else if dwchk(pc) in ['l', 'k'] then begin dwnxt(pc); sz := intsize*2 end
  else if dwchk(pc) = 'b' then begin dwnxt(pc); sz := boolsize end
  else if dwchk(pc) = 'c' then begin dwnxt(pc); sz := charsize end
  else if dwchk(pc) in ['n', 'g'] then begin dwnxt(pc); sz := realsize end
  else if dwchk(pc) = 'h' then begin dwnxt(pc); sz := srealsize end
  else if dwchk(pc) = 'e' then begin dwnxt(pc); sz := exceptsize end
  else if dwchk(pc) = 'x' then begin
    savepc := pc;
    dwgetrng(pc, enum, s, e, enumlab);
    if enum then begin
      if (s >= 0) and (e <= 255) then sz := 1 else sz := intsize
    end else begin
      { a subrange of cardinal is never a byte, and its bounds are not
        integers }
      if (s >= 0) and (e <= 255) and (dwchk(pc) <> 'u') then sz := 1
      else sz := intsize;
      dwnxt(pc)
    end
  end
  else if dwchk(pc) = 'p' then begin dwnxt(pc); sz := ptrsize;
    if dwchk(pc) in ['0'..'9'] then dwgetnum(pc, s)
    else sz := ptrsize + dwsiztyp(pc) - dwsiztyp(pc)
  end
  else if dwchk(pc) = 's' then begin dwnxt(pc); sz := setsize; s := dwsiztyp(pc) end
  else if dwchk(pc) = 'a' then begin dwnxt(pc); dwgetrng(pc, enum, s, e, enumlab);
    if not enum then dwnxt(pc); sz := dwsiztyp(pc)*(e-s+1) end
  else if dwchk(pc) = 'r' then begin dwnxt(pc); sz := 0;
    dwexpect(pc, '(');
    while dwchk(pc) <> ')' do begin
      dwgetsym(pc, s); dwexpect(pc, ':'); dwgetnum(pc, e);
      dwexpect(pc, ':'); sz := sz + dwsiztyp(pc);
      if dwchk(pc) = '(' then begin
        dwnxt(pc);
        while dwchk(pc) <> ')' do begin
          dwgetnum(pc, s);
          dwexpect(pc, '(');
          while dwchk(pc) <> ')' do begin
            dwgetsym(pc, s); dwexpect(pc, ':');
            dwgetnum(pc, e); dwexpect(pc, ':');
            sz := sz + dwsiztyp(pc);
            if dwchk(pc) = ',' then dwnxt(pc)
          end;
          dwexpect(pc, ')')
        end;
        dwexpect(pc, ')')
      end;
      if dwchk(pc) = ',' then dwnxt(pc)
    end;
    dwexpect(pc, ')')
  end
  else if dwchk(pc) = 'f' then begin dwnxt(pc); sz := filesize; s := dwsiztyp(pc) end
  else if dwchk(pc) = '?' then begin dwnxt(pc); sz := 0 end
  else if dwchk(pc) = 'v' then begin dwnxt(pc); sz := ptrsize end
  else begin dwnxt(pc); sz := 0 end; { unknown type, skip }
  dwsiztyp := sz
end;

{ parse one type from digest, emit DWARF DIEs, return label }
procedure dwparsedigest{(var pc: dwparctl; var labnum: integer)};
var tl, s, e, sl, vi, el, ixl, btl, enumlab: integer;
    enum: boolean; ns: pstring; c: char;
    savepc, szpc: dwparctl;
    msz: integer; taglab: integer;
    cs: packed array [1..1] of char;
begin
  c := dwchk(pc);
  if c = 'i' then begin dwnxt(pc); labnum := dwlint end
  else if c = 'u' then begin dwnxt(pc); labnum := dwlcrd end
  else if c = 'l' then begin dwnxt(pc); labnum := dwllng end
  else if c = 'k' then begin dwnxt(pc); labnum := dwllcd end
  else if c = 'b' then begin dwnxt(pc); labnum := dwlbool end
  else if c = 'c' then begin dwnxt(pc); labnum := dwlchar end
  else if (c = 'n') or (c = 'g') then begin dwnxt(pc); labnum := dwlreal end
  else if c = 'h' then begin dwnxt(pc); labnum := dwlsreal end
  else if c = 'e' then begin { exception }
    dwnxt(pc);
    tl := dwlnxt; labnum := tl;
    dwldef(tl); writeln(prr);
    writeln(prr, '        .uleb128 ', dwab_bastyp:1, ' /* DW_TAG_base_type */');
    cs[1] := 'e';
    dwstrref(extract(cs, 1, 1));
    writeln(prr, '        .byte   ', dwate_unsigned_char:1, ' /* encoding */');
    writeln(prr, '        .byte   ', exceptsize:1, ' /* byte_size */')
  end
  else if c = '?' then begin { unspecified type }
    dwnxt(pc);
    tl := dwlnxt; labnum := tl;
    dwldef(tl); writeln(prr);
    writeln(prr, '        .uleb128 ', dwab_unspectyp:1,
                 ' /* DW_TAG_unspecified_type */');
    cs[1] := '?';
    dwstrref(extract(cs, 1, 1))
  end
  else if c = 'x' then begin { subrange or enumeration }
    savepc := pc;
    dwgetrng(pc, enum, s, e, enumlab);
    if enum then labnum := enumlab
    else begin
      dwparsedigest(pc, btl);
      tl := dwlnxt; labnum := tl;
      dwldef(tl); writeln(prr);
      dwsubrange(btl, s, e)
    end
  end
  else if c = 'p' then begin { pointer }
    dwnxt(pc);
    tl := dwlnxt; labnum := tl;
    if dwchk(pc) in ['0'..'9'] then begin
      dwgetnum(pc, vi);
      dwldef(tl); writeln(prr);
      writeln(prr, '        .uleb128 ', dwab_ptrtyp_void:1,
                   ' /* DW_TAG_pointer_type (void, fwd ref) */');
      writeln(prr, '        .byte   ', ptrsize:1, ' /* byte_size */')
    end else begin
      dwparsedigest(pc, btl);
      dwldef(tl); writeln(prr);
      writeln(prr, '        .uleb128 ', dwab_ptrtyp:1,
                   ' /* DW_TAG_pointer_type */');
      dwlref(btl);
      writeln(prr, '        .byte   ', ptrsize:1, ' /* byte_size */')
    end
  end
  else if c = 's' then begin { set }
    dwnxt(pc);
    tl := dwlnxt; labnum := tl;
    dwparsedigest(pc, btl);
    dwldef(tl); writeln(prr);
    writeln(prr, '        .uleb128 ', dwab_settyp:1,
                 ' /* DW_TAG_set_type */');
    writeln(prr, '        .byte   ', setsize:1, ' /* byte_size */');
    dwlref(btl)
  end
  else if c = 'a' then begin { array }
    dwnxt(pc);
    tl := dwlnxt; labnum := tl;
    dwgetrng(pc, enum, s, e, enumlab);
    if enum then ixl := enumlab
    else begin
      dwnxt(pc);
      ixl := dwlint
    end;
    dwparsedigest(pc, btl);
    el := dwlnxt;
    dwldef(tl); writeln(prr);
    writeln(prr, '        .uleb128 ', dwab_arrtyp:1,
                 ' /* DW_TAG_array_type */');
    dwlref(btl);
    dwldef(el); writeln(prr);
    dwsubrange(ixl, s, e);
    writeln(prr, '        .byte   0 /* end array children */')
  end
  else if c = 'v' then begin { variable-length array }
    dwnxt(pc);
    tl := dwlnxt; labnum := tl;
    dwparsedigest(pc, btl);
    dwldef(tl); writeln(prr);
    writeln(prr, '        .uleb128 ', dwab_arrtyp:1,
                 ' /* DW_TAG_array_type */');
    dwlref(btl);
    el := dwlnxt;
    dwldef(el); writeln(prr);
    writeln(prr, '        .uleb128 ', dwab_subrntyp:1,
                 ' /* DW_TAG_subrange_type */');
    dwlref(dwlint);
    writeln(prr, '        .sleb128 0 /* lower_bound */');
    writeln(prr, '        .sleb128 0 /* upper_bound */');
    writeln(prr, '        .byte   0 /* end array children */')
  end
  else if c = 'r' then begin { record }
    dwnxt(pc);
    szpc := pc; msz := dwsiztyp(szpc);
    tl := dwlnxt; labnum := tl;
    dwldef(tl); writeln(prr);
    writeln(prr, '        .uleb128 ', dwab_structyp:1,
                 ' /* DW_TAG_structure_type */');
    cs[1] := 'r';
    dwstrref(extract(cs, 1, 1));
    writeln(prr, '        .uleb128 ', msz:1, ' /* byte_size */');
    dwexpect(pc, '(');
    while dwchk(pc) <> ')' do begin
      dwgetsym(pc, sl);
      ns := extract(sn, 1, sl);
      dwexpect(pc, ':');
      dwgetnum(pc, vi);
      dwexpect(pc, ':');
      dwparsedigest(pc, btl);
      if dwchk(pc) = '(' then begin
        taglab := dwlnxt;
        dwldef(taglab); writeln(prr);
        writeln(prr, '        .uleb128 ', dwab_member:1, ' /* DW_TAG_member */');
        dwstrref(ns);
        dwlref(btl);
        writeln(prr, '        .uleb128 ', vi:1, ' /* data_member_location */');
        dwnxt(pc);
        el := dwlnxt;
        dwldef(el); writeln(prr);
        writeln(prr, '        .uleb128 ', dwab_varpart:1,
                     ' /* DW_TAG_variant_part */');
        dwlref(taglab);
        while dwchk(pc) <> ')' do begin
          dwgetnum(pc, s);
          writeln(prr, '        .uleb128 ', dwab_variant:1,
                       ' /* DW_TAG_variant */');
          writeln(prr, '        .sleb128 ', s:1, ' /* discr_value */');
          dwexpect(pc, '(');
          while dwchk(pc) <> ')' do begin
            dwgetsym(pc, sl);
            ns := extract(sn, 1, sl);
            dwexpect(pc, ':');
            dwgetnum(pc, vi);
            dwexpect(pc, ':');
            dwparsedigest(pc, btl);
            writeln(prr, '        .uleb128 ', dwab_member:1,
                         ' /* DW_TAG_member */');
            dwstrref(ns);
            dwlref(btl);
            writeln(prr, '        .uleb128 ', vi:1,
                         ' /* data_member_location */');
            if dwchk(pc) = ',' then dwnxt(pc)
          end;
          dwexpect(pc, ')');
          writeln(prr, '        .byte   0 /* end variant children */')
        end;
        dwexpect(pc, ')');
        writeln(prr, '        .byte   0 /* end variant_part children */')
      end else begin
        writeln(prr, '        .uleb128 ', dwab_member:1, ' /* DW_TAG_member */');
        dwstrref(ns);
        dwlref(btl);
        writeln(prr, '        .uleb128 ', vi:1, ' /* data_member_location */')
      end;
      if dwchk(pc) = ',' then dwnxt(pc)
    end;
    dwexpect(pc, ')');
    writeln(prr, '        .byte   0 /* end structure children */')
  end
  else if c = 'f' then begin { file }
    dwnxt(pc);
    tl := dwlnxt; labnum := tl;
    dwparsedigest(pc, btl);
    dwldef(tl); writeln(prr);
    writeln(prr, '        .uleb128 ', dwab_filetyp:1,
                 ' /* DW_TAG_file_type */');
    writeln(prr, '        .byte   ', filesize:1, ' /* byte_size */');
    dwlref(btl)
  end
  else begin { unknown type — emit unspecified }
    dwnxt(pc);
    tl := dwlnxt; labnum := tl;
    dwldef(tl); writeln(prr);
    writeln(prr, '        .uleb128 ', dwab_unspectyp:1,
                 ' /* DW_TAG_unspecified_type */');
    cs[1] := '?';
    dwstrref(extract(cs, 1, 1))
  end
end; { dwparsedigest }

{ emit location expression for a variable }
procedure dwemitloc(sp: psymbol);
var loclen, loclab: integer;
begin
  if sp^.styp = stglobal then begin
    { global: DW_OP_addr + absolute address }
    loclen := dwarf_addr_size; loclen := loclen + 1;
    writeln(prr, '        .uleb128 ', loclen:1,
                 ' /* location expression length */');
    writeln(prr, '        .byte   ', dwop_addr:1, ' /* DW_OP_addr */');
    writeln(prr, '        .quad   globals_start+', sp^.off:1)
  end else begin
    { local or parameter: DW_OP_fbreg + signed offset.
      Use label arithmetic so assembler computes the length. }
    loclab := dwlnxt;
    write(prr, '        .uleb128 .Ldw_loc_end');
    write(prr, loclab:1);
    write(prr, ' - .Ldw_loc_start');
    writeln(prr, loclab:1, ' /* location length */');
    write(prr, '.Ldw_loc_start'); writeln(prr, loclab:1, ':');
    writeln(prr, '        .byte   ', dwop_fbreg:1, ' /* DW_OP_fbreg */');
    writeln(prr, '        .sleb128 ', sp^.off:1, ' /* offset from frame base */');
    write(prr, '.Ldw_loc_end'); writeln(prr, loclab:1, ':')
  end
end;

{ emit variable/parameter DIE }
procedure dwemitvar(sp: psymbol);
var pc: dwparctl; tl, abbcode: integer; hasdig: boolean;
begin
  { nil guarded separately: Pascal does not short-circuit 'and', so the
    digest length must not be taken when the digest is nil }
  hasdig := false;
  if sp^.digest <> nil then hasdig := max(sp^.digest^) > 0;
  if hasdig then begin
    { parse digest to get/emit type, get label }
    dwsetpar(pc, sp^.digest);
    dwparsedigest(pc, tl);
    { choose abbreviation code }
    if sp^.styp = stglobal then abbcode := dwab_gvar
    else if sp^.styp = stparam then abbcode := dwab_fparam
    else abbcode := dwab_lvar;
    { emit variable DIE }
    writeln(prr, '        .uleb128 ', abbcode:1, ' /* variable/parameter */');
    dwstrref(sp^.name);
    dwlref(tl);
    dwemitloc(sp)
  end
end;

{ write function's assembly label using parent chain (safe for blklst blocks) }
procedure dwwrtblklng(bp: pblock);
var fl: integer;
begin
  if bp <> nil then begin
    wrtblks(bp^.parent, false, fl);
    write(prr, bp^.name^)
  end
end;

{ emit subprogram DIE for a block and its symbols }
procedure dwemitblk(bp: pblock);
var sp: psymbol; hassyms: boolean; abbcode, fbreg, opcode: integer;
begin
  { check if block has any local/parameter symbols. Globals are emitted at
    compile-unit scope (see gendwarf), not as subprogram children, so they
    do not count here. }
  hassyms := false;
  sp := bp^.symbols;
  while sp <> nil do begin
    if sp^.styp <> stglobal then hassyms := true;
    sp := sp^.next
  end;
  if hassyms then abbcode := dwab_subprog
  else abbcode := dwab_subprogn;
  { emit subprogram DIE }
  writeln(prr, '        .uleb128 ', abbcode:1, ' /* DW_TAG_subprogram */');
  dwstrref(bp^.bname);
  { frame base: DW_OP_regX(fbreg) }
  fbreg := dwarf_fbreg;
  opcode := 80 + fbreg; { DW_OP_reg0 = 0x50 = 80 }
  writeln(prr, '        .uleb128 1 /* frame_base length */');
  writeln(prr, '        .byte   ', opcode:1,
               ' /* DW_OP_reg ', fbreg:1, ' */');
  { low_pc: function entry address }
  write(prr, '        .quad   ');
  dwwrtblklng(bp);
  writeln(prr, ' /* DW_AT_low_pc */');
  { high_pc: function end address }
  if bp^.fnendlab > 0 then
    writeln(prr, '        .quad   .Lfnend_', bp^.fnendlab:1, ' /* DW_AT_high_pc */')
  else begin
    write(prr, '        .quad   ');
    dwwrtblklng(bp);
    writeln(prr, ' /* DW_AT_high_pc (no end label) */')
  end;
  { emit children: variables and parameters }
  if hassyms then begin
    sp := bp^.symbols;
    while sp <> nil do begin
      if sp^.styp <> stglobal then dwemitvar(sp);
      sp := sp^.next
    end;
    writeln(prr, '        .byte   0 /* end subprogram children */')
  end
end;

{ main DWARF generation procedure }
procedure gendwarf;
var bp: pblock; sp: psymbol; ns: pstring;
    cs: packed array [1..1] of char;
    adrsz: integer;
begin
  if lindig then begin { only emit if debug info active }

  { initialize base type labels }
  dwlint := dwlnxt;
  dwlcrd := dwlnxt;
  dwllng := dwlnxt;
  dwllcd := dwlnxt;
  dwlbool := dwlnxt;
  dwlchar := dwlnxt;
  dwlreal := dwlnxt;
  dwlsreal := dwlnxt;

  { emit .debug_info section }
  writeln(prr);
  writeln(prr, '#');
  writeln(prr, '# DWARF debug info');
  writeln(prr, '#');
  if windows then
    writeln(prr, '        .section .debug_info,"dr"')
  else
    writeln(prr, '        .section .debug_info,"",@progbits');
  writeln(prr, '.Ldw_info_start:');
  { compilation unit header }
  writeln(prr, '        .long   .Ldw_info_end - .Ldw_info_hdr /* unit length */');
  writeln(prr, '.Ldw_info_hdr:');
  writeln(prr, '        .short  4 /* DWARF version */');
  { cross section reference: section relative on windows/COFF (see dwstrref) }
  if windows then
    writeln(prr, '        .secrel32   .Ldw_abbrev_start /* debug_abbrev offset */')
  else
    writeln(prr, '        .long   .Ldw_abbrev_start /* debug_abbrev offset */');
  adrsz := dwarf_addr_size;
  writeln(prr, '        .byte   ', adrsz:1, ' /* address size */');

  { compile unit DIE }
  writeln(prr, '        .uleb128 ', dwab_cu:1, ' /* DW_TAG_compile_unit */');
  cs[1] := 'P';
  ns := extract(cs, 1, 1);
  ns := cat(ns, copy('ascal-P6 pgen'));
  dwstrref(ns);
  writeln(prr, '        .short  ', dwlang_pascal83:1, ' /* language */');
  dwstrref(modnam);
  { CU address range: from module entry to last function end }
  write(prr, '        .quad   ');
  write(prr, modnam^);
  writeln(prr, ' /* DW_AT_low_pc */');
  if fnendcnt > 0 then
    writeln(prr, '        .quad   .Lfnend_', fnendcnt:1, ' /* DW_AT_high_pc */')
  else begin
    write(prr, '        .quad   ');
    write(prr, modnam^);
    writeln(prr, ' /* DW_AT_high_pc (no functions) */')
  end;
  { line number table reference }
  { cross section reference: section relative on windows/COFF (see dwstrref) }
  if windows then
    writeln(prr, '        .secrel32   .Ldw_line_start /* DW_AT_stmt_list */')
  else
    writeln(prr, '        .long   .Ldw_line_start /* DW_AT_stmt_list */');

  { emit base type DIEs }
  dwldef(dwlint); writeln(prr);
  writeln(prr, '        .uleb128 ', dwab_bastyp:1, ' /* DW_TAG_base_type */');
  ns := copy('integer');
  dwstrref(ns);
  writeln(prr, '        .byte   ', dwate_signed:1, ' /* DW_ATE_signed */');
  writeln(prr, '        .byte   ', intsize:1, ' /* byte_size */');

  dwldef(dwlcrd); writeln(prr);
  writeln(prr, '        .uleb128 ', dwab_bastyp:1, ' /* DW_TAG_base_type */');
  ns := copy('cardinal');
  dwstrref(ns);
  writeln(prr, '        .byte   ', dwate_unsigned:1, ' /* DW_ATE_unsigned */');
  writeln(prr, '        .byte   ', intsize:1, ' /* byte_size */');

  dwldef(dwllng); writeln(prr);
  writeln(prr, '        .uleb128 ', dwab_bastyp:1, ' /* DW_TAG_base_type */');
  ns := copy('linteger');
  dwstrref(ns);
  writeln(prr, '        .byte   ', dwate_signed:1, ' /* DW_ATE_signed */');
  writeln(prr, '        .byte   ', intsize*2:1, ' /* byte_size */');

  dwldef(dwllcd); writeln(prr);
  writeln(prr, '        .uleb128 ', dwab_bastyp:1, ' /* DW_TAG_base_type */');
  ns := copy('lcardinal');
  dwstrref(ns);
  writeln(prr, '        .byte   ', dwate_unsigned:1, ' /* DW_ATE_unsigned */');
  writeln(prr, '        .byte   ', intsize*2:1, ' /* byte_size */');

  dwldef(dwlbool); writeln(prr);
  writeln(prr, '        .uleb128 ', dwab_bastyp:1, ' /* DW_TAG_base_type */');
  ns := copy('boolean');
  dwstrref(ns);
  writeln(prr, '        .byte   ', dwate_boolean:1, ' /* DW_ATE_boolean */');
  writeln(prr, '        .byte   ', boolsize:1, ' /* byte_size */');

  dwldef(dwlchar); writeln(prr);
  writeln(prr, '        .uleb128 ', dwab_bastyp:1, ' /* DW_TAG_base_type */');
  ns := copy('char');
  dwstrref(ns);
  writeln(prr, '        .byte   ', dwate_unsigned_char:1, ' /* DW_ATE_unsigned_char */');
  writeln(prr, '        .byte   ', charsize:1, ' /* byte_size */');

  dwldef(dwlreal); writeln(prr);
  writeln(prr, '        .uleb128 ', dwab_bastyp:1, ' /* DW_TAG_base_type */');
  ns := copy('real');
  dwstrref(ns);
  writeln(prr, '        .byte   ', dwate_float:1, ' /* DW_ATE_float */');
  writeln(prr, '        .byte   ', realsize:1, ' /* byte_size */');

  dwldef(dwlsreal); writeln(prr);
  writeln(prr, '        .uleb128 ', dwab_bastyp:1, ' /* DW_TAG_base_type */');
  ns := copy('sreal');
  dwstrref(ns);
  writeln(prr, '        .byte   ', dwate_float:1, ' /* DW_ATE_float */');
  writeln(prr, '        .byte   ', srealsize:1, ' /* byte_size */');

  { emit global variables as direct children of the compile unit so they
    resolve from any scope. If emitted as children of the program/module
    subprogram DIE (as before), the debugger treats them as that routine's
    static locals and they become invisible -- and unhoverable -- from
    inside any other routine. }
  bp := blklst;
  while bp <> nil do begin
    sp := bp^.symbols;
    while sp <> nil do begin
      if sp^.styp = stglobal then dwemitvar(sp);
      sp := sp^.next
    end;
    bp := bp^.next
  end;

  { emit subprogram and variable DIEs for each block }
  bp := blklst;
  while bp <> nil do begin
    dwemitblk(bp);
    bp := bp^.next
  end;

  { close compile unit }
  writeln(prr, '        .byte   0 /* end compile unit children */');
  writeln(prr, '.Ldw_info_end:');

  { emit abbreviation table }
  genabbrev;

  { emit string table }
  gendbgstr
  end { if lindig }
end; { gendwarf }

{ debug information: the default emits the DWARF sections. }
virtual procedure emitdbg;
begin
   gendwarf
end;

{ translate intermediate file }
procedure xlate;

begin (*xlate*)
   init;
   emithdr; { header, equates and code section start }
   generate; { the code }
   emitcst; { constants section }
   emitgbl; { globals section }
   emitdbg; { debug information }
   if dodmplab then dmplabs { Debug: dump label definitions }
end; (*xlate*)

procedure fndpow(var m: integer; p: integer; var d: integer);
begin
  m := 1; d := 1;
  while m < maxint div p do begin m := m*p; d := d+1 end
end;

{ place options in flags }
procedure plcopt;
var oi: 1..maxopt;
begin
  for oi := 1 to maxopt do if options[oi] then
    case oi of
      7:  dodmplab   := option[oi];
      8:  dosrclin   := option[oi];
      11: doechlin   := option[oi];
      14: dorecycl   := option[oi];
      15: dochkovf   := option[oi];
      16: dochkrpt   := option[oi];
      13: donorecpar := option[oi];
      17: dochkdef   := option[oi];
      19: iso7185    := option[oi];
      23: dodebug    := option[oi];
      1:  dodbgflt   := option[oi];
      6:  dodbgsrc   := option[oi];
      5:  dodckout   := option[oi];
      9:  dochkvbk   := option[oi];
      28: domrklin   := option[oi];
      29: amd64_sysv := option[oi];
      31: windows    := option[oi];
      32: arm64_sysv := option[oi];
      33: arm64_mac  := option[oi];
      2:; 3:; 4:; 12:; 20:; 21:; 22:;
      24:; 25:; 26:; 10:; 18:; 27:; 30:;
    end
end;

procedure proginit;
var oi: 1..maxopt;
begin

  { Suppress unreferenced errors. }
  refer(adral);
  refer(adral);     
  refer(boolal);    
  refer(charmax);   
  refer(charal);     
  refer(codemax);    
  refer(filesize);   
  refer(intdig);     
  refer(ordminchar); 
  refer(ordmaxchar); 
  refer(stackelsize); 

  csttbl := nil; strnum := 0; realnum := 0; setnum := 0; gblsiz := 0; 

  for oi := 1 to maxopt do begin option[oi] := false; options[oi] := false end;

  { preset options }
  dochkovf := true;  { check arithmetic overflow }
  dodmplab := false; { dump label definitions }
  dotrcrot := false; { trace routine executions }
  dotrcins := false; { trace instruction executions }
  dosrclin := true;  { add source line sets to code }
  dotrcsrc := false; { trace source line executions (requires dosrclin) }
  dorecycl := true;  { obey heap space recycle requests }
  dochkrpt := false;  { check reuse of freed entry (automatically) }
  donorecpar := false; { check reuse, but leave whole block unused }
  dochkdef := false; { don't check undefined accesses: the check needs
                       the checking runtime, so it is asked for }
  iso7185 := false;  { iso7185 standard mode }
  dodebug := false;  { no debug }
  dodbgflt := false; { no debug on fault }
  dodbgsrc := false; { no source level debug }
  dosrcprf := true;  { do source level profiling }
  dochkcov := false; { don't do code coverage }
  doanalys := false; { don't do analyze mode }
  dodckout := false; { don't output code deck }
  dochkvbk := false; { don't check variable blocks }
  dodbgchk := true;  { do debug checks }
  doechlin := false; { don't echo command lines }
  domrklin := true;  { mark assembly lines }
  prologue_pending := false; { not inside a routine prologue yet }
  amd64_sysv := false; { SYS V AMD64 calling convention not yet seen }
  windows := false; { don't use Windows calling convention }
  convreq := false; { plain stack model layout unless the target says else }
  convarm := false; { AAPCS64 required if the target says so }
  arm64_sysv := false; { don't use the AAPCS64 calling convention }
  arm64_mac := false; { the machine is not an Apple arm64 one }

  { supress warnings }
  refer(dochkovf);
  refer(dodmplab);
  refer(dotrcrot);
  refer(dotrcins);
  refer(dosrclin);
  refer(dotrcsrc);
  refer(dorecycl);
  refer(dochkrpt);
  refer(donorecpar);
  refer(dochkdef);
  refer(iso7185);
  refer(dodebug);
  refer(dodbgflt);
  refer(dodbgsrc);
  refer(dosrcprf);
  refer(dochkcov);
  refer(doanalys);
  refer(dodckout);
  refer(dochkvbk);
  refer(dodbgchk);
  refer(windows);

  blkstk := nil; { clear symbols block stack }
  blklst := nil; { clear symbols block discard list }
  level := 0; { clear level count }
  lindig := false; { set no encounter line diagnostic }
  errret := false; { set no error on return }
  dwtyps := nil; { clear DWARF type dedup list }
  dwstrs := nil; { clear DWARF string table }
  extlst := nil; { clear external descriptor list }
  dwlabnum := 0; { reset DWARF label counter }
  fnendcnt := 0; { reset function end label counter }

  { supress warning }
  refer(blklst);

  fndpow(maxpow10, 10, decdig);
  fndpow(maxpow16, 16, hexdig);
  fndpow(maxpow8, 8, octdig);
  fndpow(maxpow2, 2, bindig); bindig := bindig+1; { add sign bit }

end;

procedure parcmdlin;

begin

  { get the command line }
  getcommandline;
  cmdpos := 1;
  paroptions; { parse command line options }
  { parse header files }
  parhdrfil(prd, prdval, '.p6 ');
  if not prdval then begin
    writeln('*** Error: input filename not found');
    errret := true; { set there was an error }
    abort
  end;
  paroptions; { parse command line options }
  parhdrfil(prr, prrval, '.s  ');
  if not prrval then begin
    writeln('*** Error: output filename not found');
    errret := true; { set there was an error }
    abort
  end;
  { load command line options }
  paroptions;
  plcopt; { place options }

end;

begin
end.
