{*******************************************************************************
*                                                                              *
*                         PASCAL-P6 PORTABLE INTERPRETER                       *
*                                                                              *
* LICENSING:                                                                   *
*                                                                              *
* Copyright (c) 2022, Scott A. Franco                                          *
* All rights reserved.                                                         *
*                                                                              *
* Redistribution and use in source and binary forms, with or without           *
* modification, are permitted provided that the following conditions are met:  *
*                                                                              *
* 1. Redistributions of source code must retain the above copyright notice,    *
*    this list of conditions and the following disclaimer.                     *
* 2. Redistributions in binary form must reproduce the above copyright         *
*    notice, this list of conditions and the following disclaimer in the       *
*    documentation and/or other materials provided with the distribution.      *
*                                                                              *
* THIS SOFTWARE IS PROVIDED BY THE COPYRIGHT HOLDERS AND CONTRIBUTORS "AS IS"  *
* AND ANY EXPRESS OR IMPLIED WARRANTIES, INCLUDING, BUT NOT LIMITED TO, THE    *
* IMPLIED WARRANTIES OF MERCHANTABILITY AND FITNESS FOR A PARTICULAR PURPOSE   *
* ARE DISCLAIMED. IN NO EVENT SHALL THE COPYRIGHT OWNER OR CONTRIBUTORS BE     *
* LIABLE FOR ANY DIRECT, INDIRECT, INCIDENTAL, SPECIAL, EXEMPLARY, OR          *
* CONSEQUENTIAL DAMAGES (INCLUDING, BUT NOT LIMITED TO, PROCUREMENT OF         *
* SUBSTITUTE GOODS OR SERVICES; LOSS OF USE, DATA, OR PROFITS; OR BUSINESS     *
* INTERRUPTION) HOWEVER CAUSED AND ON ANY THEORY OF LIABILITY, WHETHER IN      *
* CONTRACT, STRICT LIABILITY, OR TORT (INCLUDING NEGLIGENCE OR OTHERWISE)      *
* ARISING IN ANY WAY OUT OF THE USE OF THIS SOFTWARE, EVEN IF ADVISED OF THE   *
* POSSIBILITY OF SUCH DAMAGE.                                                  *
*                                                                              *
* The views and conclusions contained in the software and documentation are    *
* those of the authors and should not be interpreted as representing official  *
* policies, either expressed or implied, of the Pascal-P6 project.             *
*                                                                              *
*                     Portable Pascal assembler/interpreter                    *
*                     *************************************                    *
*                                                                              *
*                                 Pascal P6                                    *
*                                                                              *
*                                 ETH May 76                                   *
*                                                                              *
* Authors:                                                                     *
*    Urs Ammann                                                                *
*    Kesav Nori                                                                *
*    Christian Jacobi                                                          *
*    K. Jensen                                                                 *
*    N. Wirth                                                                  *
*                                                                              *
*    Address:                                                                  *
*       Institut Fuer Informatik                                               *
*       Eidg. Technische Hochschule                                            *
*       CH-8096 Zuerich                                                        *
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
* Adaption from P5 to P6 by:                                                   *
*                                                                              *
*    Scott A. Franco                                                           *
*    samiam@moorecad.com                                                       *
*                                                                              *
*    The comments marked with brackets are mine [sam]                          *
*                                                                              *
* Please see accompanying documentation concerning this software.              *
*                                                                              *
* ---------------------------------------------------------------------------- *
*                                                                              *
*                                   LICENSE                                    *
*                                                                              *
* ---------------------------------------------------------------------------- *
*                                                                              *
* This software is based on, and represents an enhanced version, of Pascal-P5, *
* which is itself based on Pascal-P4, and was enhanced from that version       *
* substantially.                                                               *
*                                                                              *
* Pascal-P4 is unlicensed and exists in the public domain. It has:             *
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
* I, Scott Franco, have extensively expanded the original software. The        *
* the changes made by me are held in copyright by me and released under the    *
* BSD "2-clause" license, the least restrictive open source license available. *
*                                                                              *
*******************************************************************************}

program pcom(output,command);

joins services, { services }
      parse;    { command line parsing }

uses endian,   { endian mode }
     mpb,      { machine parameter block }
     version,  { current version number }
     strings;  { string handling }

label 99; { terminate immediately }

const

      { ************************************************************************

      Program object sizes and characteristics, sync with pint. These define
      the machine specific characteristics of the target.

      The configurations are as follows:

      type                  #bits 16  #bits 32  #bits 64
      ===========================================================
      integer               16        32        64
      real                  32        64        64
      char                  8         8
      boolean               8         8
      set                   256       256
      pointers              16        32        64
      marks                 16        32        64 (bytes)
      File logical number   8         8         8

      Both endian types are supported. There is no alignment needed, but you
      may wish to use alignment to tune the runtime speed.

      The machine characteristics dependent on byte accessable machines. This
      table is all you should need to adapt to any byte addressable machine.

      }

      { ******************* end of pcom and pint common parameters *********** }

   displimit   = 300;
   maxlevel    = 255;
   { strglgth used to define the size of all strings in pcom and pint. With the
     string quanta system, string lengths are effectively unlimited, but there
     it still sets the size of some buffers in pcom. }
   strglgth    = 2000;
   fileal      = charal;
   (* stackelsize = minimum size for 1 stackelement
                  = k*stackal
      stackal     = scm(all other al-constants)
      charmax     = scm(charsize,charal)
                    scm = smallest common multiple *)
   parmal     = stackal;
   parmsize   = stackelsize;
   recal      = stackal;
   maxaddr    = pmmaxint;
   maxsp      = 129;  { number of standard procedures/functions }
   maxins     = 170;  { maximum number of instructions }
   maxids     = 250;  { maximum characters in id string (basically, a full line) }
   maxstd     = 87;   { number of standard identifiers }
   maxres     = 68;   { number of reserved words }
   reslen     = 9;    { maximum length of reserved words }
   explen     = 32;   { length of exception names }
   maxrld     = 22;   { maximum length of real in digit form }
   varsqt     = 10;   { variable string quanta }
   prtlln     = 10;   { number of label characters to print in dumps }
   minocc     = 50;   { minimum occupancy for case tables }
   varmax     = 1000; { maximum number of logical variants to track }
   cstoccmax=4000; cixmax=10000;
   fillen     = maxids;
   extsrc     = '.pas'; { extention for source file }
   maxftl     = 519; { maximum fatal error }
   parfld     = 24;  { field length for intermediate parameters }

   { default field sizes for write }
   intdeff    = 11; { default field length for integer }
   reldeff    = 22; { default field length for real }
   sreldeff   = 14; { default field length for sreal }
   chrdeff    = 1;  { default field length for char (usually 1) }
   boldeff    = 5;  { default field length for boolean (usually 5 for 'false' }

   { command line parsing }
   maxlin     = 20000; { size of source line buffer }
   maxopt     = 33;    { number of options }
   optlen     = 10;    { maximum length of option words }

   { standard exceptions. Used for extension routines, this is a subset. }
   CommandLineTooLong      = 1;
   FunctionNotImplemented  = 2;
   FileDeleteFail          = 3;
   FileNameChangeFail      = 4;

type

                                                            (*describing:*)
                                                            (*************)

                                                            (*basic symbols*)
                                                            (***************)

     symbol = (ident,intconst,realconst,stringconst,notsy,mulop,addop,relop,
               lparent,rparent,lbrack,rbrack,comma,semicolon,period,arrow,
               colon,becomes,range,labelsy,constsy,typesy,varsy,funcsy,progsy,
               procsy,setsy,packedsy,arraysy,recordsy,filesy,beginsy,ifsy,
               casesy,repeatsy,whilesy,forsy,withsy,gotosy,endsy,elsesy,untilsy,
               ofsy,dosy,tosy,downtosy,thensy,nilsy,forwardsy,modulesy,usessy,
               privatesy,externalsy,cexternalsy,mexternalsy,viewsy,fixedsy,
               processsy,monitorsy,sharesy,
               classsy,issy,overloadsy,overridesy,referencesy,joinssy,staticsy,
               inheritedsy,selfsy,virtualsy,trysy,exceptsy,extendssy,onsy,
               resultsy,operatorsy,outsy,propertysy,channelsy,streamsy,othersy,
               hexsy,octsy,binsy,numsy);
     operatort = (mul,rdiv,andop,idiv,imod,plus,minus,orop,ltop,leop,geop,gtop,
                  neop,eqop,inop,noop,xorop,notop,
                  smul,splus,sminus, { saturated *, + and - }
                  bcmop);
     setofsys = set of symbol;
     chtp = (letter,number,special,illegal,
             chstrquo,chcolon,chperiod,chlt,chgt,chlparen,chspace,chlcmt,chrem,
             chhex,choct,chbin);
     { Here is the variable length string containment to save on space. strings
       strings are only stored in their length rounded to the nearest 10th. }
     strvsp = ^strvs; { pointer to variable length id string }
     strvs = record { id string variable length }
                 str:   packed array [1..varsqt] of char; { data contained }
                 next:  strvsp { next }
               end;

                                                            (*constants*)
                                                            (***********)
     setty = set of setlow..sethigh;
     cstclass = (reel,pset,strg,lint);
     csp = ^ constant;
     constant = record
                       next: csp; { next entry link }
                       case cclass: cstclass of
                         reel: (rval: real);
                         { a set constant is a list of base sets, this the
                           members 0..sethigh, the next those that follow }
                         pset: (pval: setty; pnxt: csp);
                         strg: (slgth: 0..strglgth; sval: strvsp);
                         { long integer or cardinal, as the two words of its
                           pattern, each the pattern of a cardinal }
                         lint: (llo, lhi: integer)
                       end;

     valu = record case intval: boolean of
                     true:  (ival: integer);
                     false: (valp: csp)
                   end;

                                                           (*data structures*)
                                                           (*****************)
     levrange = 0..maxlevel; addrrange = -maxaddr..maxaddr; stkoff = -maxaddr..maxaddr;
     { longs is the long integer and long cardinal types. They are placed
       after the sets because, as the sets, their values are held in store and
       operated on by address, and so they are among the structured types to
       the compiler. }
     structform = (scalar,subrange,pointer,power,longs,arrays,arrayc,records,
                   files,tagfld,variant,exceptf);
     declkind = (standard,declared);
     varinx = 0..varmax;
     vartbl = array [0..varmax] of integer; { variant value to logical table }
     vartpt = ^vartbl;
     stp = ^ structure;
     ctp = ^ identifier;

     structure = record
                   snm: integer; { serial number }
                   next: stp; { next entry link }
                   marked: boolean;   (*for test phase only*)
                   size: addrrange;
                   packing: boolean; { packing status }
                   case form: structform of
                     scalar:   (case scalkind: declkind of
                                  declared: (fconst: ctp); standard: ());
                     subrange: (rangetype: stp; min,max: valu);
                     pointer:  (eltype: stp);
                     power:    (elset: stp; matchpack: boolean);
                     longs:    ();
                     arrays:   (aeltype,inxtype: stp; tmpl: integer);
                     arrayc:   (abstype: stp);
                     records:  (fstfld: ctp; recvar: stp; recyc: stp);
                     files:    (filtype: stp);
                     tagfld:   (tagfieldp: ctp; fstvar: stp; vart: vartpt;
                                varts: varinx);
                     variant:  (nxtvar,subvar,caslst: stp; varfld: ctp;
                                varval: valu; varln: integer);
                     exceptf:  ()
                   end;

                                                            (*names*)
                                                            (*******)

     idclass = (types,konst,fixedt,vars,field,proc,func,alias);
     setofids = set of idclass;
     idkind = (actual,formal);
     idstr = packed array [1..maxids] of char;
     restr = packed array [1..reslen] of char;
     expstr = packed array [1..explen] of char;
     csstr = packed array [1..strglgth] of char;
     rlstr = packed array [1..maxrld] of char;
     keyrng = 1..33; { range of standard call keys }
     filnam = packed array [1..fillen] of char; { filename strings }
     lininx = 1..maxlin; { index for source line buffer }
     linbuf = packed array [lininx] of char; { buffer for source lines }
     optinx = 1..optlen; { index for option name }
     optstr = packed array [optinx] of char; { option name string }
     filptr = ^filrec;
     filrec = record next: filptr; fn: filnam; mn: strvsp; f: text;
                     priv: boolean; linecount, lineout: integer;
                     sb: linbuf; si: lininx; sl: 0..maxlin; lo: boolean;
                     fio: boolean; use: boolean; uselist: filptr end;
     partyp = (ptval, ptvar, ptview, ptout);
     { external declaration kind }
     extkindt = (extnone, extpascal, extc, extmodule);
     { procedure function attribute }
     fpattr = (fpanone,fpaoverload,fpastatic,fpavirtual,fpaoverride);
     identifier = record
                   snm: integer; { serial number }
                   name: strvsp; llink, rlink: ctp;
                   idtype: stp; next: ctp; keep: boolean;
                   refer: boolean;
                   case klass: idclass of
                     types: ();
                     konst: (values: valu);
                     vars:  (vkind: idkind; vlev: levrange; vaddr: addrrange;
                             isloc: boolean; threat: boolean; forcnt: integer; 
                             part: partyp; hdr: boolean; vext: boolean; 
                             vmod: filptr; inilab: integer; skplab: integer; 
                             ininxt: ctp; dblptr: boolean);
                     fixedt: (floc: integer; fext: boolean; fmod: filptr);
                     field: (fldaddr: addrrange; varnt: stp; varlb: ctp;
                             tagfield: boolean; taglvl: integer;
                             varsaddr: addrrange; varssize: addrrange;
                             vartl: integer);
                     proc, func:  (pfaddr: addrrange; pflist: ctp; { param list }
                                   pfnum: integer; { number of parameters }
                                   locpar: addrrange; { size of parameters }
                                   locstr: addrrange; { start of locals }
                                   locspc: addrrange; { space occupied by locals }
                                   asgn: boolean; { assigned }
                                   pext: boolean; pmod: filptr; pfattr: fpattr;
                                   pfvaddr: addrrange; pfvid: ctp;
                                   grppar, grpnxt: ctp;
                                   case pfdeckind: declkind of
                              standard: (key: keyrng);
                              declared: (pflev: levrange; pfname: integer;
                                          case pfkind: idkind of
                                           actual: (forwdecl, sysrot: boolean;
                                                    extern: extkindt;
                                                    cconv: boolean;
                                                    { property: 0 = not,
                                                      1 = read function,
                                                      2 = write procedure,
                                                      and the other of
                                                      the pair }
                                                    pfprp: integer;
                                                    pfpro: ctp);
                                           formal: ()));
                     alias: (actid: ctp; { actual id })
                   end;

     where = (blck,crec,vrec,rec);

                                                            (*expressions*)
                                                            (*************)
     attrkind = (cst,varbl,expr);
     vaccess = (drct,indrct,inxd);

     attr = record symptr: ctp; typtr: stp; spv: boolean;
              { operand is an integer known to be non-negative (a constant
                or a subrange without negative values). Such an operand
                combines with a cardinal without conversion. Set by load,
                and only valid for a loaded integer operand. }
              nneg: boolean;
              { operand is the result of a function. That is held as a real
                where the function is sreal. Set by selector. }
              frs: boolean;
              case kind: attrkind of
                cst:   (cval: valu);
                varbl: (packing: boolean; packcom: boolean;
                        tagfield: boolean; taglvl: integer; varnt: stp;
                        ptrref: boolean; vartagoff: addrrange;
                        varssize: addrrange; vartl: integer; pickup: boolean;
                        dblptr: boolean;
                        case access: vaccess of
                          drct: (vlevel: levrange; dplmt: addrrange);
                          indrct: (idplmt: addrrange);
                          inxd: ());
                expr: ()
              end;

                                                                 (*labels*)
                                                                 (********)
     lbp = ^ labl;
     labl = record { 'goto' label }
                   nextlab: lbp;     { next list link }
                   defined: boolean; { label defining point was seen }
                   labval,           { numeric value of label }
                   labname: integer; { internal sequental name of label }
                   labid:   strvsp;  { id in case of identifier label }
                   vlevel: levrange; { procedure level of definition }
                   slevel:  integer; { statement level of definition }
                   ipcref:  boolean; { was referenced by another proc/func }
                   minlvl:  integer; { minimum goto reference statement lvl }
                   bact:    boolean; { containing block is active }
                   refer:   boolean  { was referred to }
            end;

     disprange = 0..displimit;
     disprec = record                      (*=blck:   id is variable id*)
                 fname: ctp; flabel: lbp;  (*=crec:   id is field id in record with*)
                 fconst: csp; fstruct: stp;
                 packing: boolean;         { used for with derived from packed }
                 packcom: boolean;         { used for with derived from packed }
                 ptrref: boolean;          { used for with derived from pointer }
                 define: boolean;          { is this a defining block? }
                 modnam: strvsp;           { module name for block (if exists) }
                 inilst: ctp;              { initializer list }
                 oprprc: array [operatort] of ctp; { operator functions }
                 case occur: where of      (*   constant address*)
                   crec: (clev: levrange;  (*=vrec:   id is field id in record with*)
                          cdspl: addrrange);(*   variable address*)
                   vrec: (vdspl: addrrange);
                   blck: (bname: ctp);     { block id }
                   rec: ()
               end;                        (* --> procedure withstatement*)

     { external file tracking entries }
     extfilep = ^filerec;
     filerec = record filename:idstr; nextfile:extfilep end;

     { case statement tracking entries }
     cip = ^caseinfo;
     caseinfo = record next: cip;
                  csstart: integer;
                  cslabs,cslabe: integer
                end;

     { fixed container initializer list: collected element values used to
       determine the container geometry before emitting (see fixeddeclaration) }
     fixlp = ^fixlst;
     fixlst = record next: fixlp; fval: valu; ftyp: stp end;

     { tag tracking entries }
     ttp = ^tagtrk;
     tagtrk = record
                ival: integer;
                next: ttp
              end;

     { 'with' tracking entries }
     wtp = ^wthtrk;
     wthtrk = record next: wtp;
                 sl: integer
              end;

     stdrng = 1..maxstd; { range of standard name entries }
     oprange = 0..maxins;
     modtyp = (mtprogram, mtmodule); { type of current module }
     byte = 0..255; { 8-bit byte }
     bytfil = packed file of byte; { untyped file of bytes }
     { temp entries for sets }
     tmpptr = ^tmpety;
     tmpety = record
       next: tmpptr; { next set temp in line }
       occu: boolean; { occupied status }
       auto: boolean; { clear automatically }
       off: stkoff; { stack offset }
       len: addrrange { length }
     end;
     { rip label entries for forward reference resolution }
     ripptr = ^ripety;
     ripety = record
       next: ripptr; { next entry in chain }
       lab: integer; { label number }
       off: addrrange { base offset (lcs+lsize+soff) }
     end;
     errptr = ^errlin;
     errlin = record { line error tracking }
       next: errptr; { next entry }
       errlin: integer; { line number }
     end;
     filext = packed array [1..4] of char; { filename extension }

(*-------------------------------------------------------------------------*)

var

    prd: text;                      { input source file }
    prr: text;                      { output code file }

    prdval: boolean;                { input source file parsed }
    prrval: boolean;                { output intermediate file parsed }
    prdopn: boolean;                { input source file open }
    prropn: boolean;                { output intermediate file open }

                                    (*returned by source program scanner
                                     insymbol:
                                     **********)

    sy: symbol;                     (*last symbol*)
    op: operatort;                  (*classification of last symbol*)
    val: valu;                      (*value of last constant*)
    lgth: integer;                  (*length of last string constant*)
    id: idstr;                      (*last identifier (possibly truncated)*)
    kk: 1..maxids;                  (*nr of chars in last identifier*)

    { pushback system, last and next variables }
    lsy: symbol; lop: operatort; lval: valu; llgth: integer;
    lid: idstr; lkk: 1..maxids;
    nsy: symbol; nop: operatort; nval: valu; nlgth: integer;
    nid: idstr; nkk: 1..maxids; nvalid: boolean;

                                    (*counters:*)
                                    (***********)

    chcnt: integer;                 (*character counter*)
    ic,gc: addrrange;               (*data location and instruction counter*)
    lc,lcs: stkoff;

                                    (*switches:*)
                                    (***********)

    dp: boolean;                    (*declaration part*)
    list: boolean;                  { -- l: source program listing }
    dolineinfo: boolean;            { -- z: Output line information on listing }
    prcode: boolean;                { -- c: print symbolic code }
    prtables: boolean;              { -- t: displaying ident and struct tables }
    chkvar: boolean;                { -- v: check variant records }
    debug: boolean;                 { -- d: Debug checks }
    chkref: boolean;                { -- r: Reference checks }
    chkudtc, chkudtf: boolean;      { -- u: Check undefined tagfields, candidate
                                         and final }
    iso7185: boolean;               { -- s: restrict to iso7185 language }
    dodmplex: boolean;              { -- x: dump lexical }
    doprtryc: boolean;              { -- z: dump recycling tracker counts }
    doprtlab: boolean;              { -- b: print labels }
    dodmpdsp: boolean;              { -- y: dump the display }
    chkvbk: boolean;                { -- i: check VAR block violations }
    experr: boolean;                { -- ee/experror: expanded error
                                         descriptions }
    amd64_sysv: boolean;            { -- amd64_sysv: use SYS V AMD64 ABI
                                         calling convention }
    amdpar: boolean;                { -- amdpar: warn on gaps in AMD64
                                         register parameter assignment (for
                                         code that interfaces directly with C) }
    arm64_sysv: boolean;            { -- arm64_sysv: use the AAPCS64 (ARM64)
                                         calling convention }
    windows: boolean;               { -- windows: use Windows calling
                                         convention (passed through to pgen) }

    { switches passed through to pint }

    { -- o: check arithmetic overflow }
    { -- g: dump label definitions }
    { -- f: perform source level debugging }
    { -- m: break heap returned blocks as occupied }
    { -- h: add source line sets to code }
    { -- n: obey heap space recycle requests }
    { -- p: check reuse of freed entry }
    { -- q: check undefined accesses }
    { -- w: enter debugger on run }
    { -- a: enter debugger on fault }
    { -- e: output P-machine code deck and stop }

    { unused options }

    { -- j }
    { -- k }
    { -- z }

                                    (*pointers:*)
                                    (***********)
    parmptr,
    intptr,crdptr,lintptr,lcrdptr,realptr,srealptr,lrealptr,charptr,
    boolptr,nilptr,textptr,
    exceptptr,stringptr,pstringptr,
    byteptr,vectorptr,matrixptr,
    abyteptr,scharptr,fbyteptr,
    pbyteptr,pabyteptr: stp;        (*pointers to entries of standard ids*)
    utypptr,ucstptr,uvarptr,
    ufldptr,uprcptr,ufctptr,        (*pointers to entries for undeclared ids*)
    fwptr: ctp;                     (*head of chain of forw decl type ids*)
    outputptr,inputptr,
    prdptr,prrptr,errorptr,
    listptr,commandptr: ctp;        { pointers to default files }
    usclrptr: ctp;                  { used to satisfy broken record tag fields }
    fextfilep: extfilep;            (*head of chain of external files*)
    wthstk: wtp;                    { stack of with entries active }

                                    (*bookkeeping of declaration levels:*)
                                    (************************************)

    level: levrange;                (*current static level*)
    disx,                           (*level of last id searched by searchid*)
    top: disprange;                 (*top of display*)
    ptop: disprange;                { top of pile }

    display:                        (*where:   means:*)
      array [disprange] of disprec;

    pile:                           { pile of joined/class contexts }
      array [disprange] of disprec;

                                    (*error messages:*)
                                    (*****************)

    errinx: 0..10;                  (*nr of errors in current source line*)
    errlist:
      array [1..10] of
        packed record pos: integer;
                      nmr: 1..maxftl
               end;



                                    (*expression compilation:*)
                                    (*************************)

    gattr: attr;                    (*describes the expr currently compiled*)

                                    (*vector assignment:*)
                                    (********************)

    vecmode: boolean;               { compiling the expression of a vector
                                      or matrix assignment, done element by
                                      element }
    vectyp: stp;                    { type of the vector or matrix assigned }
    vecdms: integer;                { its dimensions, 1 or 2 }
    vecfix: boolean;                { its lengths are fixed }
    vecidx: array [1..2] of stkoff; { temps of the element indexes }
    veclen: array [1..2] of integer; { lengths if fixed }
    veclnt: array [1..2] of stkoff; { temps of the lengths if not }
    veccnt: integer;
    { properties, Pascaline 6.37. A property is a read function, and a write
      procedure with the value written as its parameter. }
    prpasg: boolean; { call is the write of a property, by assignment }
    prpres: ctp; { variable to return as the result of a property read }
    prpfin: boolean; { statement is the return of that result }
    { N-range sets. The size of a set is that of its base type. The member of
      a set constructor that is an integer has no bound that can be used, and
      takes the size of the set the expression is destined for, which is
      this, or nil for none. }
    settgt: stp;
    setcl, setcr: integer; { sizes of the operands of a set comparison }
    { The exception frame of a module, Pascaline 6.29. The destructor of a
      module holds an exception frame over the rest of the module chain,
      which it calls. }
    moddes: boolean; { block is the destructor of a module }
    modtry: boolean; { statement is the exception frame of a module }
    modnxt: integer; { label of the rest of the module chain }                { vector or matrix operands seen }

                                    (*structured constants:*)
                                    (***********************)

    constbegsys,simptypebegsys,typebegsys,blockbegsys,selectsys,facbegsys,
    statbegsys,typedels,pfbegsys: setofsys;
    chartp : array[char] of chtp;
    rw:  array [1..maxres(*nr. of res. words*)] of restr;
    rsy: array [1..maxres(*nr. of res. words*)] of symbol;
    ssy: array [char] of symbol;
    rop: array [1..maxres(*nr. of res. words*)] of operatort;
    sop: array [char] of operatort;
    na:  array [stdrng] of restr;
    mn:  array [0..maxins] of packed array [1..3] of char;
    sna: array [1..maxsp] of packed array [1..4] of char;
    cdx: array [0..maxins] of integer;
    cdxs: array [1..6, 1..8] of integer;
    pdx: array [1..maxsp] of integer;
    ordint: array [char] of integer;

    intlabel,mxint10,maxpow10: integer;
    { Maximum value of cardinal on the target. Cardinal values are kept in
      integers in the compiler (constants, bounds) as the bit pattern of
      the unsigned value, see crd() and int(). }
    crdmax: integer;
    entname: integer;
    errtbl: array [1..maxftl] of integer; { error occurence tracking }
    errltb: array [1..maxftl] of errptr; { error line tracking }
    toterr: integer; { total errors in program }
    topnew, topmin: integer;
    cstptr: array [1..cstoccmax] of csp;
    cstptrix: 0..cstoccmax;
    (*allows referencing of noninteger constants by an index
      (instead of a pointer), which can be stored in the p2-field
      of the instruction record until writeout.
      --> procedure load, procedure writeout*)
    curmod: modtyp; { type of current module }
    nammod: strvsp; { name of current module }
    incstk: filptr; { stack of included files }
    inclst: filptr; { discard list for includes }
    tmplst: tmpptr; { list of active temps }
    tmpfre: tmpptr; { free temp entries }
    riplst: ripptr; { list of rip labels pending resolution }

    { Recycling tracking counters, used to check for new/dispose mismatches. }
    strcnt: integer; { strings }
    cspcnt: integer; { constants }
    stpcnt: integer; { structures }
    ctpcnt: integer; { identifiers }
    lbpcnt: integer; { label counts }
    filcnt: integer; { file tracking counts }
    cipcnt: integer; { case entry tracking counts }
    ttpcnt: integer; { tag tracking entry counts }
    wtpcnt: integer; { with tracking entry counts }

    { serial numbers to label structure and identifier entries for dumps }
    ctpsnm: integer;
    stpsnm: integer;

    breakflag: boolean; { user break signaled }

    f: boolean; { flag for if error number list entries were printed }
    i: 1..maxftl; { index for error number tracking array }
    oi: 1..maxopt; oni: optinx;
    ep, epl: errptr; { error line pointers }
    srcfil(fillen): string; { name of input source file }
    desfil(fillen): string; { name of output destination file }
    errfil(fillen): string; { name of error output file }
    p(fillen), n(fillen), e(fillen): string; { filename components }
    errf: text;             { error output file }
    errfopn: boolean;       { error file is open }
    errfval: boolean;       { error file was specified }
    lstfull: boolean;       { full source listing redirected to the error file }

    fp: filptr;
    ii: lininx;

    { command line parsing }
    cmdhan: parse.parhan; { parse handle for command line }
    option: array [1..maxopt] of boolean; { option array }
    options: array [1..maxopt] of boolean; { option was set array }
    opts: array [1..maxopt] of optstr; { short option names }
    optsl: array [1..maxopt] of optstr; { long option names }
    incbuf: linbuf; { include file buffer }

(*-------------------------------------------------------------------------*)

                           { recycling controls }

(*-------------------------------------------------------------------------*)

  { get string quanta }
  procedure getstr(var p: strvsp);
  begin
     new(p); { get new entry }
     strcnt := strcnt+1 { count }
  end;

  { recycle string quanta list }
  procedure putstrs(p: strvsp);
  var p1: strvsp;
  begin
    while p <> nil do begin
      p1 := p; p := p^.next; dispose(p1); strcnt := strcnt-1
    end
  end;

  { get label entry }
  procedure getlab(var p: lbp);
  begin
     new(p); { get new entry }
     lbpcnt := lbpcnt+1 { add to count }
  end;

  { recycle label entry }
  procedure putlab(p: lbp);
  begin
     putstrs(p^.labid); { release any id label }
     dispose(p); { release entry }
     lbpcnt := lbpcnt-1 { remove from count }
  end;

  { push constant entry to list }
  procedure pshcst(p: csp);
  begin
     { push to constant list }
     p^.next := display[top].fconst;
     display[top].fconst := p;
     cspcnt := cspcnt+1 { count entries }
  end;

  { make a new, empty set constant }
  procedure newset(var lvp: csp);
  begin
    new(lvp,pset); pshcst(lvp); lvp^.cclass := pset; lvp^.pval := [];
    lvp^.pnxt := nil
  end;

  { add the members l..h to a set constant }
  procedure setadd(lvp: csp; l, h: integer);
  var c, lo, hi: integer; p, q: csp;
  begin
    if (l >= setlow) and (l <= h) then begin
      p := lvp;
      for c := 0 to h div (sethigh+1) do begin
        if c > 0 then begin
          if p^.pnxt = nil then begin newset(q); p^.pnxt := q end;
          p := p^.pnxt
        end;
        if c >= l div (sethigh+1) then begin
          lo := setlow; if c = l div (sethigh+1) then lo := l mod (sethigh+1);
          hi := sethigh; if c = h div (sethigh+1) then hi := h mod (sethigh+1);
          p^.pval := p^.pval+[lo..hi]
        end
      end
    end
  end;

  { find the size of a set constant in bytes, that of the base sets up to the
    last that has a member }
  function cstlen(lvp: csp): integer;
  var n, l: integer;
  begin n := 0; l := 1;
    while lvp <> nil do begin
      n := n+1; if lvp^.pval <> [] then l := n; lvp := lvp^.pnxt
    end;
    cstlen := l*setsize
  end;

  { Write a set constant to the intermediate, as the members between "(" and
    ")", for a set of the size given. Members past that size are left out. A
    base set is a list of members. A longer set has its size first, a run of
    members is written as "l..h", and the list is continued over lines. dc
    returns the number of characters written on the last line. }
  procedure wrtcset(lvp: csp; sz: integer; var dc: integer);
  var j, k, m, lo, hi, n: integer;

    { write the run of members found }
    procedure wrtrun;
    begin
      if hi >= 0 then begin
        if n = 8 then begin writeln(prr); write(prr,' ':8); n := 0; dc := 8 end;
        write(prr,' ',lo:1); dc := dc+parfld;
        if hi > lo then write(prr,'..',hi:1);
        n := n+1
      end
    end;

  begin dc := 1; n := 0; lo := 0; hi := -1;
    if sz <> setsize then begin write(prr,sz:1,' '); dc := dc+parfld end;
    write(prr,'('); j := 0;
    while lvp <> nil do begin
      for k := setlow to sethigh do
        if k in lvp^.pval then begin
          m := j+k;
          if m div (sethigh+1) < sz div setsize then begin
            if sz = setsize then begin write(prr,' ',m:3); dc := dc+4 end
            else if m = hi+1 then hi := m
            else begin wrtrun; lo := m; hi := m end
          end
        end;
      lvp := lvp^.pnxt; j := j+sethigh+1
    end;
    if sz <> setsize then wrtrun;
    write(prr,')'); dc := dc+1
  end;

  { find if a set constant is empty }
  function cstnul(lvp: csp): boolean;
  var r: boolean;
  begin r := true;
    while lvp <> nil do begin
      if lvp^.pval <> [] then r := false; lvp := lvp^.pnxt
    end;
    cstnul := r
  end;

  { recycle constant entry }
  procedure putcst(p: csp);
  begin
     { recycle string if present }
     if p^.cclass = strg then putstrs(p^.sval);
     { release entry }
     case p^.cclass of
       reel: dispose(p, reel);
       pset: dispose(p, pset);
       strg: dispose(p, strg);
       lint: dispose(p, lint)
     end;
     cspcnt := cspcnt-1 { remove from count }
  end;

  { push structure entry to list }
  procedure pshstc(p: stp);
  begin
     { push to structures list }
     p^.next := display[top].fstruct;
     display[top].fstruct := p;
     stpcnt := stpcnt+1; { count entries }
     stpsnm := stpsnm+1; { identify entry in dumps }
     p^.snm := stpsnm
  end;

  { recycle structure entry }
  procedure putstc(p: stp);
  begin
     { release entry }
     case p^.form of
       scalar:   if p^.scalkind = declared then dispose(p, scalar, declared)
                                           else dispose(p, scalar, standard);
       subrange: dispose(p, subrange);
       pointer:  dispose(p, pointer);
       power:    dispose(p, power);
       longs:    dispose(p, longs);
       arrays:   dispose(p, arrays);
       arrayc:   dispose(p, arrayc);
       records:  dispose(p, records);
       files:    dispose(p, files);
       tagfld:   begin dispose(p^.vart); dispose(p, tagfld) end;
       variant:  dispose(p, variant);
       exceptf:  dispose(p, exceptf)
     end;
     stpcnt := stpcnt-1
  end;

  { initialize and register identifier entry }
  procedure ininam(p: ctp);
  begin
     ctpcnt := ctpcnt+1; { count entry }
     { clear fixed entries }
     p^.idtype := nil; p^.keep := false; p^.refer := false;
     p^.name := nil; p^.llink := nil; p^.rlink := nil; p^.next := nil;
     ctpsnm := ctpsnm+1; { identify entry in dumps }
     p^.snm := ctpsnm
  end;

  procedure putnam(p: ctp); forward;

  { recycle parameter list }
  procedure putparlst(p: ctp);
  var p1: ctp;
  begin
    while p <> nil do begin
      p1 := p; p := p^.next;
      putnam(p1) { release }
    end
  end;

  { recycle identifier entry }
  procedure putnam(p: ctp);
  var p1: ctp;
  begin
     if (p^.klass = proc) or (p^.klass = func) then begin
        putparlst(p^.pflist); p^.pflist := nil;
        if p = p^.grppar then while p^.grpnxt <> nil do begin
          { scavenge the group list }
          p1 := p^.grpnxt; p^.grpnxt := p1^.grpnxt;
          putnam(p1) { release }
        end;
        { the write procedure of a property goes with its read function }
        if p^.klass = func then
          if p^.pfdeckind = declared then
            if p^.pfkind = actual then
              if (p^.pfprp = 1) and (p^.pfpro <> nil) and
                 (p = p^.grppar) then begin
                p1 := p^.pfpro; p^.pfpro := nil; putnam(p1)
              end
     end;
     if p^.klass <> alias then putstrs(p^.name); { release name string }
     { release entry according to class }
     case p^.klass of
       types: dispose(p, types);
       konst: dispose(p, konst);
       vars:  dispose(p, vars);
       fixedt: dispose(p, fixedt);
       field: dispose(p, field);
       proc: if p^.pfdeckind = standard then dispose(p, proc, standard)
                                        else if p^.pfkind = actual then
                                            dispose(p, proc, declared, actual)
                                          else dispose(p, proc, declared, formal);
       func: if p^.pfdeckind = standard then dispose(p, func, standard)
                                        else if p^.pfkind = actual then
                                            dispose(p, func, declared, actual)
                                          else dispose(p, func, declared, formal);
       alias: dispose(p, alias)
     end;
     ctpcnt := ctpcnt-1 { remove from count }
  end;

  { recycle identifier tree }
  procedure putnams(p: ctp);
  begin
    if p <> nil then begin
      putnams(p^.llink); { release left }
      putnams(p^.rlink); { release right }
      { "keep" means it is a parameter and stays with it's procedure or
        function entry. }
      if not p^.keep then putnam(p) { release the id entry }
    end
  end;

  { initialize display record }
  procedure inidsp(var dr: disprec);
    var oi: operatort;
  begin
    with dr do begin
      fname := nil;
      flabel := nil;
      fconst := nil;
      fstruct := nil;
      packing := false;
      packcom := false;
      ptrref := false;
      define := false;
      modnam := nil;
      inilst := nil;
      for oi := mul to bcmop do oprprc[oi] := nil
    end
  end;

  { scrub display level }
  procedure putdsp(var dr: disprec);
     var llp: lbp; lvp: csp; lsp: stp; oi: operatort;
     { release substructure }
     procedure putsub(p: stp);
        var p1: stp;
     begin
        { clear record recycle list if record }
        if p^.form = records then begin
           { clear structure list }
           while p^.recyc <> nil do begin
              { remove top of list }
              p1 := p^.recyc; p^.recyc := p1^.next;
              putsub(p1) { release that element }
           end;
           putnams(p^.fstfld) { clear id list }
        end else if p^.form = tagfld then begin
              if p^.tagfieldp <> nil then
                 { recycle anonymous tag fields }
                 if p^.tagfieldp^.name = nil then putnam(p^.tagfieldp)
        end;
        putstc(p) { release head entry }
     end;
  begin { putdsp }
    putnams(dr.fname); { dispose of identifier tree }
    { dispose of label list }
    while dr.flabel <> nil do begin
      llp := dr.flabel; dr.flabel := llp^.nextlab; putlab(llp)
    end;
    { dispose of constant list }
    while dr.fconst <> nil do begin
      lvp := dr.fconst; dr.fconst := lvp^.next; putcst(lvp)
    end;
    { dispose of structure list }
    while dr.fstruct <> nil do begin
      { remove top from list }
      lsp := dr.fstruct; dr.fstruct := lsp^.next; putsub(lsp)
    end;
    { dispose of module name }
    putstrs(dr.modnam);
    for oi := mul to bcmop do
      if dr.oprprc[oi] <> nil then putnam(dr.oprprc[oi]);
  end; { putdsp }

  { scrub all display levels until given }
  procedure putdsps(l: disprange);
  var t: disprange;
  begin
    if l > top then begin
      writeln('*** Error: Compiler internal error');
      goto 99
    end;
    t := top;
    while t > l do begin
      putdsp(display[t]); t := t-1
    end
  end;

  { scrub the pile }
  procedure putpile;
  var t: disprange;
  begin
    if ptop > 0 then for t := ptop-1 downto 0 do putdsp(pile[t])
  end;

  { get external file entry }
  procedure getfil(var p: extfilep);
  begin
     new(p); { get new entry }
     filcnt := filcnt+1 { count entry }
  end;

  { recycle external file entry }
  procedure putfil(p: extfilep);
  begin
     dispose(p); { release entry }
     filcnt := filcnt-1 { count entry }
  end;

  { get case tracking entry }
  procedure getcas(var p: cip);
  begin
     new(p); { get new entry }
     cipcnt := cipcnt+1 { count entry }
  end;

  { recycle case tracking entry }
  procedure putcas(p: cip);
  begin
     dispose(p); { release entry }
     cipcnt := cipcnt-1 { count entry }
  end;

  { get tag tracking entry }
  procedure gettag(var p: ttp);
  begin
     new(p); { get new entry }
     ttpcnt := ttpcnt+1 { count entry }
  end;

  { recycle tag tracking entry }
  procedure puttag(p: ttp);
  begin
     dispose(p); { release entry }
     ttpcnt := ttpcnt-1 { count entry }
  end;

  { push to with stack }
  procedure pshwth(sl: integer);
  var p: wtp;
  begin
    new(p); { get a new entry }
    p^.next := wthstk; { push to stack }
    wthstk := p;
    p^.sl := sl; { mark level }
    wtpcnt := wtpcnt+1 { count entry }
  end;

  { pop from with stack }
  procedure popwth;
  var p: wtp;
  begin
    if wthstk = nil then begin
      writeln; writeln('*** Compiler error: with stack underflow');
      goto 99
    end else begin
      p := wthstk;
      wthstk := p^.next;
      dispose(p);
      wtpcnt := wtpcnt-1
    end
  end;

(*-------------------------------------------------------------------------*)

                { character and string quanta functions }

(*-------------------------------------------------------------------------*)

  { find reserved word string equal to id string }
  function strequri(a: restr; var b: idstr): boolean;
  var m: boolean; i: integer;
  begin
    m := true;
    for i := 1 to reslen do if lcase(a[i]) <> lcase(b[i]) then m := false;
    for i := reslen+1 to maxids do if b[i] <> ' ' then m := false;
    strequri := m
  end { equstr };

  { write variable length id string to file }
  procedure writev(var f: text; s: strvsp; fl: integer);
  var i: integer; c: char;
  begin i := 1;
    while fl > 0 do begin
      c := ' '; if s <> nil then begin c := s^.str[i]; i := i+1 end;
      write(f, c); fl := fl-1;
      if i > varsqt then begin s := s^.next; i := 1 end
    end
  end;

  { find padded length of variable length id string }
  function lenpv(s: strvsp): integer;
  var lc, cc, i: integer;
  begin lc := 0; cc := 0;
    while s <> nil do begin
      for i := 1 to varsqt do begin
        cc := cc+1; if s^.str[i] <> ' ' then lc := cc
      end;
      s := s^.next
    end;
    lenpv := lc
  end;

  { write padded string to file }
  procedure writevp(var f: text; s: strvsp);
  var l, cc, i: integer;
  begin l := lenpv(s); cc := 0;
    while s <> nil do begin
      for i := 1 to varsqt do begin
        cc := cc+1; if cc <= l then write(f, s^.str[i])
      end;
      s := s^.next
    end
  end;

  { assign identifier fixed to variable length string, including allocation }
  procedure strassvf(var a: strvsp; var b: idstr);
  var i, j, l: integer; p, lp: strvsp;
  begin l := maxids; p := nil; a := nil; j := 1; lp := nil;
    while (l > 1) and (b[l] = ' ') do l := l-1; { find length of fixed string }
    if b[l] = ' ' then l := 0;
    for i := 1 to l do begin
      if j > varsqt then p := nil;
      if p = nil then begin
        getstr(p); p^.next := nil; j := 1;
        if a = nil then a := p else lp^.next := p; lp := p
      end;
      p^.str[j] := b[i]; j := j+1
    end;
    if p <> nil then for j := j to varsqt do p^.str[j] := ' '
  end;

  { assign reserved word fixed to variable length string, including allocation }
  procedure strassvr(var a: strvsp; b: restr);
  var i, j, l: integer; p, lp: strvsp;
  begin l := reslen; p := nil; a := nil; lp := nil; j := 1;
    while (l > 1) and (b[l] = ' ') do l := l-1; { find length of fixed string }
    if b[l] = ' ' then l := 0;
    for i := 1 to l do begin
      if j > varsqt then p := nil;
      if p = nil then begin
        getstr(p); p^.next := nil; j := 1;
        if a = nil then a := p else lp^.next := p; lp := p
      end;
      p^.str[j] := b[i]; j := j+1
    end;
    if p <> nil then for j := j to varsqt do p^.str[j] := ' '
  end;

  { assign exception word fixed to variable length string, including allocation }
  procedure strassve(var a: strvsp; b: expstr);
  var i, j, l: integer; p, lp: strvsp;
  begin l := explen; p := nil; a := nil; lp := nil; j := 1;
    while (l > 1) and (b[l] = ' ') do l := l-1; { find length of fixed string }
    if b[l] = ' ' then l := 0;
    for i := 1 to l do begin
      if j > varsqt then p := nil;
      if p = nil then begin
        getstr(p); p^.next := nil; j := 1;
        if a = nil then a := p else lp^.next := p; lp := p
      end;
      p^.str[j] := b[i]; j := j+1
    end;
    if p <> nil then for j := j to varsqt do p^.str[j] := ' '
  end;

  { assign constant string fixed to variable length string, including allocation }
  procedure strassvc(var a: strvsp; b: csstr; l: integer);
  var i, j: integer; p, lp: strvsp;
  begin p := nil; a := nil; lp := nil; j := 1;
    for i := 1 to l do begin
      if j > varsqt then p := nil;
      if p = nil then begin
        getstr(p); p^.next := nil; j := 1;
        if a = nil then a := p else lp^.next := p; lp := p
      end;
      p^.str[j] := b[i]; j := j+1
    end;
    if p <> nil then for j := j to varsqt do p^.str[j] := ' '
  end;

  { assign variable length string to fixed identifier }
  procedure strassfv(var a: idstr; b: strvsp);
  var i, j: integer;
  begin for i := 1 to maxids do a[i] := ' '; i := 1;
     while b <> nil do begin
        for j := 1 to varsqt do begin a[i] := b^.str[j]; i := i+1 end;
        b := b^.next
     end
  end;

  { compare variable length id strings }
  function strequvv(a, b: strvsp): boolean;
  var m: boolean; i: integer;
  begin
    m := true;
    while (a <> nil) and (b <> nil) do begin
      for i := 1 to varsqt do if lcase(a^.str[i]) <> lcase(b^.str[i]) then m := false;
      a := a^.next; b := b^.next
    end;
    if a <> b then m := false;
    strequvv := m
  end;

  { compare variable length id strings, a < b }
  function strltnvv(a, b: strvsp): boolean;
  var i: integer; ca, cb: char;
  begin ca := ' '; cb := ' ';
    while (a <> nil) or (b <> nil) do begin
      i := 1;
      while (i <= varsqt) and ((a <> nil) or (b <> nil)) do begin
        if a <> nil then ca := lcase(a^.str[i]) else ca := ' ';
        if b <> nil then cb := lcase(b^.str[i]) else cb := ' ';
        if ca <> cb then begin a := nil; b := nil end;
        i := i+1
      end;
      if a <> nil then a := a^.next; if b <> nil then b := b^.next
    end;
    strltnvv := ca < cb
  end;

  { compare variable length id string to fixed }
  function strequvf(a: strvsp; var b: idstr): boolean;
  var m: boolean; i, j: integer; c: char;
  begin
    m := true; j := 1;
    for i := 1 to maxids do begin
      c := ' '; if a <> nil then begin c := a^.str[j]; j := j+1 end;
      if lcase(c) <> lcase(b[i]) then m := false;
      if j > varsqt then begin a := a^.next; j := 1 end
    end;
    strequvf := m
  end;

  { compare variable length id string to fixed, a < b }
  function strltnvf(a: strvsp; var b: idstr): boolean;
  var i, j, f: integer; c: char;
  begin
    i := 1; j := 1;
    while i < maxids do begin
      c := ' '; if a <> nil then begin c := a^.str[j]; j := j+1 end;
      if lcase(c) <> lcase(b[i]) then begin f := i; i := maxids end else i := i+1;
      if j > varsqt then begin a := a^.next; j := 1 end
    end;
    strltnvf := lcase(c) < lcase(b[f])
  end;

  { get character from variable length string }
  function strchr(a: strvsp; x: integer): char;
  var c: char; i: integer; q: integer;
  begin
     c := ' '; i := 1; q := 1;
     while i < x do begin
        if q >= varsqt then begin q := 1; if a <> nil then a := a^.next end
        else q := q+1;
        i := i+1
     end;
     if a <> nil then c := a^.str[q];
     strchr := c
  end;

  { put character to variable length string }

  procedure strchrass(var a: strvsp; x: integer; c: char);
  var i: integer; q: integer; p, l: strvsp;
  procedure getsqt;
  var y: integer;
  begin
     if p = nil then begin getstr(p); for y := 1 to varsqt do p^.str[y] := ' ';
        p^.next := nil; if a = nil then a := p else l^.next := p
     end
  end;
  begin
     i := 1; q := 1; p := a; l := nil;
     getsqt;
     while i < x do begin
        if q >= varsqt then begin q := 1; l := p; p := p^.next; getsqt end
        else q := q+1;
        i := i+1
     end;
     p^.str[q] := c
  end;

  { concatenate reserved word fixed to variable length string, including
    allocation }
  procedure strcatvr(var a: strvsp; b: restr);
  var i, j, l: integer;
  begin l := reslen;
    while (l > 1) and (b[l] = ' ') do l := l-1; { find length of fixed string }
    if b[l] = ' ' then l := 0;
    j := lenpv(a); j := j+1;
    for i := 1 to l do begin strchrass(a, j, b[i]); j := j+1 end
  end;

(*-------------------------------------------------------------------------*)

                        { Boolean integer emulation }

(*-------------------------------------------------------------------------*)

function bnot(a: integer): integer;
var i, r, p: integer;
begin
  r := 0; p := 1; i := maxint;
  while i <> 0 do begin
    if not odd(a) then r := r+p;
    a := a div 2; i := i div 2;
    if i > 0 then p := p*2
  end;
  bnot := r
end;

function bor(a, b: integer): integer;
var i, r, p: integer;
begin
  r := 0; p := 1; i := maxint;
  while i <> 0 do begin
    if odd(a) or odd(b) then r := r+p;
    a := a div 2; b := b div 2; i := i div 2;
    if i > 0 then p := p*2
  end;
  bor := r
end;

function band(a, b: integer): integer;
var i, r, p: integer;
begin
  r := 0; p := 1;  i := maxint;
  while i <> 0 do begin
    if odd(a) and odd(b) then r := r+p;
    a := a div 2; b := b div 2; i := i div 2;
    if i > 0 then p := p*2
  end;
  band := r
end;

function bxor(a, b: integer): integer;
var i, r, p: integer;
begin
  r := 0; p := 1; i := maxint;
  while i <> 0 do begin
    if odd(a) <> odd(b) then r := r+p;
    a := a div 2; b := b div 2; i := i div 2;
    if i > 0 then p := p*2
  end;
  bxor := r
end;

{ Cardinals in the compiler

  The compiler keeps the value of a cardinal constant or bound in an integer,
  as the bit pattern of the unsigned value. The values above maxint thus
  appear negative where the target integer is the size of ours, and must not
  be compared or calculated as integers. i2c() gives the cardinal such a
  pattern stands for, which the compiler can calculate with, and c2i() the
  pattern for a cardinal. }

function i2c(i: integer): cardinal;
var r: record case boolean of false: (i: integer); true: (c: cardinal) end;
begin r.i := i; i2c := r.c end;

function c2i(c: cardinal): integer;
var r: record case boolean of false: (i: integer); true: (c: cardinal) end;
begin r.c := c; c2i := r.i end;

{ find not of pattern }
function patnot(i: integer): integer;
begin patnot := c2i(i2c(-1)-i2c(i)) end;

{ find pattern plus one, with wrap }
function patinc(i: integer): integer;
begin if i = -1 then patinc := 0 else patinc := c2i(i2c(i)+1) end;

{ Multiply the double cardinal hi:lo by r, and add d to it, where r and d
  are small (the radix and a digit). Sets o if that overflows. }
procedure lngmad(var hi, lo: cardinal; r, d: cardinal; var o: boolean);
const h = 4294967296; { half of a cardinal }
var p0, p1, q0, q1: cardinal;
begin
  p0 := (lo mod h)*r+d; p1 := (lo div h)*r+p0 div h;
  lo := (p1 mod h)*h+p0 mod h;
  q0 := (hi mod h)*r+p1 div h; q1 := (hi div h)*r+q0 div h;
  hi := (q1 mod h)*h+q0 mod h;
  if q1 div h <> 0 then o := true
end;

{ find if cardinal, given as pattern, is above the target maxint }
function crdbig(i: integer): boolean;
begin crdbig := (i < 0) or (i > pmmaxint) end;

{ find cardinals, given as patterns, a <= b }
function crdleq(a, b: integer): boolean;
begin
  { compared as patterns: with the upper bits the same the integers order as
    the cardinals, and otherwise the one with it set is the greater }
  if (a < 0) = (b < 0) then crdleq := a <= b else crdleq := b < 0
end;

(*--------------------------------------------------------------------*)

{ Language extension routines }

{ support I/O errors from extension library }

procedure errore(e: integer);
begin writeln; write('*** I/O error: ');
  case e of
    FileDeleteFail:                     writeln('File delete fail');
    FileNameChangeFail:                 writeln('File name change fail');
    CommandLineTooLong:                 writeln('Command line too long');
    FunctionNotImplemented:             writeln('Function not implemented');
  end;
  goto 99
end;

procedure errorv(v: integer);

begin
  errore(v)
end;

(*-------------------------------------------------------------------------*)

  { dump the display }
  procedure prtdsp;
  var i: integer;
  procedure prtlnk(p: ctp; f: integer);
  var i: integer;
  begin
    if p <> nil then begin
      for i := 1 to f do write(' ');
      writev(output, p^.name, 10); writeln;
      if p^.llink <> nil then prtlnk(p^.llink, f+3);
      if p^.rlink <> nil then prtlnk(p^.rlink, f+3)
    end
  end;
  begin
    writeln;
    writeln('Display:');
    writeln;
    for i := 0 to displimit do if display[i].fname <> nil then begin

       writeln('level ', i:1);
       writeln;
       prtlnk(display[i].fname, 0);
       writeln

    end;
    writeln;
  end;

  { this block of functions wraps source reads ******************************* }

  function incact: boolean;
  begin
    incact := incstk^.fio
  end;

  function fileeof: boolean;
  begin
    if incact then fileeof := eof(incstk^.f) else fileeof := eof(prd);
  end;

  function fileeoln: boolean;
  begin
    if incact then fileeoln := eoln(incstk^.f) 
    else fileeoln := eoln(prd);
  end;

  procedure wrtsrclin;
  begin
    if not incstk^.lo then begin
      if lstfull then begin { full listing redirected to the error/list file }
        if dolineinfo then begin
          write(errf, incstk^.linecount:6,'  ':2);
          if dp then write(errf, lc:7) else write(errf, ic:7);
          write(errf, ' ')
        end;
        writeln(errf, incstk^.sb:incstk^.sl)
      end else begin
        if dolineinfo then begin
          write(incstk^.linecount:6,'  ':2);
          if dp then write(lc:7) else write(ic:7);
          write(' ')
        end;
        writeln(incstk^.sb:incstk^.sl)
      end;
      incstk^.lo := true
    end
  end;

  procedure readline;
  var ovf: boolean;
      i: lininx;
  begin
    ovf := false;
    incstk^.sl := 0; incstk^.si := 1; for i := 1 to maxlin do incstk^.sb[i] := ' ';
    if not fileeof then begin
      while not fileeoln do begin
        if incact then read(incstk^.f, incstk^.sb[incstk^.si])
        else read(prd, incstk^.sb[incstk^.si]); 
        if incstk^.sl = maxlin-1 then begin
          if not ovf then 
            begin writeln; writeln('*** Input line too long, truncated') end;
          ovf := true
        end else begin incstk^.sl := incstk^.sl+1; incstk^.si := incstk^.si+1 end
      end;
      if incact then readln(incstk^.f)
      else readln(prd); 
      incstk^.linecount := incstk^.linecount+1; incstk^.lo := false;
      if list then wrtsrclin
    end;
    incstk^.si := 1; incstk^.lo := false;
    if prcode then
      if incstk^.sl = 0 then writeln(prr, '!') 
      else writeln(prr, '! ', incstk^.sb:incstk^.sl)
  end;

  function eofinp: boolean;
  begin
    if incstk^.sl <> 0 then eofinp := false else eofinp := fileeof
  end;

  function eol: boolean;
  begin
    if eofinp then eol := true
    else if incstk^.si > incstk^.sl then eol := true
    else eol := false
  end;

  function ch: char;
  begin
    if not eol then ch := incstk^.sb[incstk^.si] else ch := ' '
  end;

  function bufnxt: char;
  begin
    if not eol then bufnxt := incstk^.sb[incstk^.si+1] else bufnxt := ' '
  end;

  procedure readinp;
  begin
    if incstk^.si > incstk^.sl+1 then readline
    else incstk^.si := incstk^.si+1
  end;

  { ************************************************************************** }

  procedure errmsg(var f: text; ferrnr: integer);
  begin case ferrnr of
    1:   write(f, 'Error in simple type');
    2:   write(f, 'Identifier expected');
    3:   write(f, '''program'' expected');
    4:   write(f, ''')'' expected');
    5:   write(f, ''':'' expected');
    6:   write(f, 'Illegal symbol');
    7:   write(f, 'Error in parameter list');
    8:   write(f, '''of'' expected');
    9:   write(f, '''('' expected');
    10:  write(f, 'Error in type');
    11:  write(f, '''['' expected');
    12:  write(f, ''']'' expected');
    13:  write(f, '''end'' expected');
    14:  write(f, ''';'' expected');
    15:  write(f, 'Integer expected');
    16:  write(f, '''='' expected');
    17:  write(f, '''begin'' expected');
    18:  write(f, 'Error in declaration part');
    19:  write(f, 'Error in field-list');
    20:  write(f, ''','' expected');
    21:  write(f, '''.'' expected');
    22:  write(f, 'Integer or identifier expected');
    23:  write(f, '''except'' expected');
    24:  write(f, '''on'' or ''except'' expected');
    25:  write(f, 'Illegal source character');
    26:  write(f, 'String constant too long');
    27:  write(f, ''','' or '')'' expected');
    28:  write(f, '''array'' expected');
    29:  write(f, ''','' or ''end'' expected');
    30:  write(f, '''..'' expected');

    50:  write(f, 'Error in constant');
    51:  write(f, ''':='' expected');
    52:  write(f, '''then'' expected');
    53:  write(f, '''until'' expected');
    54:  write(f, '''do'' expected');
    55:  write(f, '''to''/''downto'' expected');
    56:  write(f, '''if'' expected');
    57:  write(f, '''file'' expected');
    58:  write(f, 'Error in factor');
    59:  write(f, 'Error in variable');

    101: write(f, 'Identifier declared twice');
    102: write(f, 'Low bound exceeds highbound');
    103: write(f, 'Identifier is not of appropriate class');
    104: write(f, 'Identifier not declared');
    105: write(f, 'Sign not allowed');
    106: write(f, 'Number expected');
    107: write(f, 'Incompatible subrange types');
    109: write(f, 'Type must not be real');
    110: write(f, 'Tagfield type must be scalar or subrange');
    111: write(f, 'Incompatible with tagfield type');
    112: write(f, 'Index type must not be real');
    113: write(f, 'Index type must be scalar or subrange');
    114: write(f, 'Base type must not be real');
    115: write(f, 'Base type must be scalar or subrange');
    116: write(f, 'Error in type of standard procedure parameter');
    117: write(f, 'Unsatisfied forward reference');
    118: write(f, 'Forward reference type identifier in variable declaration');
    119: write(f, 'Forward declared; repetition of parameter list not allowed');
    120: write(f, 'Function result type must be scalar, subrange or pointer');
    121: write(f, 'File value parameter, or parameter containing file, not allowed');
    122: write(f, 'Forward declared function; repetition of result type not allowed');
    123: write(f, 'Missing result type in function declaration');
    124: write(f, 'F-format for real only');
    125: write(f, 'Error in type of standard function parameter');
    126: write(f, 'Number of parameters does not agree with declaration');
    127: write(f, 'Illegal parameter substitution');
    128: write(f, 'Result type of parameter function does not agree with declaration');
    129: write(f, 'Type conflict of operands');
    130: write(f, 'Expression is not of set type');
    131: write(f, 'Tests on equality allowed only');
    132: write(f, 'Strict inclusion not allowed');
    133: write(f, 'File comparison not allowed');
    134: write(f, 'Illegal type of operand(s)');
    135: write(f, 'Type of operand must be Boolean');
    136: write(f, 'Set element type must be scalar or subrange');
    137: write(f, 'Set element types not compatible');
    138: write(f, 'Type of variable is not array');
    139: write(f, 'Index type is not compatible with declaration');
    140: write(f, 'Type of variable is not record');
    141: write(f, 'Type of variable must be file or pointer');
    142: write(f, 'Illegal parameter substitution');
    143: write(f, 'Illegal type of loop control variable');
    144: write(f, 'Illegal type of expression');
    145: write(f, 'Type conflict');
    146: write(f, 'Assignment of files not allowed');
    147: write(f, 'Label type incompatible with selecting expression');
    148: write(f, 'Subrange bounds must be scalar');
    149: write(f, 'Index type must not be integer');
    150: write(f, 'Assignment to standard function is not allowed');
    151: write(f, 'Assignment to formal function is not allowed');
    152: write(f, 'No such field in this record');
    153: write(f, 'Type error in read');
    154: write(f, 'Actual parameter must be a variable');
    155: write(f, 'Control variable must not be declared on intermediate');
    156: write(f, 'Multidefined case label');
    157: write(f, 'Too many cases in case statement');
    158: write(f, 'Missing corresponding variant declaration');
    159: write(f, 'Real or string tagfields not allowed');
    160: ;
    161: write(f, 'Again forward declared');
    162: write(f, 'Parameter size must be constant');
    163: write(f, 'Missing variant in declaration');
    164: write(f, 'Substitution of standard proc/func not allowed');
    165: write(f, 'Multidefined label');
    166: write(f, 'Multideclared label');
    167: write(f, 'Undeclared label');
    168: write(f, 'Undefined label');
    169: write(f, 'Error in base set');
    170: write(f, 'Value parameter expected');
    171: write(f, 'Standard file was redeclared');
    172: write(f, 'Undeclared external file');
    173: write(f, 'Fortran procedure or function expected');
    174: write(f, 'Pascal procedure or function expected');
    175: write(f, 'Missing file "input" in program heading');
    176: write(f, 'Missing file "output" in program heading');
    177: write(f, 'Assiqnment to function identifier not allowed here');
    178: write(f, 'Multidefined record variant');
    179: write(f, 'X-opt of actual proc/funcdoes not match formal declaration');
    180: write(f, 'Control variable must not be formal');
    181: write(f, 'Constant part of address out of ranqe');
    182: write(f, 'identifier too long');
    183: write(f, 'For index variable must be local to this block');
    184: write(f, 'Interprocedure goto does not reference outter block of destination');
    185: write(f, 'Goto references deeper nested statement');
    186: begin write(f, 'Label referenced by goto at lesser statement level or ');
               write(f, 'differently nested statement') end;
    187: write(f, 'Goto references label in different nested statement');
    188: write(f, 'Label referenced by goto in different nested statement');
    189: write(f, 'Parameter lists of formal and actual parameters not congruous');
    190: write(f, 'File component may not contain other files');
    191: write(f, 'Cannot assign from file or component containing files');
    192: write(f, 'Assignment to function that is not active');
    193: write(f, 'Function does not assign to result');
    194: write(f, 'Exponent too large');
    195: write(f, 'For loop index is threatened');
    197: write(f, 'Var parameter cannot be packed');
    198: write(f, 'Var parameter cannot be a tagfield');
    199: write(f, 'Var parameter must be same type');
    200: write(f, 'Tagfield constants must cover entire tagfield type');
    201: write(f, 'Error in real constant: digit expected');
    202: write(f, 'String constant must not exceed source line');
    203: write(f, 'Integer constant exceeds range');
    204: write(f, '8 or 9 in octal number');
    205: write(f, 'Zero string not allowed');
    206: write(f, 'Integer part of real constant exceeds ranqe');
    207: write(f, 'Digit beyond radix');
    208: write(f, 'Type must be string');
    209: write(f, '''procedure'' or ''function'' expected');
    210: write(f, 'No function active to set result');
    211: write(f, 'Anonymous function result must be at function end');
    212: write(f, 'Function result assigned before result given');
    213: write(f, 'Cannot take boolean integer operation on negative');
    214: write(f, 'Must apply $, & or % posfix modifier to integer');
    215: write(f, 'Must apply * (padded string field) to string');
    216: write(f, 'Original and forwarded procedure/function parameters not congruous');
    217: write(f, 'Missing file ''prd'' in program heading');
    218: write(f, 'Missing file ''prr'' in program heading');
    219: write(f, 'Missing file ''error'' in program heading');
    220: write(f, 'Missing file ''list'' in program heading');
    221: write(f, 'Missing file ''command'' in program heading');
    222: write(f, 'Value out of character range');
    223: write(f, 'Type converter/restrictor must be scalar or subrange');
    224: write(f, 'Type to be converted must be scalar or subrange');
    225: write(f, 'In constant range first value must be less than or equal to second');
    226: write(f, 'Type of variable is not exception');
    227: write(f, 'Type too complex to track');
    228: write(f, 'Cannot apply ''virtual'' attribute to nested procedure or function');
    229: write(f, 'Cannot apply ''override'' attribute to nested procedure or function');
    230: write(f, 'Cannot override virtual from same module, must be external');
    231: write(f, 'No virtual found to override');
    232: write(f, 'Cannot overload virtual procedure or function');
    233: write(f, 'Inherited not applied to user procedure/function call');
    234: write(f, 'Inherited applied to non-virtual procedure/function');
    235: write(f, 'Override not defined for inherited call');
    236: write(f, 'Type error in write');
    237: write(f, 'Array size too large');
    238: write(f, 'Invalid array length, must be >= 1');
    239: write(f, 'Variant case exceeds allowable range');
    240: write(f, 'Header parameter already included');
    241: write(f, 'Invalid tolken separator');
    242: write(f, 'Identifier referenced before defining point');
    243: write(f, 'Initializer expression must be integer');
    244: write(f, 'Type incorrect for fixed');
    245: write(f, 'Initializer incompatible with fixed element');
    246: write(f, 'Initializer out of range of fixed element type');
    247: write(f, 'Incorrect number of initializers for type');
    248: write(f, 'Fixed cannot contain variant record');
    249: write(f, 'New overload ambiguous with previous');
    250: write(f, 'Too many nested scopes of identifiers');
    251: write(f, 'Too many nested procedures and/or functions');
    252: write(f, 'Too many forward references of procedure entries');
    253: write(f, 'Procedure too long');
    254: write(f, 'Too many long constants in this procedure');
    255: write(f, 'Too many errors on this source line');
    256: write(f, 'Too many external references');
    257: write(f, 'Too many externals');
    258: write(f, 'Too many local files');
    259: write(f, 'Expression too complicated');
    260: write(f, 'Too many exit labels');
    261: write(f, 'Label beyond valid integral value (>9999)');
    262: write(f, 'Function/procedure cannot be applied to text files');
    263: write(f, 'No function to open/close external files');
    264: write(f, 'External file not found');
    265: write(f, 'Filename too long');
    266: write(f, '''private'' has no meaning here');
    267: write(f, 'Too many nested module joins');
    268: write(f, 'Qualified identifier not found');
    269: write(f, 'Number of initializers for parameterised declaration do not ',
               'match');
    270: write(f, 'Container array type specified without initializer(s)');
    271: write(f, 'Number of initializers does not match container array levels');
    272: write(f, 'Cannot declare container array in fixed context');
    273: write(f, 'Must be an array');
    274: write(f, 'Function result type must be scalar, subrange, pointer, set, ',
               'array or record');
    275: write(f, 'Number of parameters does not agree with declaration of any ',
               'overload');
    276: write(f, 'Different overload parameters converge with different modes');
    277: write(f, 'No overload found to match parameter');
    278: write(f, 'Must be variable reference');
    279: write(f, '''procedure'', ''function'' or ''operator'' expected');
    280: write(f, 'Attribute has no meaning used on operator overload');
    281: write(f, 'Expression/assignment operator expected');
    282: write(f, 'Overload operator is ambiguous with system operator');
    283: write(f, 'New operator overload ambiguous with previous');
    284: write(f, 'Different operator overload parameters converge with ',
               'different modes');
    285: write(f, 'Parameter type not allowed in operator overload parameter ');
    286: write(f, 'Parameter mode not allowed in operator overload parameter ');
    287: write(f, 'Variable reference is not addressable');
    288: write(f, 'Left side of assignment overload operator must be out mode');
    289: write(f, 'Var parameter must be compatible with parameter');
    290: write(f, 'Cannot threaten view parameter');
    291: write(f, 'Set element out of implementation range');
    292: write(f, 'Function expected in this context');
    293: write(f, 'Procedure expected in this context');
    294: write(f, 'Cannot overload an external declaration');
    295: write(f, 'procedure or function external property does not match');
    296: write(f, 'Cannot apply field to constant string on read');
    297: write(f, 'No procedure or function found to overload');
    298: write(f, 'No matching forwarded overload');
    299: write(f, 'External/mexternal call has no module');

    300: write(f, 'Division by zero');
    301: write(f, 'No case provided for this value');
    302: write(f, 'Index expression out of bounds');
    303: write(f, 'Value to be assigned is out of bounds');
    304: write(f, 'Element expression out of range');
    305: write(f, 'Cannot use non-decimal with real format');
    306: write(f, 'Integer overflow');
    307: write(f, 'Attribute has no meaning used on property');
    308: write(f, 'Property does not have a parameter list');

    396: write(f, 'Identifier is the wrong kind for this context');
    397: write(f, 'Feature not valid in ISO 7185 Pascal');
    398: write(f, 'Implementation restriction');
    { as of the implementation of full ISO 7185, this error is no longer used }
    399: write(f, 'Feature not implemented');

    { * marks spared compiler errors }
    400,401,402,403,404,406,407, 500,501,502,503,
    504,505,506,507,508,509,510,511,512,513,514,515,
    516,517,518,{*}519: write(f, 'Compiler internal error');
    end
  end;

  procedure endofline;
    var lastpos,freepos,currpos,currnmr,f,j,k: integer; df: boolean;
  begin
    if errinx > 0 then   (*output error messages*)
      begin
        if not list then wrtsrclin;
        if errfval and not lstfull then begin { write source line to error file }
          if dolineinfo then begin
            write(errf, incstk^.linecount:6,'  ':2);
            if dp then write(errf, lc:7) else write(errf, ic:7);
            write(errf, ' ')
          end;
          writeln(errf, incstk^.sb:incstk^.sl)
        end;
        if errfval then write(errf, incstk^.linecount:6,' ****  ':9)
        else write(incstk^.linecount:6,' ****  ':9);
        lastpos := -1; freepos := 1;
        for k := 1 to errinx do
          begin
            with errlist[k] do
              begin currpos := pos; currnmr := nmr end;
            if currpos = lastpos then begin
              if errfval then write(errf, ',')
              else write(',')
            end else
              begin
                while freepos < currpos do
                  begin
                  if errfval then write(errf, ' ')
                  else write(' ');
                  freepos := freepos + 1 end;
                if errfval then write(errf, '^')
                else write('^');
                lastpos := currpos
              end;
            if currnmr < 10 then f := 1
            else if currnmr < 100 then f := 2
              else f := 3;
            if errfval then write(errf, currnmr:f)
            else write(currnmr:f);
            freepos := freepos + f + 1
          end;
        if errfval then writeln(errf)
        else writeln;
        if experr then begin
          for k := 1 to errinx do
            begin df := false;
              for j := 1 to k-1 do
                if errlist[j].nmr = errlist[k].nmr then df := true;
              if not df then begin
                if errfval then begin
                  write(errf, incstk^.linecount:6,' ****  ':9);
                  write(errf, errlist[k].nmr:3, ' ');
                  errmsg(errf, errlist[k].nmr); writeln(errf)
                end else begin
                  write(incstk^.linecount:6,' ****  ':9);
                  write(errlist[k].nmr:3, ' ');
                  errmsg(output, errlist[k].nmr); writeln
                end
              end
            end
        end;
        errinx := 0;
      end;
    chcnt := 0
  end  (*endofline*) ;

  { output lines passed to intermediate }
  procedure outline;
  begin
    while incstk^.lineout < incstk^.linecount do begin
      incstk^.lineout := incstk^.lineout+1;
      { output line marker in intermediate file }
      if not eofinp and prcode then begin
        writeln(prr, ':', incstk^.lineout:1);
      end
    end
  end;

  procedure markline;
  begin
    outline;
    if prcode then writeln(prr, ':', incstk^.linecount:1)
  end;

  { check in private section }
  function inpriv: boolean;
  begin inpriv := false;
    if incact then inpriv := incstk^.priv
  end;

  procedure error(ferrnr: integer);
  var ep: errptr;
  begin
    if not incact then begin { supress errors in includes }

      { This diagnostic is here because error buffers error numbers til the end
        of line, and sometimes you need to know exactly where they occurred. }
      {
      writeln; writeln('error: ', ferrnr:1);
      }

      errtbl[ferrnr] := errtbl[ferrnr]+1; { track this error }
      { track error lines }
      new(ep); ep^.errlin := incstk^.linecount; ep^.next := errltb[ferrnr];
      errltb[ferrnr] := ep;
      if errinx >= 9 then
        begin errlist[10].nmr := 255; errinx := 10 end
      else
        begin errinx := errinx + 1;
          errlist[errinx].nmr := ferrnr
        end;
      errlist[errinx].pos := chcnt;
      toterr := toterr+1
    end
  end (*error*) ;

  { chkstd: called whenever a non-ISO7185 construct is being processed }
  procedure chkstd;
  begin
    if iso7185 then error(397)
  end;

  procedure prtsym(sy: symbol);
  begin
    case sy of
      ident: write('ident'); intconst: write('intconst');
      realconst: write('realconst'); stringconst: write('string const');
      notsy: write('not'); mulop: write('*'); addop: write('+');
      relop: write('<'); lparent: write('('); rparent: write(')');
      lbrack: write('['); rbrack: write(']'); comma: write(',');
      semicolon: write(';'); period: write('.'); arrow: write('^');
      colon: write(':'); becomes: write(':='); range: write('..');
      labelsy: write('label'); constsy: write('const'); typesy: write('type');
      varsy: write('var'); funcsy: write('function'); progsy: write('program');
      procsy: write('procedure'); setsy: write('set');
      packedsy: write('packed'); arraysy: write('array');
      recordsy: write('record'); filesy: write('file');
      beginsy: write('begin'); ifsy: write('if'); casesy: write('case');
      repeatsy: write('repeat'); whilesy: write('while');
      forsy: write('for'); withsy: write('with'); gotosy: write('goto');
      endsy: write('end'); elsesy: write('else'); untilsy: write('until');
      ofsy: write('of'); dosy: write('do'); tosy: write('to');
      downtosy: write('downto'); thensy: write('then');
      forwardsy: write('forward'); modulesy: write('module');
      usessy: write('uses'); privatesy:write('private');
      externalsy: write('external'); cexternalsy: write('cexternal');
      mexternalsy: write('mexternal'); viewsy: write('view');
      fixedsy: write('fixed'); processsy: write('process');
      monitorsy: write('monitor'); sharesy: write('share');
      classsy: write('class'); issy: write('is');
      overloadsy: write('overload'); overridesy: write('override');
      referencesy: write('reference'); joinssy: write('joins');
      staticsy: write('static'); inheritedsy: write('inherited');
      selfsy: write('self'); virtualsy: write('virtual');
      trysy: write('try'); exceptsy: write('except');
      extendssy: write('extends'); onsy: write('on');
      resultsy: write('result'); operatorsy: write('operator');
      outsy: write('out'); propertysy: write('property');
      channelsy: write('channel'); streamsy: write('stream');
      othersy: write('<other>'); hexsy: write('$'); octsy: write('&');
      binsy: write('%'); numsy: write('#');
    end
  end;

  procedure insymbol;
    (*read next basic symbol of source program and return its
    description in the global variables sy, op, id, val and lgth*)
    label 1, 2;
    var i,k,v,r: integer;
        vc, vh, dc, rc: cardinal; vo: boolean;
        string: csstr;
        lvp: csp; test, ferr: boolean;
        iscmte: boolean;
        ev: integer;
        rv: real;
        sgn: integer;
        strend: boolean;

    procedure nextch;
    begin if eol then endofline;
      if not eofinp then
       begin readinp;
        chcnt := chcnt + 1
       end
      else
        begin writeln('   *** eof ','encountered');
          test := false
        end
    end;

    procedure options;
    var
      ch1 : char; dummy: boolean;
      optst: optstr; oni: optinx; oi: 1..maxopt;
      procedure switch(var opt: boolean);
      var oni: optinx;
      begin
        if (ch='+') or (ch='-') then begin
          opt := ch = '+';
          option[oi] := opt;
          if prcode then begin
            write(prr, 'o', ' ':7);
            for oni :=  1 to optlen do 
              if optsl[oi, oni] <> ' ' then write(prr, optsl[oi, oni]);
            writeln(prr, ch)
          end;
          nextch;
        end else begin { just default to on }
          opt := true;
          option[oi] := true;
          if prcode then begin
            write(prr, 'o', ' ':7);
            for oni :=  1 to optlen do 
              if optsl[oi, oni] <> ' ' then write(prr, optsl[oi, oni]);
            writeln(prr, '+')
          end
        end
      end; { switch() }
    begin { options() }
      nextch;
      repeat
        oni := 1; optst := '          ';
        while ch in ['a'..'z', 'A'..'Z', '0'..'9', '_'] do begin
          ch1 := lcase(ch);
          if optst[oni] = ' ' then optst[oni] := ch1;
          if oni < optlen then oni := oni+1;
          nextch
        end;
        oi := 1;
        while (oi < maxopt) and (optst <> opts[oi]) and (optst <> optsl[oi]) do
          oi := oi+1;
        if (optst = opts[oi]) or (optst = optsl[oi]) then case oi of
          1:  switch(dummy);
          2:  switch(doprtlab);
          3:  if prrval then switch(prcode);
          4:  switch(debug);
          5:  switch(dummy);
          6:  switch(dummy);
          7:  switch(dummy);
          8:  switch(dummy);
          9:  switch(chkvbk);
          10: switch(experr);
          11: switch(dummy);
          12: if not incact then begin 
                switch(list); if not list then writeln(output)
              end;
          13: switch(dummy);
          14: switch(dummy);
          15: switch(dummy);
          16: switch(dummy);
          17: switch(dummy);
          18: switch(chkref);
          19: switch(iso7185);
          20: switch(prtables);
          21: switch(chkudtc);
          22: switch(chkvar);
          23: switch(dummy);
          24: switch(dodmplex);
          25: switch(dodmpdsp);
          26: switch(dummy);
          27: switch(dummy);
          28: switch(dummy);
          29: switch(amd64_sysv);
          30: switch(amdpar);
          31: switch(windows);
          32: switch(arm64_sysv);
          33: switch(dummy);
        end else begin
          { skip all likely option chars }
          while ch in ['a'..'z','A'..'Z','+','-','0'..'9','_'] do
            nextch;
        end;
        ch1 := ch; if ch1 = ',' then nextch
      until ch1 <> ','
    end (*options*) ;

    function pwrten(e: integer): real;
    var t: real; { accumulator }
        p: real; { current power }
    begin
      p := 1.0e+1; { set 1st power }
      t := 1.0; { initalize result }
      repeat
         if odd(e) then t := t*p; { if bit set, add this power }
         e := e div 2; { index next bit }
         p := sqr(p) { find next power }
      until e = 0;
      pwrten := t
    end;

    procedure plcchr(c: char);
    begin
      if not eol then begin
        lgth := lgth+1;
        if lgth <= strglgth then string[lgth] := c
      end
    end;

    procedure escchr;
    type escstr = packed array [1..5] of char; { escape string }
    var c: char; l: 0..4; i: 1..5;

    function match(es: escstr): boolean;
    var i: 1..5;
    begin
      i := 1;
      { move to first mismatch or end }
      while (es[i] = incstk^.sb[incstk^.si+i-1]) and (es[i] <> ' ') and 
            (i <= 4) do i := i+1;
      match := es[i] = ' '
    end;

    begin
      c := ' '; { set none found }
      if match('xoff ') then begin c := chr(19); l := 4 end
      else if match('dle  ') then begin c := chr(16); l := 3 end
      else if match('dc1  ') then begin c := chr(17); l := 3 end
      else if match('xon  ') then begin c := chr(17); l := 3 end
      else if match('dc2  ') then begin c := chr(18); l := 3 end
      else if match('dc3  ') then begin c := chr(19); l := 3 end
      else if match('dc4  ') then begin c := chr(20); l := 3 end
      else if match('nak  ') then begin c := chr(21); l := 3 end
      else if match('syn  ') then begin c := chr(22); l := 3 end
      else if match('etb  ') then begin c := chr(23); l := 3 end
      else if match('can  ') then begin c := chr(24); l := 3 end
      else if match('nul  ') then begin c := chr(0); l := 3 end
      else if match('soh  ') then begin c := chr(1); l := 3 end
      else if match('stx  ') then begin c := chr(2); l := 3 end
      else if match('etx  ') then begin c := chr(3); l := 3 end
      else if match('eot  ') then begin c := chr(4); l := 3 end
      else if match('enq  ') then begin c := chr(5); l := 3 end
      else if match('ack  ') then begin c := chr(6); l := 3 end
      else if match('bel  ') then begin c := chr(7); l := 3 end
      else if match('sub  ') then begin c := chr(26); l := 3 end
      else if match('esc  ') then begin c := chr(27); l := 3 end
      else if match('del  ') then begin c := chr(127); l := 3 end
      else if match('bs   ') then begin c := chr(8); l := 2 end
      else if match('ht   ') then begin c := chr(9); l := 2 end
      else if match('lf   ') then begin c := chr(10); l := 2 end
      else if match('vt   ') then begin c := chr(11); l := 2 end
      else if match('ff   ') then begin c := chr(12); l := 2 end
      else if match('cr   ') then begin c := chr(13); l := 2 end
      else if match('so   ') then begin c := chr(14); l := 2 end
      else if match('si   ') then begin c := chr(15); l := 2 end
      else if match('em   ') then begin c := chr(25); l := 2 end
      else if match('fs   ') then begin c := chr(28); l := 2 end
      else if match('gs   ') then begin c := chr(29); l := 2 end
      else if match('rs   ') then begin c := chr(30); l := 2 end
      else if match('us   ') then begin c := chr(31); l := 2 end;
      if c <> ' ' then begin { found escape }
        plcchr(c);
        for i := 1 to l do nextch { skip escape sequence }
      end else { place common forced }
        begin plcchr(ch); nextch end
    end;

  begin (*insymbol*)
    { copy current to last scanner block }
    lsy := sy; lop := op; lval := val; llgth := lgth; lid := id; lkk := kk;
    if nvalid then begin { there is a lookahead }
      { copy next to current }
      sy := nsy; op := nop; val := nval; lgth := nlgth; id := nid; kk := nkk;
      nvalid := false; { set no next now }
      goto 2 { skip getting next tolken }
    end;
    outline;
  1:
    { Skip both spaces and controls. This allows arbitrary formatting characters
      in the source. }
    repeat while (ch <= ' ') and not eol do nextch;
      test := eol;
      if test then nextch
    until not test;
    if chartp[ch] = illegal then
      begin sy := othersy; op := noop;
        error(25); nextch
      end
    else
    case chartp[ch] of
      letter:
        begin k := 0; ferr := true; for i := 1 to maxids do id[i] := ' ';
          repeat
            if k < maxids then
             begin k := k + 1; id[k] := ch end
            else if ferr then begin error(182); ferr := false end;
            nextch
          until not (chartp[ch] in [letter, number]);
          if k >= kk then kk := k
          else
            repeat id[kk] := ' '; kk := kk - 1
            until kk = k;
          sy := ident; op := noop;
          if k <= reslen then
            for i := 1 to maxres do
              if strequri(rw[i], id) then
                begin sy := rsy[i]; op := rop[i];
                  { if in ISO 7185 mode and keyword is extended, then revert it
                    to label. Note that forward and external get demoted to
                    "word symbols" in ISO 7185 }
                  if iso7185 and ((sy >= forwardsy) or (op > noop)) then
                    begin sy := ident; op := noop end
                end;
      end;
      chhex, choct, chbin, number:
        begin op := noop; i := 0; r := 10;
          if chartp[ch] = chhex then begin chkstd; r := 16; nextch end
          else if chartp[ch] = choct then begin chkstd; r := 8; nextch end
          else if chartp[ch] = chbin then begin chkstd; r := 2; nextch end;
          if (r = 10) or (chartp[ch] = number) or (chartp[ch] = letter) then
          begin
            { the number is gathered as a cardinal, since it can be up to
              the cardinal maximum of the target }
            vc := 0; vh := 0; rc := r; vo := false;
            repeat
              if ch <> '_' then begin
                dc := ordint[ch];
                lngmad(vh, vc, rc, dc, vo)
              end;
              nextch
            until (chartp[ch] <> number) and ((ch <> '_') or iso7185) and
                  ((chartp[ch] <> letter) or (r < 16) or iso7185);
            if vo then begin error(203); vc := 0; vh := 0 end;
            { where the target word is shorter than this compiler's, the
              number is held to the cardinals of the target }
            if (pmmaxint < maxint) and
               ((vh <> 0) or (vc > i2c(crdmax))) then
              begin error(203); vc := 0; vh := 0 end;
            v := c2i(vc);
            { separator must be non-alpha numeric or 'e' with decimal radix }
            if ((chartp[ch] = letter) and not ((lcase(ch) = 'e') and (r = 10))) or
               (chartp[ch] = number) then error(241);
            val.intval := true;
            val.ival := v;
            sy := intconst;
            if vh <> 0 then begin
              { above the cardinals, so is a long, which is kept as the two
                words of it }
              new(lvp,lint); pshcst(lvp); lvp^.cclass := lint;
              lvp^.llo := v; lvp^.lhi := c2i(vh);
              val.intval := false; val.valp := lvp
            end;
            if ((ch = '.') and (bufnxt <> '.') and (bufnxt <> ')')) or
               (lcase(ch) = 'e') then
              begin
                { its a real, reject non-decimal radixes }
                if r <> 10 then error(305);
                rv := vc; ev := 0;
                if vh <> 0 then rv := rv+vh*1.8446744073709551616e19;
                if ch = '.' then begin
                  nextch;
                  if chartp[ch] <> number then error(201);
                  repeat
                    rv := rv*10+ordint[ch]; nextch; ev := ev-1
                  until chartp[ch] <> number;
                end;
                if lcase(ch) = 'e' then
                  begin nextch; sgn := +1;
                    if (ch = '+') or (ch ='-') then begin
                      if ch = '-' then sgn := -1;
                      nextch
                    end;
                    if chartp[ch] <> number then error(201)
                    else begin ferr := true; i := 0;
                      repeat
                        if ferr then begin
                          if i <= mxint10 then i := i*10+ordint[ch]
                          else begin error(194); ferr := false end;
                        end;
                        nextch
                      until chartp[ch] <> number;
                      if i > maxexp then begin
                         i := 0;
                         if ferr then error(194)
                      end;
                      ev := ev+i*sgn
                    end
                  end;
                if ev < 0 then rv := rv/pwrten(ev) else rv := rv*pwrten(ev);
                new(lvp,reel); pshcst(lvp); sy:= realconst;
                lvp^.cclass := reel;
                with lvp^ do lvp^.rval := rv;
                val.intval := false;
                val.valp := lvp
              end
          end else { convert radix to symbol }
            if r = 16 then sy := hexsy
            else if r = 8 then sy := octsy
            else sy := binsy
        end;
      chstrquo:
        begin nextch; lgth := 0; sy := stringconst; op := noop; strend := false;
          for i := 1 to strglgth do string[i] := ' ';
          repeat 
            { force character if '\' and not ISO 7185 mode }
            if (ch = chr(92)) and not iso7185 then begin
              nextch; { skip '\' }
              if ch in ['$','&','%','0'..'9'] then begin 
                { character code }
                v := 0; k := 1;
                { parse in radix and only correct number of digits to keep from
                  eating follow on characters }
                if ch = '$' then begin nextch;
                  if not (ch in ['0'..'9','a'..'f','A'..'F']) then error(207);
                  while (ch in ['0'..'9', 'a'..'f', 'A'..'F']) and
                        (k <= 2) do begin
                    v := v*16+ordint[ch]; nextch; k := k+1
                  end
                end else if ch = '&' then begin nextch;
                  if not (ch in ['0'..'7']) then error(207);
                  while (ch in ['0'..'7']) and (k <= 3) do begin
                    v := v*8+ordint[ch]; nextch; k := k+1
                  end
                end else if ch = '%' then begin nextch;
                  if not (ch in ['0'..'1']) then error(207);
                  while (ch in ['0'..'1']) and (k <= 8) do begin
                    v := v*2+ordint[ch]; nextch; k := k+1
                  end
                end else begin
                  while (ch in ['0'..'9']) and (k <= 3) do begin
                    v := v*10+ordint[ch]; nextch; k := k+1
                  end
                end;
                if v > ordmaxchar then error(222);
                plcchr(chr(v));
              end else escchr { process force sequence }
            end else if ch = '''' then
              begin nextch; 
                if ch = '''' then 
                  begin plcchr(ch); nextch end else strend := true
              end
            else begin plcchr(ch); nextch end { place regular char }
          until eol or strend;
          if eol and not strend then error(202);
          if lgth = 1 then begin
            { this is an artifact of the original code. If the string is a
              single character, we store it as an integer even though the
              symbol stays a string }
            val.intval := true; val.ival := ord(string[1])
          end else begin
            if (lgth = 0) and iso7185 then error(205);
            new(lvp,strg); pshcst(lvp);
            lvp^.cclass:=strg;
            if lgth > strglgth then
              begin error(26); lgth := strglgth end;
            with lvp^ do
              begin slgth := lgth; strassvc(sval, string, strglgth) end;
            val.intval := false;
            val.valp := lvp
          end
        end;
      chcolon:
        begin op := noop; nextch;
          if ch = '=' then
            begin sy := becomes; nextch end
          else sy := colon
        end;
      chperiod:
        begin op := noop; nextch;
          if ch = '.' then begin sy := range; nextch end
          else if ch = ')' then begin sy := rbrack; nextch end
          else sy := period
        end;
      chlt:
        begin nextch; sy := relop;
          if ch = '=' then
            begin op := leop; nextch end
          else
            if ch = '>' then
              begin op := neop; nextch end
            else op := ltop
        end;
      chgt:
        begin nextch; sy := relop;
          if ch = '=' then
            begin op := geop; nextch end
          else op := gtop
        end;
      chlparen:
       begin nextch;
         if ch = '*' then
           begin nextch;
             if (ch = '$') and not incact then options;
             repeat
               while (ch <> '}') and (ch <> '*') and not eofinp do nextch;
               iscmte := ch = '}'; nextch
             until iscmte or (ch = ')') or eofinp;
             if not iscmte then nextch; goto 1
           end
         else if ch = '.' then begin sy := lbrack; nextch end
         else sy := lparent;
         op := noop
       end;
      chlcmt:
       begin nextch;
         if ch = '$' then options;
         repeat
            while (ch <> '}') and (ch <> '*') and not eofinp do nextch;
            iscmte := ch = '}'; nextch
         until iscmte or (ch = ')') or eofinp;
         if not iscmte then nextch; goto 1
       end;
      chrem:
       begin chkstd;
         repeat nextch until eol; { '!' skip next line }
         goto 1
       end;
      special:
        begin sy := ssy[ch]; op := sop[ch];
          nextch;
          { the saturated operators /*, /+ and /- }
          if (op = rdiv) and not iso7185 then begin
            if ch = '*' then begin op := smul; nextch end
            else if ch = '+' then begin sy := addop; op := splus; nextch end
            else if ch = '-' then begin sy := addop; op := sminus; nextch end
          end
        end;
      chspace: sy := othersy
    end; (*case*)

    if dodmplex then begin {  lexical dump }

      writeln;
      write('symbol: '); prtsym(sy);
      if sy in [ident,intconst,realconst,stringconst] then
        case sy of
          ident:       write(': ', id:10);
          intconst:    write(': ', val.ival:1);
          realconst:   write(': ', val.valp^.rval: 9);
          stringconst: begin write(': ''');
            if val.intval then write(chr(val.ival))
            else writev(output, val.valp^.sval, val.valp^.slgth);
            write('''') 
          end;
        end;
      writeln

    end;
    2:;
  end (*insymbol*) ;

  procedure pushback;
  begin
    if nvalid then error(506); { multiple pushbacks }
    { put current tolken to future }
    nsy := sy; nop := op; nval := val; nlgth := lgth; nid := id; nkk := kk;
    { get current from last }
    sy := lsy; op := lop; val := lval; lgth := llgth; id := lid; kk := lkk;
    nvalid := true { set there is a next tolken }
  end;

  procedure prtclass(klass: idclass);
  begin
    case klass of
      types:  write('types');
      konst:  write('konst');
      fixedt: write('fixedt');
      vars:   write('vars');
      field:  write('field');
      proc:   write('proc');
      func:   write('func');
      alias:  write('alias');
    end
  end;

  procedure prtform(form: structform);
  begin
    case form of
      scalar:   write('scalar');
      subrange: write('subrange');
      pointer:  write('pointer');
      power:    write('power');
      longs:    write('longs');
      arrays:   write('arrays');
      arrayc:   write('arrayc');
      records:  write('records');
      files:    write('files');
      tagfld:   write('tagfld');
      variant:  write('variant');
      exceptf:  write('exceptf');
    end
  end;

  procedure prtfpat(fpat: fpattr);
  begin
    case fpat of
      fpanone: write('none');
      fpaoverload: write('overload');
      fpastatic: write('static');
      fpavirtual: write('virtual');
      fpaoverride: write('override');
    end
  end;

  function digits(i: integer): integer;
  var dc: integer;
  begin
    dc := 0;
    if i < 0 then begin dc := dc+1;
      { the most negative integer has no positive, but has its digits }
      if i+maxint < 0 then i := maxint else i := -i
    end;
    if i = 0 then dc := 1
    else while i > 0 do begin i := i div 10; dc := dc+1 end;
    digits := dc
  end;

  procedure prtlvlsym;
  var di: disprange; lc: integer;
  procedure prtsyms(fcp: ctp);
  begin
    if fcp <> nil then begin
      writevp(output, fcp^.name);
      write(': ', fcp^.snm:1, ' ');
      lc := lc+lenpv(fcp^.name)+2+digits(fcp^.snm)+1;
      if lc >= 80 then begin writeln; lc := 1 end;
      prtsyms(fcp^.llink);
      prtsyms(fcp^.rlink)
    end
  end;
  begin lc := 1;
    for di := top downto 0 do begin
      write('level: ', di:1, ' ');
      prtsyms(display[di].fname);
      writeln
    end
  end;

  procedure enterid(fcp: ctp);
    (*enter id pointed at by fcp into the name-table,
     which on each declaration level is organised as
     an unbalanced binary tree*)
    var lcp, lcp1: ctp; lleft: boolean;
  begin
    lcp := display[top].fname;
    if lcp = nil then
      display[top].fname := fcp
    else
      begin
        repeat lcp1 := lcp;
          if strequvv(lcp^.name, fcp^.name) then begin
            (*name conflict, follow right link*)
            if incact then begin
              writeln; write('*** Duplicate in uses/joins: ');
              writevp(output, fcp^.name);
              writeln
            end;
            { give appropriate error }
            if lcp^.klass = alias then error(242) else error(101);
            lcp := lcp^.rlink; lleft := false
          end else
            if strltnvv(lcp^.name, fcp^.name) then
              begin lcp := lcp^.rlink; lleft := false end
            else begin lcp := lcp^.llink; lleft := true end
        until lcp = nil;
        if lleft then lcp1^.llink := fcp else lcp1^.rlink := fcp
      end;
    fcp^.llink := nil; fcp^.rlink := nil
  end (*enterid*) ;

  procedure searchsection(fcp: ctp; var fcp1: ctp);
    (*to find record fields and forward declared procedure id's
     --> procedure proceduredeclaration
     --> procedure selector*)
     label 1;
  begin
    while fcp <> nil do
      if strequvf(fcp^.name, id) then goto 1
      else if strltnvf(fcp^.name, id) then fcp := fcp^.rlink
        else fcp := fcp^.llink;
1:  if fcp <> nil then
      if fcp^.klass = alias then fcp := fcp^.actid;
    fcp1 := fcp
  end (*searchsection*) ;

  procedure schsecidnenm(lcp: ctp; fidcls: setofids; var fcp: ctp;
                         var mm: boolean);
  var lcp1: ctp;

  function inclass(lcp: ctp): ctp;
  var fcp, lcp1: ctp;
  begin fcp := nil;
    if lcp^.klass in [proc,func] then begin
      lcp1 := lcp^.grppar;
      while lcp1 <> nil do begin
        if lcp1^.klass in fidcls then fcp := lcp1;
        lcp1 := lcp1^.grpnxt
      end;
      if fcp <> nil then fcp := lcp { in class, use top entry }
    end else if lcp^.klass in fidcls then fcp := lcp;
    inclass := fcp
  end;

  begin
    mm := false; fcp := nil;
    while lcp <> nil do begin
      if strequvf(lcp^.name, id) then begin
        lcp1 := lcp; if lcp1^.klass = alias then lcp1 := lcp1^.actid;
        lcp1 := inclass(lcp1);
        if lcp1 <> nil then begin fcp := lcp1; lcp := nil end
        else begin mm := true; lcp := lcp^.rlink end
      end else
        if strltnvf(lcp^.name, id) then lcp := lcp^.rlink
        else lcp := lcp^.llink
    end
  end (*searchidnenm*) ;

  procedure searchidnenm(fidcls: setofids; var fcp: ctp; var mm: boolean);
    label 1;
    var disxl: disprange;
  begin
    mm := false; disx := 0;
    for disxl := top downto 0 do
      begin
        schsecidnenm(display[disxl].fname, fidcls, fcp, mm);
        if fcp <> nil then begin disx := disxl; goto 1 end
      end;
    1:;
  end (*searchidnenm*) ;

  procedure searchidne(fidcls: setofids; var fcp: ctp);
    var mm: boolean;
  begin
    searchidnenm(fidcls, fcp, mm);
    if mm then error(103)
  end (*searchidne*) ;

  procedure schsecidne(lcp: ctp; fidcls: setofids; var fcp: ctp);
    var mm: boolean;
  begin
    schsecidnenm(lcp, fidcls, fcp, mm);
    if mm then error(103)
  end (*searchidne*) ;

  procedure searchid(fidcls: setofids; var fcp: ctp);
    var lcp, lcp1: ctp; pn, fpn: disprange; pdf, dum: boolean;
  begin
    pdf := false;
    searchidne(fidcls, lcp); { perform no error search }
    if lcp = nil then begin
      { search module leader in the pile }
      if ptop > 0 then for pn := ptop-1 downto 0 do
        if strequvf(pile[pn].modnam, id) then begin fpn := pn; pdf := true end;
      if pdf then begin { module name was found }
        insymbol; if sy <> period then error(21) else insymbol;
        if sy <> ident then error(2)
        else schsecidne(pile[fpn].fname,fidcls,lcp); { search qualifed name }
        if lcp = nil then begin error(268); pdf := false end { not found }
      end
    end;
    if lcp <> nil then begin { found }
      lcp^.refer := true;
      if (disx <> top) and (display[top].define) and not pdf then begin
        { downlevel, create an alias and link to bottom }
        new(lcp1, alias); ininam(lcp1); lcp1^.klass := alias;
        lcp1^.name := lcp^.name; lcp1^.actid := lcp;
        enterid(lcp1)
      end
    end else begin (*search not successful
      --> procedure simpletype*)
      { #256: if the identifier does exist but in a class not valid here, the
        real problem is that it is the wrong kind for this context, not that it
        is undeclared. Re-search ignoring the class filter for a better error. }
      searchidnenm([types,konst,fixedt,vars,field,proc,func,alias], lcp1, dum);
      if lcp1 <> nil then error(396) else error(104);
      (*to avoid returning nil, reference an entry
       for an undeclared id of appropriate class
       --> procedure enterundecl*)
      if types in fidcls then lcp := utypptr
      else
        if (vars in fidcls) or (fixedt in fidcls) then lcp := uvarptr
        else
          if field in fidcls then lcp := ufldptr
          else
            if konst in fidcls then lcp := ucstptr
            else
              if proc in fidcls then lcp := uprcptr
              else lcp := ufctptr
    end;
    fcp := lcp
  end (*searchid*) ;

  procedure getbounds(fsp: stp; var fmin,fmax: integer);
    (*get internal bounds of subrange or scalar type*)
    (*assume fsp<>intptr and fsp<>realptr*)
  begin
    fmin := 0; fmax := 0;
    if fsp <> nil then
    with fsp^ do
      if form = subrange then
        begin fmin := min.ival; fmax := max.ival end
      else
          if fsp = charptr then
            begin fmin := ordminchar; fmax := ordmaxchar
            end
          else
            if fsp = intptr then
              begin fmin := -pmmaxint; fmax := pmmaxint
              end
            else if fsp = crdptr then
              { note the maximum is a cardinal pattern }
              begin fmin := 0; fmax := crdmax
              end
            else
              { enumerated type: bounds come from the constant list. Guard on
                form = scalar so fconst (a scalar-variant field) is never read
                for a structured/real/pointer type passed here by a caller. }
              if form = scalar then
                if fconst <> nil then
                  if fconst^.values.intval then fmax := fconst^.values.ival
  end (*getbounds*) ;

  { get span of type }
  function span(fsp: stp): integer;
  var fmin, fmax: integer;
  begin
    getbounds(fsp, fmin, fmax); span := fmax-fmin+1
  end;

  { get span of array index }
  function spana(fsp: stp): integer;
  begin
    if fsp <> nil then begin
      if fsp^.form <> arrays then error(512);
      { if the index type is nil, assume string and take the array size as the
        span }
      if fsp^.inxtype = nil then spana := fsp^.size
      else spana := span(fsp^.inxtype)
    end
  end;

  function basetype(fsp: stp): stp; forward;

  function isbyte(fsp: stp): boolean;
    { check structure is byte }
  var fmin, fmax: integer;
  begin
    isbyte := false;
    { only an ordinal type (scalar/subrange, but not real) can be a byte; a
      structured file component (record/array/etc.) is never a byte. Nor is a
      cardinal or a subrange of it, which reaches above maxint and whose
      bounds are not integers. }
    if fsp <> nil then
      if (fsp <> realptr) and (fsp <> srealptr) and (fsp <> lrealptr) and
         (basetype(fsp) <> crdptr) then
        if fsp^.form <= subrange then begin
          getbounds(fsp, fmin, fmax);
          isbyte := (fmin >= 0) and (fmax <= 255)
        end
  end;

  function basetype{(fsp: stp): stp};
    { remove any subrange types }
  function issub(fsp: stp): boolean;
  begin
     if fsp <> nil then issub := fsp^.form = subrange
     else issub := false
  end;
  begin
    if fsp <> nil then
      while issub(fsp) do
        fsp := fsp^.rangetype;
    basetype := fsp
  end;

  { alignment for general memory placement }
  function alignquot(fsp: stp): integer;
  begin
    alignquot := 1;
    if fsp <> nil then
      with fsp^ do
        case form of
          scalar:   
                    if (fsp=intptr) or (fsp=crdptr) then alignquot := intal
                    else if fsp=boolptr then alignquot := boolal
                    else if scalkind=declared then begin
                      if isbyte(fsp) then alignquot := 1
                      else alignquot := intal
                    end else if fsp=charptr then alignquot := charal
                    else if fsp=srealptr then alignquot := srealal
                    else if (fsp=realptr) or (fsp=lrealptr) then
                      alignquot := realal
                    else (*parmptr*) alignquot := parmal;
          subrange: if isbyte(fsp) then alignquot := 1
                    else alignquot := alignquot(rangetype);
          pointer:  alignquot := adral;
          power:    alignquot := setal;
          longs:    alignquot := intal;
          files:    alignquot := fileal;
          arrays:   alignquot := alignquot(aeltype);
          arrayc:   alignquot := alignquot(abstype);
          records:  alignquot := recal;
          exceptf:  alignquot := exceptal;
          variant,tagfld: error(501)
        end
  end (*alignquot*);

  procedure alignu(fsp: stp; var flc: addrrange);
    var k,l: integer;
  begin
    k := alignquot(fsp);
    l := flc-1;
    flc := l + k  -  (k+l) mod k
  end (*align*);

  procedure alignd(fsp: stp; var flc: stkoff);
    var k,l: integer;
  begin
    k := alignquot(fsp);
    if (flc mod k) <> 0 then begin
      l := flc+1;
      flc := l - k  +  (k-l) mod k
    end
  end (*align*);

  { align address, upwards }
  procedure alignau(algn: addrrange; var flc: addrrange);
    var l: integer;
  begin
    l := flc-1;
    flc := l + algn  -  (algn+l) mod algn
  end (*alignau*);

  procedure wrtctp(ip: ctp);
  begin
    if ip = nil then write('<nil>':intdig) else write(ip^.snm:intdig)
  end;

  procedure wrtstp(sp: stp);
  begin
    if sp = nil then write('<nil>':intdig) else write(sp^.snm:intdig)
  end;

  procedure prtstp(sp: stp);
  begin
    if sp = nil then write('<nil>':intdig)
    else with sp^ do begin
      write(sp^.snm:intdig);
      write(' ', size:intdig, ' ');
      case form of
        scalar:   begin write('scalar':intdig, ' ');
                    if scalkind = standard then write('standard':intdig)
                    else begin write('declared':intdig,' '); wrtctp(fconst) end
                  end;
        subrange: begin
                    write('subrange':intdig,' '); wrtstp(rangetype); write(' ');
                    if rangetype <> realptr then
                      write(min.ival:intdig, ' ', max.ival:intdig)
                    else
                      if (min.valp <> nil) and (max.valp <> nil) then begin
                        write(' '); write(min.valp^.rval:9);
                        write(' '); write(max.valp^.rval:9)
                      end
                  end;
        pointer:  begin write('pointer':intdig,' '); wrtstp(eltype) end;
        power:    begin write('set':intdig,' '); wrtstp(elset); write(' ');
                        write(matchpack:intdig) end;
        longs:    write('long':intdig);
        arrays:   begin
                    write('array':intdig,' '); wrtstp(inxtype); write(' ');
                    wrtstp(aeltype); end;
        arrayc:   begin write('array':intdig,' '); wrtstp(abstype) end;
        records:  begin
                    write('record':intdig,' '); wrtctp(fstfld); write(' ');
                    wrtstp(recvar); write(' '); wrtstp(recyc)
                  end;
        files:    begin write('file':intdig,' '); wrtstp(filtype) end;
        tagfld:   begin write('tagfld':intdig,' '); wrtctp(tagfieldp);
                    write(' '); wrtstp(fstvar)
                  end;
        variant:  begin write('variant':intdig,' '); wrtstp(nxtvar);
                    write(' '); wrtstp(subvar); write(' '); wrtstp(caslst);
                    write(' '); wrtctp(varfld);
                    write(' ',varval.ival:intdig, ' ', varln:intdig)
                  end;
        exceptf:  begin write('except':intdig) end
      end (*case*)
    end
  end;

  procedure prtctp(cp: ctp);
  begin
    if cp = nil then write('<nil>':intdig)
    else with cp^ do begin
      write(cp^.snm:intdig); write(' '); writev(output, name, intdig);
      write(' '); wrtctp(llink); write(' '); wrtctp(rlink); write(' ');
      wrtstp(idtype); write(' ');
      case klass of
        types: write('type':intdig);
        konst: begin write('constant':intdig,' '); wrtctp(next); write(' ');
                 if idtype <> nil then
                   if (idtype = realptr) or (idtype = srealptr) or
                      (idtype = lrealptr) then
                     begin
                       if values.valp <> nil then write(values.valp^.rval:9)
                     end
                   else
                     if idtype^.form = arrays then  (*stringconst*)
                       begin
                         if values.valp <> nil then
                           begin
                             with values.valp^ do writev(output, sval, slgth)
                           end
                       end
                     else write(values.ival:intdig)
               end;
        vars:  begin write('variable':intdig, ' ');
                 if vkind = actual then write('actual':intdig)
                 else write('formal':intdig);
                 write(' '); wrtctp(next);
                 write(' ', vlev:intdig,' ',vaddr:intdig, ' ');
                 if threat then write('threat':intdig) else write(' ':intdig);
                 write(' ', forcnt:intdig, ' ');
                 case part of
                   ptval: write('value':intdig, ' ');
                   ptvar: write('var':intdig, ' ');
                   ptview: write('view':intdig, ' ');
                   ptout:write('out':intdig, ' ');
                 end;
                 if hdr then write('header':intdig, ' ') else write(' ':intdig, ' ');
                 if vext then write('external':intdig, ' ') else write(' ':intdig, ' ');
                 if vext then write(vmod^.fn:intdig, ' ') else write(' ':intdig, ' ');
                 write(inilab:intdig, ' '); wrtctp(ininxt);
                 write(' ', dblptr:intdig);
               end;
        fixedt: begin write('fixed':intdig, ' '); 
                 if floc >= 0 then write(floc:intdig) else writev(output, name, intdig);
                 write(' ');
                 if fext then write('external':intdig) else write(' ':intdig);
                 if fext then write(fmod^.fn:intdig) else write(' ':intdig)
               end;
        field: begin write('field':intdig,' '); wrtctp(next); write(' ');
                     write(fldaddr:intdig,' '); wrtstp(varnt); write(' ');
                     wrtctp(varlb); write(' ');
                 if tagfield then write('tagfield':intdig) else write(' ':intdig);
                 write(' ', taglvl:intdig, ' ',varsaddr:intdig, ' ', varssize:intdig);
                 write(' ', vartl:intdig)
               end;
        proc,
        func:  begin
                 if klass = proc then write('procedure':intdig, ' ')
                 else write('function':intdig, ' ');
                 write(pfaddr:intdig, ' '); wrtctp(pflist); write(' ');
                 if asgn then write('assigned':intdig, ' ') else write(' ':intdig, ' ');
                 if pext then write('external':intdig, ' ') else write(' ':intdig, ' ');
                 if pext then write(pmod^.fn:intdig) else write(' ':intdig); write(' ');
                 case pfattr of
                   fpanone: write(' ':intdig);
                   fpaoverload: write('overload':intdig);
                   fpastatic: write('static':intdig);
                   fpavirtual: write('virtual':intdig);
                   fpaoverride: write('override': intdig);
                 end;
                 write(' ', pfvaddr:intdig, ' '); wrtctp(pfvid); write(' '); wrtctp(grppar);
                 write(' '); wrtctp(grpnxt); write(' ');
                 if pfdeckind = standard then
                   write('standard':intdig, ' ', key:intdig)
                 else
                   begin write('declared':intdig,' '); wrtctp(pflist); write(' ');
                     write(pflev:intdig,' ',pfname:intdig, ' ');
                     if pfkind = actual then
                       begin write('actual':intdig, ' ');
                         if forwdecl then write('forward':intdig, ' ')
                         else write('not forward':intdig, ' ');
                         if sysrot then write('system routine':intdig)
                         else write('not system routine':intdig);
                         case extern of
                           extnone: write('not external':intdig);
                           extpascal: write('external':intdig);
                           extc: write('cexternal':intdig);
                           extmodule: write('mexternal':intdig)
                         end
                       end
                     else write('formal':intdig)
                   end
               end;
        alias: begin write('alias':intdig, ' '); wrtctp(actid); end;
      end (*case*);
    end
  end;

  procedure printtables(fb: boolean);
    (*print data structure and name table*)

    var i, lim: disprange;

    procedure marker;
      (*mark data structure entries to avoid multiple printout*)
      var i: integer;

      procedure markctp(fp: ctp); forward;

      procedure markstp(fp: stp);
        (*mark data structures, prevent cycles*)
      begin
        if fp <> nil then
          with fp^ do
            begin marked := true;
              case form of
              scalar:   ;
              subrange: markstp(rangetype);
              pointer:  (*don't mark eltype: cycle possible; will be marked
                        anyway, if fp = true*) ;
              power:    markstp(elset) ;
              longs:    ;
              arrays:   begin markstp(aeltype); markstp(inxtype) end;
              arrayc:   markstp(abstype);
              records:  begin markctp(fstfld); markstp(recvar) end;
              files:    markstp(filtype);
              tagfld:   markstp(fstvar);
              variant:  begin markstp(nxtvar); markstp(subvar) end;
              exceptf:  ;
              end (*case*)
            end (*with*)
      end (*markstp*);

      procedure markctp(fp: ctp);
      begin
        if fp <> nil then
          with fp^ do
            begin markctp(llink); markctp(rlink);
              markstp(idtype)
            end
      end (*markctp*);

    begin (*marker*)
      for i := top downto lim do
        markctp(display[i].fname)
    end (*marker*);

    procedure followctp(fp: ctp); forward;

    procedure followstp(fp: stp);
    begin
      if fp <> nil then
        with fp^ do
          if marked then
            begin marked := false; write('S: '); prtstp(fp); writeln;
              case form of
                scalar:   ;
                subrange: followstp(rangetype);
                pointer:  ;
                power:    followstp(elset);
                longs:    ;
                arrays:   begin followstp(aeltype); followstp(inxtype) end;
                arrayc:   followstp(abstype);
                records:  begin followctp(fstfld); followstp(recvar) end;
                files:    followstp(filtype);
                tagfld:   followstp(fstvar);
                variant:  begin followstp(nxtvar); followstp(subvar) end;
                exceptf:  ;
              end (*case*)
            end (*if marked*)
    end (*followstp*);

    procedure followctp(fp: ctp);
    begin
      if fp <> nil then
        with fp^ do
          begin write('C: '); prtctp(fp); writeln;
            followctp(llink); followctp(rlink);
            followstp(idtype)
          end (*with*)
    end (*followctp*);

  begin (*printtables*)
    writeln(output); writeln(output); writeln(output);
    if fb then lim := 0
    else begin lim := top; write(' local') end;
    writeln(' tables:', top:1, '-', lim:1, ':'); writeln(output);
    writeln('C: ', 'Entry #':intdig, ' ', 'Id':intdig, ' ', 'llink':intdig, ' ',
            'rlink':intdig, ' ', 'Typ':intdig, ' ', 'Class':intdig);
    writeln('S: ', 'Entry #':intdig, ' ', 'Size':intdig, ' ', 'Form ':intdig);
    write('===============================================================');
    writeln('==========================');
    marker;
    for i := top downto lim do
      begin writeln('Level: ', i:1); followctp(display[i].fname) end;
    writeln(output);
    if not eol then write(' ':chcnt+16)
  end (*printtables*);

  procedure chkrefs(h, p: ctp; ln: integer; var w: boolean);
  begin
    if chkref then begin
      if p <> nil then begin
        chkrefs(h, p^.llink, ln, w); { check left }
        chkrefs(h, p^.rlink, ln, w); { check right }
        if not p^.refer and (p^.klass <> alias) and not incact then begin
          { #273: ln is the block's "end" line, captured before insymbol
            advanced the line counter to the following token. The warning goes
            to the error/list file when one is active, else to standard out. }
          if errfval then begin
            if not w then writeln(errf); writev(errf, p^.name, lenpv(p^.name));
            write(errf, ' unreferenced at block ending on line: ', ln:1);
            if h <> nil then
              begin write(errf, ' in function/procedure: ');
                    writev(errf, h^.name, lenpv(h^.name)) end;
            writeln(errf)
          end else begin
            if not w then writeln; writev(output, p^.name, lenpv(p^.name));
            write(' unreferenced at block ending on line: ', ln:1);
            if h <> nil then
              begin write(' in function/procedure: ');
                    writev(output, h^.name, lenpv(h^.name)) end;
            writeln
          end;
          w := true
        end
      end
    end
  end;

  function chkext(fcp: ctp): boolean;
  begin chkext := false;
    if fcp <> nil then begin
      if fcp^.klass = vars then chkext := fcp^.vext
      else if fcp^.klass = fixedt then chkext := fcp^.fext
      else if (fcp^.klass = proc) or (fcp^.klass = func) then
        if fcp^.pext then chkext := true
        else if fcp^.pfdeckind = declared then
          if fcp^.pfkind = actual then
            chkext := fcp^.extern in [extc, extmodule]
    end
  end;

  function chkfix(fcp: ctp): boolean;
  begin chkfix := false;
    if fcp <> nil then chkfix := fcp^.klass = fixedt
  end;

  { id contains a procedure in overload list }
  function hasproc(fcp: ctp): boolean;
  begin hasproc := false;
    if fcp <> nil then
      if fcp^.klass in [proc, func] then begin
        fcp := fcp^.grppar;
        while fcp <> nil do begin
          if fcp^.klass = proc then hasproc := true;
          fcp := fcp^.grpnxt
        end
      end
  end;

  { id contains a function in overload list }
  { find if the read function of a property, Pascaline 6.37 }
  function isprp(fcp: ctp): boolean;
  begin isprp := false;
    if fcp <> nil then
      if fcp^.klass = func then
        if fcp^.pfdeckind = declared then
          if fcp^.pfkind = actual then
            if (fcp^.pfprp = 1) and (fcp^.pfpro <> nil) then isprp := true
  end;

  { In the blocks of a property, its name is a variable. For inherited, find
    the property of that name that the block is of. }
  procedure prpinh(var fcp: ctp);
  var i: disprange; bp: ctp;
  begin
    for i := top downto 2 do
      if fcp <> nil then
        if (fcp^.klass = vars) and (display[i].occur = blck) then begin
          bp := display[i].bname;
          if bp <> nil then
            if bp^.klass in [proc, func] then
              if bp^.pfdeckind = declared then
                if bp^.pfkind = actual then
                  if (bp^.pfprp <> 0) and strequvv(bp^.name, fcp^.name) then
                    begin
                      if bp^.pfprp = 2 then bp := bp^.pfpro;
                      if bp <> nil then fcp := bp
                    end
        end
  end;

  function hasfunc(fcp: ctp): boolean;
  begin hasfunc := false;
    if fcp <> nil then
      if fcp^.klass in [proc, func] then begin
        fcp := fcp^.grppar;
        while fcp <> nil do begin
          if fcp^.klass = func then hasfunc := true;
          fcp := fcp^.grpnxt
        end
      end
  end;

  { return override procedure/function from list }
  function ovrpf(fcp: ctp): ctp;
  var rcp: ctp;
  begin rcp := nil;
    if fcp <> nil then
      if fcp^.klass in [proc, func] then begin
        fcp := fcp^.grppar;
        while fcp <> nil do begin
          if fcp^.pfattr = fpaoverride then rcp := fcp;
          fcp := fcp^.grpnxt
        end
      end;
    ovrpf := rcp
  end;

  procedure genlabel(var nxtlab: integer);
  begin intlabel := intlabel + 1;
    nxtlab := intlabel
  end (*genlabel*);

  { write shorthand type }
  procedure wrttypc(var f: text; tp: stp; fl: integer);
  const maxtrk = 20000; { type track capacity; also the error 227 threshold. A
                          large record graph (e.g. a window control record that
                          transitively expands a whole drawing type graph) can
                          exceed a few thousand digest characters. The digest is
                          emitted correctly regardless; this only bounds cycle
                          tracking, so raising it cannot change behavior for any
                          type that fit under the old limit. }
  var typtrk: array [1..maxtrk] of stp; cti: integer; err: boolean;

  procedure wrttypsub(tp: stp);
  var x, y, fi: integer;

  procedure nxtcti;
  begin
    cti := cti+1; if cti <= maxtrk then typtrk[cti] := nil
  end;

  procedure nxtctis(i: integer);
  var x: integer;
  begin
    for x := 1 to i do nxtcti
  end;

  procedure wrtchr(c: char);
  begin
    write(f, c); nxtcti
  end;

  procedure wrtint(i: integer);
  begin
     write(f, i:1);
     nxtctis(digits(i))
  end;

  procedure wrtrfd(fld: ctp);
  begin
    while fld <> nil do begin
      with fld^ do begin
        writev(f, name, lenpv(name)); nxtctis(lenpv(name));
        wrtchr(':');
        if klass = field then wrtint(fldaddr) else wrtchr('?');
        wrtchr(':'); wrttypsub(idtype);
      end;
      fld := fld^.next;
      if fld <> nil then wrtchr(',')
    end
  end;

  procedure wrtvar(sp: stp);
  begin
    while sp <> nil do with sp^ do
      if form = variant then begin
        wrtint(varval.ival); wrtchr('('); wrtrfd(varfld); wrtchr(')');
        sp := nxtvar
      end else sp := nil
  end;

  { enums are backwards, so print thus }
  procedure wrtenm(ep: ctp; i: integer);
  begin
    if ep <> nil then begin
      wrtenm(ep^.next, i+1);
      writev(f, ep^.name, lenpv(ep^.name)); nxtctis(lenpv(ep^.name));
      if i > 0 then wrtchr(',')
    end
  end;

  begin { wrttypsub }
    if cti > maxtrk then begin
      if not err then error(227);
      err := true
    end else typtrk[cti] := tp; { track this type entry }
    if tp <> nil then with tp^ do case form of
      scalar: begin
                if tp = intptr then wrtchr('i')
                else if tp = crdptr then wrtchr('u')
                else if tp = boolptr then wrtchr('b')
                else if tp = charptr then wrtchr('c')
                else if tp = realptr then wrtchr('n')
                else if tp = srealptr then wrtchr('h')
                else if tp = lrealptr then wrtchr('g')
                else if scalkind = declared then
                  begin wrtchr('x'); wrtchr('('); wrtenm(fconst, 0);
                        wrtchr(')') end
                else wrtchr('?')
              end;
      subrange: begin
                  wrtchr('x'); wrtchr('('); wrtint(min.ival); wrtchr(',');
                  wrtint(max.ival); wrtchr(')');
                  wrttypsub(rangetype)
                end;
      pointer: begin
                 wrtchr('p'); fi := 0; y := cti;
                 if y > maxtrk then y := maxtrk;
                 if eltype <> nil then
                   for x := y downto 1 do if typtrk[x] = eltype then fi := x;
                 { if there is a cycle, output type digest position, otherwise
                   the actual type }
                 if fi > 0 then wrtint(fi) else wrttypsub(eltype)
               end;
      power: begin wrtchr('s'); wrttypsub(elset) end;
      longs: if tp = lcrdptr then wrtchr('k') else wrtchr('l');
      arrays: begin wrtchr('a'); wrttypsub(inxtype); wrttypsub(aeltype) end;
      arrayc: begin wrtchr('v'); wrttypsub(abstype) end;
      records: begin wrtchr('r'); wrtchr('('); wrtrfd(fstfld);
                 if recvar <> nil then if recvar^.form = tagfld then
                   begin wrtchr(','); wrtrfd(recvar^.tagfieldp);
                         wrtchr('('); wrtvar(recvar^.fstvar);
                         wrtchr(')') end;
                 wrtchr(')') end;
      files: begin wrtchr('f'); wrttypsub(filtype) end;
      variant: wrtchr('?');
      exceptf: wrtchr('e')
    end else wrtchr('?')
  end;

  begin { wrttypc }
    cti := 1; { set 1st position in tracking }
    err := false; { set no error }
    wrttypsub(tp); { issue type }
    fl := fl+cti { count characters }
  end;

  procedure wrttyp(var f: text; tp: stp);
  var fl: integer;
  begin
    fl := 0; wrttypc(f, tp, fl)
  end;

  procedure prtlabelu(labname: integer);
  begin 
    write(prr, 'l '); writevp(prr, nammod); write(prr, '.', labname:1)
  end;

  procedure prtlabel(labname: integer);
  begin 
    if prcode then prtlabelu(labname)
  end;

  function lenlabel(labnam: integer): integer;
  begin
    lenlabel := 2+lenpv(nammod)+1+digits(labnam)
  end;

  procedure prtlabelc(labname: integer; var fl: integer);
  begin 
    prtlabel(labname); fl := fl+lenlabel(labname)
  end;

  function extk(fcp: ctp): extkindt;
  begin extk := extnone;
    if fcp^.klass in [proc,func] then
      if fcp^.pfdeckind = declared then
        if fcp^.pfkind = actual then
          extk := fcp^.extern
  end;

  function iscconv(fcp: ctp): boolean;
  begin iscconv := false;
    if fcp^.klass in [proc,func] then
      if fcp^.pfdeckind = declared then
        if fcp^.pfkind = actual then
          iscconv := fcp^.cconv
  end;

  procedure prtflabel(fcp: ctp);
  begin
    if prcode then begin
      write(prr, 'l ');
      if fcp^.klass = vars then writevp(prr, fcp^.vmod^.mn)
      else if fcp^.klass = fixedt then writevp(prr, fcp^.fmod^.mn)
      else if fcp^.pext then writevp(prr, fcp^.pmod^.mn)
      else writevp(prr, nammod);
      write(prr, '.');
      writevp(prr, fcp^.name)
    end
  end;

  procedure prtfxlabel(fcp: ctp);
  begin
    if prcode then begin
      write(prr, 'l ');
      writevp(prr, nammod); 
      write(prr, '.');
      if fcp^.floc >= 1 then write(prr, fcp^.floc:1)
      else writevp(prr, fcp^.name)
    end
  end;

  procedure prtfxlabelc(fcp: ctp; var fl: integer);
  begin
    prtfxlabel(fcp); 
    if fcp^.floc >= 0 then fl := fl+2+lenpv(nammod)+1+digits(fcp^.floc)
    else fl := fl+2+lenpv(nammod)+1+lenpv(fcp^.name)
  end;

  function lenflabel(fcp: ctp): integer;
  var ll: integer;
  begin
    ll := 2+1+lenpv(fcp^.name);
    if fcp^.klass = vars then ll := ll+lenpv(fcp^.vmod^.mn)
    else if fcp^.klass = fixedt then ll := ll+lenpv(fcp^.fmod^.mn)
    else if fcp^.pext then ll := ll+lenpv(fcp^.pmod^.mn)
    else ll := ll+lenpv(nammod);
    lenflabel := ll
  end;

  procedure prtflabelc(fcp: ctp; var fl: integer);
  begin
    prtflabel(fcp); fl := fl+lenflabel(fcp)
  end;

  procedure prtpartypc(fcp: ctp; fl: integer);
  var plst: ctp;
  begin
    plst := fcp^.pflist;
    while plst <> nil do begin
      if prcode then begin
        if plst^.klass in [proc, func] then begin
          write(prr, 'q('); prtpartypc(plst, fl); write(prr, ')'); fl := fl+3;
          if plst^.klass = func then begin
            write(prr, ':'); fl := fl+1; wrttypc(prr, plst^.idtype, fl)
          end
        end else wrttypc(prr, plst^.idtype, fl);
        if plst^.next <> nil then begin write(prr, '_'); fl := fl+1 end
      end;
      plst := plst^.next
    end
  end;

  procedure prtpartyp(fcp: ctp);
  var fl: integer;
  begin
    fl := 0; prtpartypc(fcp, fl)
  end;

  procedure searchlabel(var llp: lbp; level: disprange; isid: boolean);
  var fllp: lbp; { found label entry }
      lv: integer;
  begin lv := -1;
    if not isid then if val.intval then lv := val.ival;
    fllp := nil; { set no label found }
    llp := display[level].flabel; { index top of label list }
    while llp <> nil do begin { traverse }
      if isid and (llp^.labid <> nil) then begin { id type label }
        if strequvf(llp^.labid, id) then begin
          fllp := llp; { set entry found }
          llp := nil { stop }
        end else llp := llp^.nextlab { next in list }
      end else if not isid and (llp^.labval = lv) then begin { found }
        fllp := llp; { set entry found }
        llp := nil { stop }
      end else llp := llp^.nextlab { next in list }
    end;
    llp := fllp { return found entry or nil }
  end;

  procedure newlabel(var llp: lbp; isid: boolean);
  var lbname: integer;
  begin
    with display[top] do
      begin getlab(llp);
        with llp^ do
          begin labid := nil; labval := 0;
            if isid then strassvf(labid, id) { id type label }
            else if val.intval then labval := val.ival; { numeric type label }
            if labval > 9999 then error(261);
            genlabel(lbname); defined := false; nextlab := flabel;
            labname := lbname; vlevel := level; slevel := 0;
            ipcref := false; minlvl := pmmaxint; bact := false;
            refer := false
          end;
        flabel := llp
      end
  end;

  procedure prtlabels;
  var llp: lbp; { found label entry }
  begin
    writeln;
    writeln('Labels: ');
    writeln;
    llp := display[level].flabel; { index top of label list }
    while llp <> nil do with llp^ do begin { traverse }
      writeln('label: ', labval:1, ' defined: ', defined,
              ' internal: ', labname:1, ' vlevel: ', vlevel:1,
              ' slevel: ', slevel:1, ' ipcref: ', ipcref:1,
              ' minlvl: ', minlvl:1);
      writeln('   bact: ', bact);
      llp := llp^.nextlab { next in list }
    end
  end;

  procedure intmsgneol(intcod: integer);
  begin
    if prcode then begin
      write(prr, ' ! ');
      case intcod of
        0: write(prr, 'Absolute value integer');
        1: write(prr, 'Absolute value real');
        2: write(prr, 'Add integers');
        3: write(prr, 'Add reals');
        4: write(prr, 'And booleans');
        5: write(prr, 'Set difference');
        6: write(prr, 'Divide integers');
        7: write(prr, 'Divide reals');
        8: write(prr, 'Load constant(t)');
        9: write(prr, 'Convert sos stack to float');
        10: write(prr, 'Convert tos to float');
        11: write(prr, 'Set inclusion');
        12: write(prr, 'Set intersection');
        13: write(prr, 'Inclusive or booleans');
        14: write(prr, 'Modulo integers');
        15: write(prr, 'Multiply integers');
        16: write(prr, 'Multiply reals');
        17: write(prr, 'Negate integer');
        18: write(prr, 'Negate real');
        19: write(prr, 'Not(t)');
        20: write(prr, 'Odd');
        21: write(prr, 'Subtract integer');
        22: write(prr, 'Subtract real');
        23: write(prr, 'Singleton set');
        24: write(prr, 'Square of integer');
        25: write(prr, 'Square of real');
        26: write(prr, 'Store to address(t)');
        27: write(prr, 'Truncate real to integer');
        28: write(prr, 'Set union');
        29: write(prr, 'Stop execution');
        30: write(prr, 'Call system procedure/function');
        31: write(prr, 'Decrement(t)');
        32: write(prr, 'Return indirect procedure/function');
        33: write(prr, 'False jump');
        34: write(prr, 'Increment(t)');
        35: write(prr, 'Load indirect(t)');
        36: write(prr, 'Scale array access');
        37: write(prr, 'Load global address');
        38: write(prr, 'Load constant string address');
        39: write(prr, 'Load global value(t)');
        40: write(prr, 'Move(copy)');
        41: write(prr, 'Mark(frame) stack');
        42: write(prr, 'Return from procedure/function(t)');
        43: write(prr, 'Store global value(t)');
        44: write(prr, 'Table(case) jump');
        45: write(prr, 'Bounds check(t)');
        46: write(prr, 'Call user procedure');
        47: write(prr, 'Equal(t)');
        48: write(prr, 'Greater than or equal(t)');
        49: write(prr, 'Greater than(t)');
        50: write(prr, 'Load local address');
        51: write(prr, 'Load constant(t)');
        52: write(prr, 'Less than or equal(t)');
        53: write(prr, 'Less than(t)');
        54: write(prr, 'Load local value(t)');
        55: write(prr, 'Not equal(t)');
        56: write(prr, 'Store local(t)');
        57: write(prr, 'Unconditional jump');
        58: write(prr, 'Ordinal(t)');
        59: write(prr, 'Character from integer');
        60: write(prr, 'Throw case error');
        61: write(prr, 'Round float to integer');
        62: write(prr, 'Pack array from unpacked');
        63: write(prr, 'Unpack array from packed');
        64: write(prr, 'Range set');
        66: write(prr, 'Interprocedure jump');
        67: write(prr, 'Call indirect procedure');
        68: write(prr, 'Load procedure address');
        71: write(prr, 'Dump tos');
        72: write(prr, 'Swap tos with sos');
        73: write(prr, 'True jump');
        74: write(prr, 'Load procedure/function address');
        75: write(prr, 'Check tagfield for active variants');
        76: write(prr, 'Duplicate tos(t)');
        77: write(prr, 'Terminate active variant check');
        78: write(prr, 'Start active variant check');
        79: write(prr, 'Invalidate address');
        80: write(prr, 'Bounds check for record pointer(t)');
        81: write(prr, 'Check tagfield assignment');
        82: write(prr, 'Invalidate tagged variant(t)');
        83: write(prr, 'Exclusive or');
        84: write(prr, 'Begin exception frame');
        85: write(prr, 'End exception frame');
        86: write(prr, 'Handle next exception frame');
        87: write(prr, 'Compare and jump');
        89: write(prr, 'Call initializer code strip');
        90: write(prr, 'Return code strip');
        91: write(prr, 'Call virtual procedure');
        92: write(prr, 'Set virtual procedure/function vector');
        93: write(prr, 'Variable reference block start');
        94: write(prr, 'Variable reference block end');
        95: write(prr, 'Check change to tagfield(t)');
        96: write(prr, 'Vector initialize stack');
        97: write(prr, 'Vector initialize pointer global');
        98: write(prr, 'Load complex pointer');
        99: write(prr, 'Compare simple templates');
        100: write(prr, 'Compare complex templates');
        101: write(prr, 'Assign simple pointer data');
        102: write(prr, 'Assign pointer complex');
        103: write(prr, 'Simple container index');
        104: write(prr, 'Complex container index');
        105: write(prr, 'Load complex fixed container');
        106: write(prr, 'Maximum dimension of array');
        107: write(prr, 'Vector dispose array');
        108: write(prr, 'Simplify complex pointer');
        109: write(prr, 'Copy complex container to stack');
        110: write(prr, 'Store complex pointer');
        111: write(prr, 'Load complex pointer');
        112: write(prr, 'Vector initialize dynamic');
        113: write(prr, 'Vector dispose array');
        114: write(prr, 'Load constant address');
        115: write(prr, 'Copy to buffer');
        116: write(prr, 'Copy procedure parameter');
        117: write(prr, 'Copy result');
        118: write(prr, 'Load stack address');
        119: write(prr, 'With block start');
        120: write(prr, 'With block end');
        121: write(prr, 'Set function result');
        122: write(prr, 'Call user function');
        123: write(prr, 'Call indirect function');
        124: write(prr, 'Make fat pointer from components');
        125: write(prr, 'Call virtual function');
        126: write(prr, 'Load stack complex pointer');
        127: write(prr, 'Copy length from complex pointer');
        128: write(prr, 'Store structured value from stack');
        129: write(prr, 'Store exception vector');
        130: write(prr, 'Make dynamic complex pointer');
        131: write(prr, 'Convert string to C string');
        137: write(prr, 'Add long integers');
        138: write(prr, 'Subtract long integers');
        139: write(prr, 'Multiply long integers');
        140: write(prr, 'Divide long integers');
        141: write(prr, 'Modulo long integers');
        142: write(prr, 'Add long cardinals');
        143: write(prr, 'Subtract long cardinals');
        144: write(prr, 'Multiply long cardinals');
        145: write(prr, 'Divide long cardinals');
        146: write(prr, 'Modulo long cardinals');
        147: write(prr, 'And longs');
        148: write(prr, 'Or longs');
        149: write(prr, 'Xor longs');
        150: write(prr, 'Negate long integer');
        151: write(prr, 'Absolute value long integer');
        152: write(prr, 'Compare longs equal');
        153: write(prr, 'Compare long integers greater');
        154: write(prr, 'Compare long cardinals greater');
        155: write(prr, 'Sign extend integer to long');
        156: write(prr, 'Zero extend cardinal to long');
        157: write(prr, 'Convert long integer to integer');
        158: write(prr, 'Convert long integer to cardinal');
        159: write(prr, 'Convert long cardinal to integer');
        160: write(prr, 'Convert long cardinal to cardinal');
        161: write(prr, 'Check long in both long types');
        162: write(prr, 'Convert long integer to real');
        163: write(prr, 'Convert long cardinal to real');
        164: write(prr, 'Make long from two words');
        165: write(prr, 'Widen real to next real type');
        166: write(prr, 'Widen second real to next real type');
        167: write(prr, 'Narrow real to next real type');
        168: write(prr, 'Add saturated');
        169: write(prr, 'Subtract saturated');
        170: write(prr, 'Multiply saturated');
        132: write(prr, 'Add cardinals');
        133: write(prr, 'Subtract cardinals');
        134: write(prr, 'Multiply cardinals');
        135: write(prr, 'Divide cardinals');
        136: write(prr, 'Modulo cardinals');
      end
    end
  end;

  procedure intmsg(intcod: integer);
  begin
    intmsgneol(intcod); 
    if prcode then writeln(prr)
  end;

  procedure spfmsg(sypcod: integer);
  begin
    if prcode then case sypcod of
      1: writeln(prr, 'Get file buffer text');
      2: writeln(prr, 'Put file buffer text');
      3: writeln(prr, 'Read integer from text file');
      4: writeln(prr, 'Read real from text file');
      5: writeln(prr, 'Read character from text file');
      6: writeln(prr, 'Write integer to text file decimal');
      8: writeln(prr, 'Write real to text file');
      9: writeln(prr, 'Write character to text file');
      10: writeln(prr, 'Write string to text file');
      12: writeln(prr, 'Allocate dynamic variable');
      14: writeln(prr, 'Find eoln of text file');
      15: writeln(prr, 'Find sine');
      16: writeln(prr, 'Find cosine');
      17: writeln(prr, 'Find exponential');
      18: writeln(prr, 'Find square root');
      19: writeln(prr, 'Find logarithm');
      20: writeln(prr, 'Find arctangent');
      21: writeln(prr, 'Read next line from text file');
      22: writeln(prr, 'Write next line to text file');
      24: writeln(prr, 'Page text file');
      25: writeln(prr, 'Reset file text');
      26: writeln(prr, 'Rewrite file text');
      27: writeln(prr, 'Write boolean to text file');
      28: writeln(prr, 'Write real to text in fixed point');
      29: writeln(prr, 'Dispose dynamic variable');
      30: writeln(prr, 'Write binary variable');
      31: writeln(prr, 'Write integer to binary file');
      32: writeln(prr, 'Write real to binary file');
      33: writeln(prr, 'Write character to binary file');
      34: writeln(prr, 'Write boolean to binary file');
      35: writeln(prr, 'Read binary file to variable');
      36: writeln(prr, 'Reset file binary');
      37: writeln(prr, 'Rewrite file binary');
      38: writeln(prr, 'Get file buffer binary');
      39: writeln(prr, 'Put file buffer binary');
      40: writeln(prr, 'Read integer from text file with range check');
      41: writeln(prr, 'Read character from text file with range check');
      42: writeln(prr, 'Allocate dynamic tagged record');
      43: writeln(prr, 'Dispose dynamic tagged record');
      44: writeln(prr, 'Find eof of text file');
      45: writeln(prr, 'Find eof of binary file');
      46: writeln(prr, 'File buffer validate text');
      47: writeln(prr, 'File buffer validate binary');
      48: writeln(prr, 'Write byte to binary file');
      49: writeln(prr, 'Assign filename text');
      50: writeln(prr, 'Close text file');
      51: writeln(prr, 'Postition file binary');
      52: writeln(prr, 'Update file');
      53: writeln(prr, 'Append text file');
      54: writeln(prr, 'Delete file');
      55: writeln(prr, 'Change file name');
      56: writeln(prr, 'Find length of binary file');
      57: writeln(prr, 'Find location of binary file');
      58: writeln(prr, 'Find file exists');
      59: writeln(prr, 'Assign file name binary');
      60: writeln(prr, 'Close binary file');
      61: writeln(prr, 'Append binary file');
      62: writeln(prr, 'Halt program');
      63: writeln(prr, 'Assert value');
      64: writeln(prr, 'Assert value with message');
      65: writeln(prr, 'Write integer to text file in hexadecimal');
      66: writeln(prr, 'Write integer to text file in octal');
      67: writeln(prr, 'Write integer to text file in binary');
      68: writeln(prr, 'Write passed string to text file');
      69: writeln(prr, 'Write integer to text file in decimal with leading zeros');
      70: writeln(prr, 'Write integer to text file in hexadecimal with leading zeros');
      71: writeln(prr, 'Write integer to text file in octal with leading zeros');
      72: writeln(prr, 'Write integer to text file in binary with leading zeros');
      73: writeln(prr, 'Read string');
      74: writeln(prr, 'Read integer from text file with range check and field');
      75: writeln(prr, 'Read integer from text file with field');
      76: writeln(prr, 'Real real from text file with field');
      77: writeln(prr, 'Read character from text file with range check and field');
      78: writeln(prr, 'Read character from text file with field');
      79: writeln(prr, 'Read string witrh field');
      80: writeln(prr, 'Read padded string');
      81: writeln(prr, 'Assign external filename to text file');
      82: writeln(prr, 'Assign external filename to binary file');
      83: writeln(prr, 'Read external integer');
      84: writeln(prr, 'Read external real');
      85: writeln(prr, 'Throw exception');
      86: writeln(prr, 'Read and match constant string');
      87: writeln(prr, 'Read byte integer from text file');
      88: writeln(prr, 'Read byte integer from text file with field');
      89: writeln(prr, 'Read byte integer from text file with range check');
      90: writeln(prr, 'Read byte integer from text file with range check and field');
      91: writeln(prr, 'Read integer from text file in radix 16');
      92: writeln(prr, 'Read integer from text file in radix 8');
      93: writeln(prr, 'Read integer from text file in radix 2');
      94: writeln(prr, 'Read integer from text file in radix 16 with field');
      95: writeln(prr, 'Read integer from text file in radix 8 with field');
      96: writeln(prr, 'Read integer from text file in radix 8 with field');
      97: writeln(prr, 'Read integer from text file in radix 16 with range check');
      98: writeln(prr, 'Read integer from text file in radix 8 with range check');
      99: writeln(prr, 'Read integer from text file in radix 2 with range check');
      100: writeln(prr, 'Read integer from text file in radix 16 with range check and field');
      101: writeln(prr, 'Read integer from text file in radix 8 with range check and field');
      102: writeln(prr, 'Read integer from text file in radix 2 with range check and field');
      103: writeln(prr, 'Read byte integer from text file in radix 16');
      104: writeln(prr, 'Read byte integer from text file in radix 8');
      105: writeln(prr, 'Read byte integer from text file in radix 2');
      106: writeln(prr, 'Read byte integer from text file in radix 16 with field');
      107: writeln(prr, 'Read byte integer from text file in radix 8 with field');
      108: writeln(prr, 'Read byte integer from text file in radix 8 with field');
      109: writeln(prr, 'Read byte integer from text file in radix 16 with range check');
      110: writeln(prr, 'Read byte integer from text file in radix 8 with range check');
      111: writeln(prr, 'Read byte integer from text file in radix 2 with range check');
      112: writeln(prr, 'Read byte integer from text file in radix 16 with range check and field');
      113: writeln(prr, 'Read byte integer from text file in radix 8 with range check and field');
      114: writeln(prr, 'Read byte integer from text file in radix 2 with range check and field');
      115: writeln(prr, 'Set program error return');
      116: writeln(prr, 'Write cardinal to text file in radix');
      117: writeln(prr, 'Write cardinal to text file in radix with leading zeros');
      118: writeln(prr, 'Read cardinal from text file in radix');
      119: writeln(prr, 'Read cardinal from text file in radix with field');
      120: writeln(prr, 'Write long integer to text file in radix');
      121: writeln(prr, 'Write long integer to text file in radix with leading zeros');
      122: writeln(prr, 'Write long cardinal to text file in radix');
      123: writeln(prr, 'Write long cardinal to text file in radix with leading zeros');
      124: writeln(prr, 'Read long integer from text file in radix');
      125: writeln(prr, 'Read long integer from text file in radix with field');
      126: writeln(prr, 'Read long cardinal from text file in radix');
      127: writeln(prr, 'Read long cardinal from text file in radix with field');
      128: writeln(prr, 'Read sreal from text file');
      129: writeln(prr, 'Read sreal from text file with field');
    end
  end;

  { check integer or subrange of }
  function intt(fsp: stp): boolean;
    var t: stp;
  begin intt := false;
    if fsp <> nil then begin
      t := basetype(fsp);
      if t = intptr then intt := true
    end
  end;

  { check cardinal or subrange of }
  function crdt(fsp: stp): boolean;
  begin crdt := false;
    if fsp <> nil then crdt := basetype(fsp) = crdptr
  end;

  { check integer or cardinal or subrange of }
  function intct(fsp: stp): boolean;
  begin intct := intt(fsp) or crdt(fsp) end;

  { check long integer or long cardinal }
  function lngt(fsp: stp): boolean;
  begin lngt := false;
    if fsp <> nil then lngt := fsp^.form = longs
  end;

  { check any of the integer types: integer, cardinal, or the long forms of
    them, or a subrange of one }
  function numt(fsp: stp): boolean;
  begin numt := intt(fsp) or crdt(fsp) or lngt(fsp) end;

  { check one type integer and the other cardinal, or subranges of. These
    are assignment compatible, with a check of the value. }
  function intcrd(fsp1, fsp2: stp): boolean;
  begin
    intcrd := false;
    { any two of the integer types, that are not the same one }
    if numt(fsp1) and numt(fsp2) then intcrd := basetype(fsp1) <> basetype(fsp2)
  end;

  { check real }
  function realt(fsp: stp): boolean;
  begin realt := false;
    if fsp <> nil then
      if (fsp = realptr) or (fsp = srealptr) or (fsp = lrealptr) then
        realt := true
  end;

  { check two real types that are not the same one. These are given to each
    other by conversion. }
  function rlmix(fsp1, fsp2: stp): boolean;
  begin rlmix := false;
    if realt(fsp1) and realt(fsp2) then rlmix := fsp1 <> fsp2
  end;

  { find the order of a real type: sreal, real, then lreal }
  function rlord(fsp: stp): integer;
  begin
    if fsp = srealptr then rlord := 1
    else if fsp = lrealptr then rlord := 3
    else rlord := 2
  end;

  { find the type indicator of a comparison of a real type. 'S' and 'L' are
    written as 'rs' and 'rl'. }
  function rltypind(fsp: stp): char;
  begin
    if fsp = srealptr then rltypind := 'S'
    else if fsp = lrealptr then rltypind := 'L'
    else rltypind := 'r'
  end;

  { find the size of a function result as it is held. The result of an
    sreal function is held as a real, as it is on the stack. }
  function frssize(fsp: stp): addrrange;
  begin
    if fsp = srealptr then frssize := realsize else frssize := fsp^.size
  end;

  { the type test for character includes very broad definitions of char,
    including packed character arrays of 1 length, and even packed character
    array containers, because they could be length 1 }
  function chart(fsp: stp): boolean;
    var t: stp; fmin, fmax: integer;
  begin chart := false;
    if fsp <> nil then begin
      t := basetype(fsp);
      if t = charptr then chart := true
      else if t <> nil then begin
        if (t^.form = arrays) and t^.packing then begin
          if (t^.inxtype = nil) and (t^.size = 1) then chart := true
          else if chart(t^.aeltype) and intt(t^.inxtype) then begin
            getbounds(t^.inxtype,fmin,fmax);
            if (fmin = 1) and (fmax = 1) then chart := true
          end
        end else if (t^.form = arrayc) and t^.packing then begin
          if chart(t^.abstype) then chart := true
        end
      end
    end
  end;

  { check boolean }
  function bolt(fsp: stp): boolean;
    var t: stp;
  begin bolt := false;
    if fsp <> nil then begin
      t := basetype(fsp);
      if t = boolptr then bolt := true
    end
  end;

  function stringt(fsp: stp) : boolean;
  var fmin, fmax: integer;
  begin stringt := false;
    if fsp <> nil then
      if (fsp^.form = arrays) or (fsp^.form = arrayc) then
        if fsp^.packing then begin
        if fsp^.form = arrays then begin
          { if the index is nil, either the array is a string constant or the
            index type was in error. Either way, we call it a string }
          if fsp^.inxtype = nil then stringt := true
          else begin 
            { common string must pass test of 1..N where N>1 }
            getbounds(fsp^.inxtype,fmin,fmax);
            stringt := (fsp^.aeltype = charptr) and (fmin = 1) and (fmax > 1)
          end
        end else stringt := fsp^.abstype = charptr
      end
  end (*stringt*);

  { check array type, fixed or container }
  function arrayt(fsp: stp): boolean;
  begin
    if fsp = nil then arrayt := false
    else arrayt := (fsp^.form = arrays) or (fsp^.form = arrayc);
  end;

  { check set type }
  function sett(fsp: stp): boolean;
  begin
    if fsp = nil then sett := false
    else sett := fsp^.form = power
  end;

  { check structured type (set, array, record, file, etc.) }
  function structt(fsp: stp): boolean;
  begin
    if fsp = nil then structt := false
    else structt := fsp^.form >= power
  end;

  { check pointer type }
  function ptrt(fsp: stp): boolean;
  begin
    if fsp = nil then ptrt := false
    else ptrt := fsp^.form = pointer
  end;

  { check simple type }
  function simt(fsp: stp): boolean;
  begin
    if fsp = nil then simt := false
    else simt := (fsp^.form = scalar) or (fsp^.form = subrange)
  end;

  { check ordinal type }
  function ordt(fsp: stp): boolean;
  begin
    if fsp = nil then ordt := false
    else ordt := ((fsp^.form = scalar) or (fsp^.form = subrange)) and
                 not realt(fsp)
  end;

  { check file type }
  function filet(fsp: stp): boolean;
  begin
    if fsp = nil then filet := false
    else filet := fsp^.form = files
  end;

  { check complex pointer }
  function complext(fsp: stp): boolean;
  begin complext := false;
    if fsp <> nil then complext := fsp^.form = arrayc
  end;

  procedure lftjst(fl: integer);
  begin
    if (fl > 0) and prcode then write(prr, ' ':fl)
  end;

  { Write integer parameter to intermediate. Cardinals are written as the
    integer of the same pattern. The most negative integer, which is one of
    those, cannot be written as an integer, since it has no positive, and is
    written as the sign and the cardinal. }
  procedure wrtpar(a: integer);
  var f: boolean;
  begin
    f := false; if a < 0 then f := a+maxint < 0;
    if f then write(prr,'-',i2c(a):1) else write(prr,a:1)
  end;

  procedure par1(a: integer);
  begin
    if prcode then wrtpar(a); 
    lftjst(parfld-1-digits(a))
  end;

  procedure par2(a, b: integer);
  begin
    wrtpar(a); write(prr,' '); wrtpar(b); 
    lftjst(parfld-1-(digits(a)+digits(b)+1))
  end;

  { Find the size in bytes of a set whose highest member is the value given.
    A set is a string of bits from member 0 up, and is made of whole base
    sets of setsize bytes, each holding sethigh+1 members. }
  function setlen(max: integer): integer;
  var l: integer;
  begin
    l := setsize;
    if max > sethigh then l := (max div (sethigh+1)+1)*setsize;
    setlen := l
  end;

  procedure mesl(i: integer);
  begin topnew := topnew + i;
    if topnew < topmin then topmin := topnew;
    if toterr = 0 then
      if (topnew > 0) and prcode then error(500) { stack should never go positive }
  end;

  procedure mes(i: integer);
  begin mesl(cdx[i]) end;

  procedure mest(i: integer; fsp: stp);

    function mestn(fsp: stp): integer;
    var ss: integer;
    begin ss := 1;
      if fsp<>nil then
        with fsp^ do
          case form of
           scalar: if (fsp=intptr) or (fsp=crdptr) then ss := 1
                   else
                     if fsp=boolptr then ss := 3
                     else
                       if fsp=charptr then ss := 4
                       else
                         if scalkind = declared then ss := 1
                         else ss := 2;
           subrange: ss := mestn(rangetype);
           pointer,
           files,
           exceptf:  ss := 5;
           power,longs: ss := 6;
           records,arrays,arrayc: ss := 7;
           tagfld,variant: error(501)
          end;
      mestn := ss
    end;

  begin (*mest*)
    if (cdx[i] < 1) or (cdx[i] > 6) then error(502);
    mesl(cdxs[cdx[i]][mestn(fsp)]);
  end (*mest*);

  procedure gen0(fop: oprange);
  begin
    if prcode then 
      begin write(prr,mn[fop]:11); lftjst(5+parfld-1); intmsg(fop) end;
    ic := ic + 1; mes(fop)
  end (*gen0*) ;

  { Write one P-code-deck string character, escaped so the deck line stays all
    printable: a quote doubles (existing convention), a backslash (chr 92)
    doubles, and a control char (< ' ') becomes \$NN -- backslash, dollar, two
    lowercase hex digits. Keeping control chars out of the deck text is what
    stops a chr(13)/chr(10) in a string constant from truncating the line; the
    lca string readers in pgen and pint decode this exactly. fl tracks the
    emitted width for listing alignment. }
  procedure wresc(c: char; var fl: integer);
    procedure wrhd(b: integer);
    begin if b <= 9 then write(prr, chr(ord('0')+b))
          else write(prr, chr(ord('a')+b-10)) end;
  begin
    if c = '''' then begin write(prr, ''''''); fl := fl+2 end
    else if c = chr(92) then begin write(prr, chr(92), chr(92)); fl := fl+2 end
    else if c < ' ' then
      begin write(prr, chr(92), '$'); wrhd(ord(c) div 16); wrhd(ord(c) mod 16);
            fl := fl+4 end
    else begin write(prr, c:1); fl := fl+1 end
  end;

  procedure gen1s(fop: oprange; fp2: integer; symptr: ctp);
    var k, j: integer; p: strvsp; fl: integer;
  begin
    if prcode then
      begin write(prr,mn[fop]:11);
        if fop = 30 then
          begin write(prr,' ':5,sna[fp2]:4); fl := 4;
            mesl(pdx[fp2]);
          end
        else
          begin
            if fop = 38 then
               begin with cstptr[fp2]^ do begin p := sval; j := 1;
                   write(prr,' ':5,slgth:1,' '''); fl := digits(slgth)+2;
                   for k := 1 to lenpv(p) do begin
                     wresc(p^.str[j], fl);
                     j := j+1; if j > varsqt then begin
                       p := p^.next; j := 1
                     end
                   end
                 end;
                 write(prr,''''); fl := fl+1
               end
            else if fop = 42 then 
              begin write(prr,chr(fp2)); write(prr, ' ':4); fl := 0 end
            else if fop = 67 then 
              begin write(prr,' ':5, fp2:1); fl := digits(fp2) end
            else if fop = 105 then begin
              write(prr,' ':5); fl := 0; prtlabelc(fp2, fl)
            end else if fop = 32 then begin { rip uses label reference }
              write(prr,' ':5); fl := 0; prtlabelc(fp2, fl)
            end else if chkext(symptr) then begin
              write(prr,' ':5); fl := 0; prtflabelc(symptr, fl)
            end else if chkfix(symptr) then begin
              write(prr,' ':5); fl := 0; prtfxlabelc(symptr, fl)
            end else begin write(prr,' ':5, fp2:1); fl := digits(fp2) end;
            if fop = 42 then mes(0)
            else if fop = 71 then mesl(fp2)
            else mes(fop)
          end;
        lftjst(parfld-1-fl);
        if fop = 30 then 
          begin intmsgneol(fop); write(prr, ': '); spfmsg(fp2) end
        else intmsg(fop)
      end;
    ic := ic + 1
  end (*gen1s*) ;

  procedure gen1(fop: oprange; fp2: integer);
  begin
    gen1s(fop, fp2, nil)
  end;

  procedure gen2(fop: oprange; fp1,fp2: integer);
    var k : integer; dc: integer;
  begin
    if prcode then
      begin write(prr,mn[fop]:11);
        case fop of
          42: begin
            write(prr,chr(fp1),' ':4); par1(fp2);
            mes(0)
          end;
          45,50,54,56,74,62,63,81,82,96,97,102,104,109,112,115,116,117,124,128,
          129:
            begin
              write(prr,' ':5); par2(fp1, fp2);
              if fop = 116 then mesl(-fp2)
              else if fop = 117 then mesl(fp2-fp1)
              else mes(fop)
            end;
          47,48,49,52,53,55:
            begin
              if chr(fp1) = 'S' then write(prr,'rs')
              else if chr(fp1) = 'L' then write(prr,'rl')
              else write(prr,chr(fp1));
              if chr(fp1) = 'm' then begin write(prr,' ':4); par1(fp2) end
              { a set comparison carries the sizes of its operands }
              else if chr(fp1) = 's' then
                begin write(prr,' ':4); par2(setcl, setcr) end
              else if chr(fp1) in ['S','L'] then lftjst(3+parfld-1)
              else lftjst(4+parfld-1);
              case chr(fp1) of
                'i', 'u': mesl(cdxs[cdx[fop]][1]);
                'r', 'S', 'L': mesl(cdxs[cdx[fop]][2]);
                'b': mesl(cdxs[cdx[fop]][3]);
                'c': mesl(cdxs[cdx[fop]][4]);
                'a': mesl(cdxs[cdx[fop]][5]);
                's': mesl(cdxs[cdx[fop]][6]);
                'm': mesl(cdxs[cdx[fop]][7]);
                'v': mesl(cdxs[cdx[fop]][8]);
              end
            end;
          51:
            begin
              case fp1 of
                1: begin write(prr,'i',' ':4); par1(fp2);
                     mesl(cdxs[cdx[fop]][1])
                   end;
                2, 7, 8: begin
                     { 7 and 8 are the sreal and lreal forms }
                     if fp1 = 7 then write(prr,'rs',' ':3)
                     else if fp1 = 8 then write(prr,'rl',' ':3)
                     else write(prr,'r',' ':4);
                     with cstptr[fp2]^ do write(prr,rval:23); 
                     dc := 23; { gpc is constant folding this to an error }
                     if dc < parfld-1 then lftjst(parfld-dc-1);
                     mesl(cdxs[cdx[fop]][2]);
                   end;
                3: begin write(prr,'b',' ':4); par1(fp2);
                     mesl(cdxs[cdx[fop]][3])
                   end;
                4: begin write(prr,'n');
                     mesl(-ptrsize)
                   end;
                6: begin
                if chartp[chr(fp2)] = illegal then
                     { output illegal characters as numbers }
                     begin write(prr,'c',' ':4); par1(fp2) end
                   else
                     write(prr,'c',' ':4, '''',chr(fp2),'''');
                     lftjst(parfld-1-3);
                     mesl(cdxs[cdx[fop]][4])
                   end;
                5: begin write(prr,'s',' ':4);
                     if cstptr[fp2]^.cclass = pset then
                       wrtcset(cstptr[fp2],cstlen(cstptr[fp2]),dc)
                     else begin write(prr,'()'); dc := 2 end;
                     if dc < parfld-1 then lftjst(parfld-dc-1);
                     mesl(cdxs[cdx[fop]][6])
                   end
              end
            end
        end;
        intmsg(fop)
      end;
    ic := ic + 1
  end (*gen2*) ;

  procedure gentypindicator(fsp: stp);
  begin
    if (fsp <> nil) and prcode then
      with fsp^ do
        case form of
         { a cardinal is loaded, stored and so on as an integer, only
           the calculations on it differ }
         scalar: if (fsp=intptr) or (fsp=crdptr) then write(prr,'i')
                 else
                   if fsp=boolptr then write(prr,'b')
                   else
                     if fsp=charptr then write(prr,'c')
                     else
                       if scalkind = declared then begin
                         if fsp^.size = 1 then write(prr, 'x')
                         else write(prr,'i')
                       end else if fsp = srealptr then write(prr,'rs')
                       else if fsp = lrealptr then write(prr,'rl')
                       else write(prr,'r');
         subrange: if fsp^.size = 1 then write(prr, 'x')
                   else gentypindicator(rangetype);
         pointer,
         files,
         exceptf:  write(prr,'a');
         { a long is moved as a set is, by its address }
         power,longs: write(prr,'s');
         records,arrays,arrayc: write(prr,'m');
         tagfld,variant: error(503)
        end
  end (*typindicator*);

  procedure gen0t(fop: oprange; fsp: stp);
  begin
    if prcode then begin
      write(prr,mn[fop]:11); gentypindicator(fsp); 
      lftjst(4+parfld-1);
      intmsg(fop)
    end;
    ic := ic + 1; mest(fop, fsp)
  end (*gen0t*);

  { generate the cardinal form of an instruction, which is the instruction
    with the type indicator 'u' }
  procedure gen0u(fop: oprange);
  begin
    if prcode then begin
      write(prr,mn[fop]:11,'u');
      lftjst(4+parfld-1);
      intmsg(fop)
    end;
    ic := ic + 1; mes(fop)
  end (*gen0u*);

  { generate a saturated instruction, which is followed by the letter of its
    type, 'i' for integer or 'u' for cardinal }
  procedure gen0s(fop: oprange; c: char);
  begin
    if prcode then begin
      write(prr,mn[fop]:11,c);
      lftjst(4+parfld-1);
      intmsg(fop)
    end;
    ic := ic + 1; mes(fop)
  end (*gen0s*);

  { generate a real instruction in the form for the real type given, which
    is the instruction followed by 's' for sreal and 'l' for lreal }
  procedure genrl(fop: oprange; fsp: stp);
  begin
    if prcode then begin
      write(prr,mn[fop]:11);
      if fsp = srealptr then begin write(prr,'s'); lftjst(4+parfld-1) end
      else if fsp = lrealptr then begin write(prr,'l'); lftjst(4+parfld-1) end
      else lftjst(5+parfld-1);
      intmsg(fop)
    end;
    ic := ic + 1; mes(fop)
  end (*genrl*);

  { generate the cardinal form of an instruction with two parameters (the
    bounds check) }
  procedure gen2u(fop: oprange; fp1,fp2: integer);
  begin
    if prcode then begin
      write(prr,mn[fop]:11,'u',' ':4);
      par2(fp1, fp2); intmsg(fop)
    end;
    ic := ic + 1; mest(fop, intptr)
  end (*gen2u*);

  { generate an instruction with three parameters, which is a set operator
    with the sizes of its left and right operands and its result }
  procedure gen3(fop: oprange; fp1,fp2,fp3: integer);
  begin
    if prcode then begin
      write(prr,mn[fop]:11,' ':5);
      wrtpar(fp1); write(prr,' '); wrtpar(fp2); write(prr,' '); wrtpar(fp3);
      lftjst(parfld-1-(digits(fp1)+digits(fp2)+digits(fp3)+2));
      intmsg(fop)
    end;
    ic := ic + 1; mes(fop)
  end (*gen3*);

  { generate the bounds check of a set, with the bounds of the members
    allowed and the size of the set checked }
  procedure genchks(fp1,fp2,fp3: integer; fsp: stp);
  begin
    if prcode then begin
      write(prr,mn[45(*chk*)]:11,'s',' ':4);
      wrtpar(fp1); write(prr,' '); wrtpar(fp2); write(prr,' '); wrtpar(fp3);
      lftjst(parfld-1-(digits(fp1)+digits(fp2)+digits(fp3)+2));
      intmsg(45(*chk*))
    end;
    ic := ic + 1; mest(45(*chk*), fsp)
  end (*genchks*);

  procedure gen1ts(fop: oprange; fp2: integer; fsp: stp; symptr: ctp);
  var fl: integer;
  begin
    if prcode then begin
      write(prr,mn[fop]:11); gentypindicator(fsp); write(prr, ' ':4); fl := 0;
      if chkext(symptr) then prtflabelc(symptr, fl)
      else if chkfix(symptr) then prtfxlabelc(symptr, fl)
      else begin write(prr,fp2:1); fl := digits(fp2) end;
      lftjst(parfld-1-fl);
      intmsg(fop)
    end;
    ic := ic + 1; mest(fop, fsp)
  end (*gen1ts*);

  procedure gen1t(fop: oprange; fp2: integer; fsp: stp);
  begin
    gen1ts(fop, fp2, fsp, nil)
  end;

  procedure gen2t(fop: oprange; fp1,fp2: integer; fsp: stp);
  begin
    if prcode then begin
      write(prr,mn[fop]:11); gentypindicator(fsp); write(prr,' ':4); 
      par2(fp1, fp2); intmsg(fop)
    end;
    ic := ic + 1; mest(fop, fsp)
  end (*gen2t*);

  procedure genujpxjpcal(fop: oprange; fp2: integer);
  var fl: integer;
  begin
    if prcode then begin
      write(prr,mn[fop]:11, ' ':5); fl := 0;
      prtlabelc(fp2, fl); 
      lftjst(parfld-1-fl); 
      intmsg(fop) 
    end;
    ic := ic + 1; mes(fop)
  end (*genujpxjpcal*);

  procedure gencjp(fop: oprange; fp1,fp2,fp3: integer);
  var fl: integer;
  begin
    if prcode then begin
      write(prr,mn[fop]:11, ' ':5); fl := 0;
      write(prr, fp1:1,' ',fp2:1,' '); fl := fl+digits(fp1)+1+digits(fp2)+1;
      prtlabelc(fp3, fl);
      lftjst(parfld-1-fl);
      intmsg(fop)
    end;
    ic := ic + 1; mes(fop)
  end (*gencjp*);

  procedure genipj(fop: oprange; fp1, fp2: integer);
  var fl: integer;
  begin
    if prcode then begin
      write(prr,mn[fop]:11,' ':5); fl := 0;
      write(prr, fp1:1,' '); fl := fl+digits(fp1); prtlabelc(fp2, fl);
      lftjst(parfld-1-fl); intmsg(fop) 
    end;
    ic := ic + 1; mes(fop)
  end (*genipj*);

  procedure gencupcuf(fop: oprange; fp1,fp2: integer; fcp: ctp);
  var fl: integer; sizalg: addrrange;
  begin
    if prcode then
      begin
        write(prr,mn[fop]:11, ' ':5); fl := 0;
        if chkext(fcp) then begin
          prtflabelc(fcp, fl);
          write(prr, '@'); { this keeps the user from aliasing it }
          if fcp^.klass = proc then write(prr, 'p') else write(prr, 'f');
          fl := fl+2;
          if fcp^.pflist <> nil then begin
            write(prr, '_'); fl := fl+1;
            prtpartypc(fcp, fl)
          end
        end else prtlabelc(fp2, fl);
        if fcp <> nil then begin
          write(prr, ' ', fcp^.pfnum:1); fl := fl+1+digits(fcp^.pfnum);
          if fop = 122(*cuf*) then if fcp <> nil then if fcp^.idtype <> nil then
            begin write(prr, ' ');
              if realt(fcp^.idtype) then write(prr, '1')
              else if structt(fcp^.idtype) then write(prr, '3')
              else write(prr, '0');
              sizalg := frssize(fcp^.idtype); alignau(stackal, sizalg);
              write(prr, ' ', frssize(fcp^.idtype):1, ' ', sizalg:1);
              fl := fl+2+1+digits(frssize(fcp^.idtype))+1+digits(sizalg)
            end
        end else begin write(prr, ' 0'); fl := fl+1 end;
        lftjst(parfld-1-fl);
        intmsg(fop);
        mesl(fp1)
      end;
    ic := ic + 1
  end;

  procedure gencipcif(fop: oprange; fcp: ctp);
  var fl: integer; sizalg: addrrange;
  begin
    if prcode then begin
      write(prr,mn[fop]:11,' ':4); fl := 0;
      if fcp <> nil then begin
        write(prr, ' ', fcp^.pfnum:1); fl := fl+digits(fcp^.pfnum);
        if fop = 123(*cif*) then
          begin write(prr, ' ');
            if realt(fcp^.idtype) then write(prr, '1')
            else if structt(fcp^.idtype) then write(prr, '3')
            else write(prr, '0');
            sizalg := frssize(fcp^.idtype); alignau(stackal, sizalg);
            write(prr, ' ', frssize(fcp^.idtype):1, ' ', sizalg:1);
            fl := fl+2+1+digits(frssize(fcp^.idtype))+1+digits(sizalg) 
          end
      end;
      lftjst(parfld-1-fl);
      intmsg(fop)
    end;
    ic := ic + 1; mes(123(*cif*))
  end (*gen0*) ;

  procedure gencuvcvf(fop: oprange; fp1,fp2: integer; fcp, fcp2: ctp);
  var fl: integer; sizalg: addrrange;
  begin
    if prcode then begin
      write(prr,mn[fop]:11,' ':5); fl := 0;
      if fcp <> nil then begin
        if chkext(fcp2) then prtflabelc(fcp2, fl)
        else begin write(prr,fp2:1); fl := digits(fp2) end;
        write(prr, ' ', fcp^.pfnum:1); fl := fl+digits(fcp^.pfnum);
        if fop = 125(*cvf*) then
          begin write(prr, ' ');
            if realt(fcp^.idtype) then write(prr, '1')
            else if structt(fcp^.idtype) then write(prr, '3')
            else write(prr, '0');
            sizalg := frssize(fcp^.idtype); alignau(stackal, sizalg);
            write(prr, ' ', frssize(fcp^.idtype):1, ' ', sizalg:1);
            fl := fl+2+1+digits(frssize(fcp^.idtype))+1+digits(sizalg) 
          end;
        lftjst(parfld-1-fl);
        intmsg(fop);
        mesl(fp1)
      end
    end;
    ic := ic + 1
  end;

  procedure genlpa(fp1,fp2: integer);
  var fl: integer;
  begin
    if prcode then
      begin
        write(prr,mn[68(*lpa*)]:11,' ':5, fp2:1, ' '); fl := digits(fp2)+1;
        prtlabelc(fp1, fl); 
        lftjst(parfld-1-fl);
        intmsg(68(*lpa*));
      end;
    ic := ic + 1; mes(68)
  end (*genlpa*);

  procedure gensuv(fp1, fp2: integer; sym: ctp);
  var fl: integer;
  begin
    if prcode then begin
      write(prr,mn[92(*suv*)]:11, ' ':5); fl := 0;
      prtlabelc(fp1, fl);
      if chkext(sym) then
        begin write(prr, ' '); fl := fl+1; prtflabelc(sym, fl) end
      else begin write(prr, ' ', fp2:1); fl := fl+digits(fp2)+1 end;
      lftjst(parfld-1-fl);
      intmsg(92(*suv*))
    end;
    ic := ic + 1; mes(92)
  end;

  procedure genctaivtcvb(fop: oprange; fp1,fp2,fp3: integer; fsp: stp);
  var fl: integer;
  begin if fp3 < 0 then error(511);
    if prcode then
      begin write(prr,mn[fop]:11); fl := 0;
        if fop <> 81(*cta*) then 
          begin gentypindicator(fsp); write(prr,' ':4) end else write(prr, ' ':5);
        write(prr,fp1:1,' ',fp2:1,' '); fl := fl+digits(fp1)+1+digits(fp2)+1;
        prtlabelc(fp3, fl); 
        lftjst(parfld-1-fl);
        intmsg(fop); 
        mes(fop);
      end;
    ic := ic + 1
  end (*genctaivtcvb*);

  procedure gensfr(lb: integer);
  var fl: integer;
  begin
    if prcode then begin
      write(prr,mn[121(*sfr*)]:11, ' ':5); fl := 0;
      prtlabelc(lb, fl); 
      lftjst(parfld-1-fl);
      intmsg(121(*sfr*))
    end
  end;

  procedure genmst(lev: levrange; fp1,fp2: integer);
  var fl: integer;
  begin
    if prcode then begin
      write(prr,mn[41(*mst*)]:11, ' ':5); fl := 0;
      write(prr, lev:1, ' '); fl := fl+digits(lev)+1;
      prtlabelc(fp1, fl); write(prr, ' '); fl := fl+1; prtlabelc(fp2, fl);
      lftjst(parfld-1-fl);
      intmsg(41(*mst*))
    end
  end;

  procedure gensca(c: char);
    var fl: integer;
  begin
    if prcode then begin
      write(prr,mn[(*lca*)38]:11, ' ':5);
      write(prr,'1 '''); fl := 3;
      wresc(c, fl);
      write(prr,''''); fl := fl+1;
      lftjst(parfld-1-fl);
      intmsg((*lca*)38);
      mes(38)
    end
   end;

  function comptypes(fsp1,fsp2: stp) : boolean; forward;

  { check structure is, or contains, a file }
  function filecomponent(fsp: stp): boolean;
  var f: boolean;
    { tour identifier tree }
    function filecomponentre(lcp: ctp): boolean;
    var f: boolean;
    begin
      f := false; { set not file by default }
      if lcp <> nil then with lcp^ do begin
        if filecomponent(idtype) then f := true;
        if filecomponentre(llink) then f := true;
        if filecomponentre(rlink) then f := true
      end;
      filecomponentre := f
    end;
  begin
    f := false; { set not a file by default }
    if fsp <> nil then with fsp^ do case form of
      scalar:   ;
      subrange: ;
      pointer:  ;
      power:    ;
      longs:    ;
      arrays:   if filecomponent(aeltype) then f := true;
      arrayc:   if filecomponent(abstype) then f := true;
      records:  if filecomponentre(fstfld) then f := true;
      files:    f := true;
      tagfld:   ;
      variant:  ;
      exceptf:  ;
    end;
    filecomponent := f
  end;

  function comptypes(fsp1,fsp2: stp) : boolean;
    (*decide whether structures pointed at by fsp1 and fsp2 are compatible*)
    var ty1, ty2: stp;
  begin
    comptypes := false; { set default is false }
    { remove any subranges }
    fsp1 := basetype(fsp1);
    fsp2 := basetype(fsp2);
    { Check equal. Aliases of the same type will also be equal. }
    if fsp1 = fsp2 then comptypes := true
    else
      if (fsp1 <> nil) and (fsp2 <> nil) then
        { if the structure forms are the same, or they are both array types }
        if (fsp1^.form = fsp2^.form) or (arrayt(fsp1) and arrayt(fsp2)) then
          case fsp1^.form of
            scalar: ;
            longs: ; { the long types are only compatible with themselves }
            { Subranges are compatible if either type is a subrange of the
              other, or if the base type is the same. }
            subrange: ; { done above }
            { Sets are compatible if they have the same base types and packed/
              unpacked status, or one of them is the empty set. The empty set
              is indicated by a nil base type, which is identical to a base
              type in error. Either way, we treat them as compatible.

              Set types created for set constants have a flag that disables
              packing matches. This is because set constants can be packed or
              unpacked by context. }
            power: comptypes := (comptypes(fsp1^.elset, fsp2^.elset) and
                                  ((fsp1^.packing = fsp2^.packing) or
                                   not fsp1^.matchpack or
                                   not fsp2^.matchpack)) or
                                (fsp1^.elset = nil) or (fsp2^.elset = nil);
            { Arrays are compatible if they are string types and equal in size,
              or are one or both containers, equally packed, and with equal
              base types }
            arrays,
            arrayc: begin
              if ((fsp1^.form = arrayc) or (fsp2^.form = arrayc)) and
                 (fsp1^.packing = fsp2^.packing) then begin
                { one or both are containers and have same packing status }
                if fsp1^.form = arrays then ty1 := fsp1^.aeltype
                else ty1 := fsp1^.abstype;
                if fsp2^.form = arrays then ty2 := fsp2^.aeltype
                else ty2 := fsp2^.abstype;
                { compatible if bases are compatible }
                comptypes := comptypes(ty1, ty2)
              end else
                { note containers have no size to compare, but will test as
                  compatible arrays before this string test is applied }
                comptypes := stringt(fsp1) and stringt(fsp2) and
                             (fsp1^.size = fsp2^.size );
            end;
            { Pointers, must either be the same type or aliases of the same
              type, or one must be nil. The nil pointer is indicated by a nil
              base type, which is identical to a base type in error. Either
              way, we treat them as compatible. }
            pointer: comptypes := (fsp1^.eltype = nil) or (fsp2^.eltype = nil);
            { records and files must either be the same type or aliases of the
              same type }
            records: ;
            files:
          end (*case*)
        else (*fsp1^.form <> fsp2^.form*)
          { subranges of a base type match the base type }
          if fsp1^.form = subrange then
            comptypes := fsp1^.rangetype = fsp2
          else
            if fsp2^.form = subrange then
              comptypes := fsp1 = fsp2^.rangetype
            else comptypes := false
      else comptypes := true { one of the types is in error }
  end (*comptypes*) ;

  function cmpparlst(pla, plb: ctp): boolean; forward;

  { compare two parameters }
  function cmppar(pa, pb: ctp): boolean;
  begin cmppar := false;
    if (pa <> nil) and (pb <> nil) then
      if (pa^.klass in [proc,func]) or (pb^.klass in [proc,func]) then begin
        if cmpparlst(pa^.pflist, pb^.pflist)
          then cmppar := comptypes(pa^.idtype,pb^.idtype)
      end else cmppar := comptypes(pa^.idtype,pb^.idtype)
  end;

  { compare parameter lists }
  function cmpparlst(pla, plb: ctp): boolean;
  begin cmpparlst := true;
    while (pla <> nil) and (plb <> nil) do begin
      if not cmppar(pla,plb) then cmpparlst := false;
      pla := pla^.next; plb := plb^.next
    end;
    if (pla <> nil) or (plb <> nil) then cmpparlst := false
  end;

  procedure skip(fsys: setofsys);
  (*skip input string until relevant symbol found*)
  begin
    if not eofinp then
      begin while not(sy in fsys) and (not eofinp) do insymbol;
        if not (sy in fsys) then insymbol
      end
  end (*skip*) ;

  { output fixed array template }
  procedure arrtmp(sp: stp);
  var tp: stp; lc: integer; l, h: integer;
  begin
    if sp <> nil then begin
      { check fixed array type }
      if sp^.form = arrays then begin
        { count levels }
        lc := 0;
        tp := sp; while tp <> nil do
          if tp^.form = arrays then begin lc := lc+1; tp := tp^.aeltype end
          else tp := nil;
        write(prr, 't',' ':7);
        genlabel(sp^.tmpl); prtlabelu(sp^.tmpl);
        write(prr, ' ', lc:1);
        while sp <> nil do
          if sp^.form = arrays then begin getbounds(sp^.inxtype, l, h);
            write(prr, ' ', h-l+1:1); lc := lc+1; sp := sp^.aeltype
          end else sp := nil;
        writeln(prr)
      end
    end
  end;

  procedure constexpr(fsys: setofsys; var fsp: stp; var fvalu: valu); forward;

  { find real value of integer or cardinal constant }
  function cstrel(fsp: stp; var fvalu: valu): real;
  begin
    if fsp = crdptr then cstrel := i2c(fvalu.ival) else cstrel := fvalu.ival
  end;

  { Reconcile an integer and a cardinal constant for a binary operator. An
    integer that is not negative joins the cardinal as a cardinal. A negative
    one makes the operation an integer one, and the cardinal must fit that. }
  procedure cstintcrd(var lsp: stp; var lv: valu; var fsp: stp;
                      var fvalu: valu);
  begin
    if (lsp = crdptr) and (fsp = intptr) then begin
      if fvalu.ival >= 0 then fsp := crdptr
      else begin
        if crdbig(lv.ival) then begin error(306); lv.ival := 0 end;
        lsp := intptr
      end
    end else if (lsp = intptr) and (fsp = crdptr) then begin
      if lv.ival >= 0 then lsp := crdptr
      else begin
        if crdbig(fvalu.ival) then begin error(306); fvalu.ival := 0 end;
        fsp := intptr
      end
    end
  end;

  procedure constfactor(fsys: setofsys; var fsp: stp; var fvalu: valu);
    var lsp: stp; lcp: ctp; lvp: csp; test: boolean; lv: valu; i: integer;
  begin lsp := nil; fvalu.intval := true; fvalu.ival := 0;
    if not(sy in constbegsys) then
      begin error(50); skip(fsys+constbegsys) end;
    if sy in constbegsys then
      begin
        if sy = lparent then begin chkstd;
          insymbol; constexpr(fsys+[rparent], fsp, fvalu);
          if sy = rparent then insymbol else error(4);
          lsp := fsp
        end else if sy = notsy then begin chkstd;
          insymbol; constfactor(fsys+[rparent], fsp, fvalu);
          if fsp = crdptr then
            fvalu.ival := c2i(i2c(crdmax)-i2c(fvalu.ival))
          else if (fsp <> intptr) and (fsp <> boolptr) then error(134)
          else if fvalu.ival < 0 then error(213)
          else fvalu.ival := bnot(fvalu.ival);
          { not boolean does not quite work here }
          if fsp = boolptr then fvalu.ival := band(fvalu.ival, 1);
          lsp := fsp
        end else if sy = stringconst then
          begin
            { note: this is a bit redundant since insymbol does this
              conversion }
            if lgth = 1 then lsp := charptr
            else
              begin
                new(lsp,arrays); pshstc(lsp);
                with lsp^ do
                  begin form := arrays; aeltype := charptr; inxtype := nil;
                    tmpl := -1; size := lgth*charsize; packing := true
                  end;
                arrtmp(lsp) { output fixed template }
              end;
            fvalu := val; insymbol
          end
        else if sy = lbrack then begin
          { set }
          insymbol;
          newset(lvp);
          if sy <> rbrack then repeat
            constexpr(fsys+[rbrack,comma,range], fsp, fvalu);
            if not fvalu.intval then
              begin error(134); fvalu.intval := true; fvalu.ival := setlow end;
            if sy = range then begin
              insymbol; lv := fvalu;
              constexpr(fsys+[rbrack,comma], fsp, fvalu);
              if not fvalu.intval then
                begin error(134); fvalu.intval := true; fvalu.ival := setlow end;
              if (lv.ival < setlow) or (fvalu.ival < setlow) then error(291)
              else setadd(lvp, lv.ival, fvalu.ival)
            end else begin
              if fvalu.ival < setlow then error(291)
              else setadd(lvp, fvalu.ival, fvalu.ival)
            end;
            test := sy <> comma;
            if not test then insymbol
          until test;
          if sy = rbrack then insymbol else error(12);
          fvalu.intval := false; fvalu.valp := lvp;
          new(lsp,power); pshstc(lsp);
            with lsp^ do 
              begin form:=power; elset:=nil; size:=cstlen(lvp);
                    packing := false; matchpack := false end;
        end else
          begin
            if sy = ident then
              begin searchid([konst],lcp);
                with lcp^ do
                  begin lsp := idtype; fvalu := values end;
                insymbol;
              end
            else
              if sy = intconst then
                begin
                  { a number above maxint is a cardinal, and one above that
                    a long cardinal }
                  if not val.intval then lsp := lcrdptr
                  else if crdbig(val.ival) then lsp := crdptr
                  else lsp := intptr;
                  fvalu := val; insymbol
                end
              else
                if sy = realconst then
                  begin lsp := realptr; fvalu := val; insymbol end
                else
                  begin error(106); skip(fsys) end
          end;
        if not (sy in fsys) then
          begin error(6); skip(fsys) end
        end;
    { a constant expression is real for any of the real types }
    if realt(lsp) then lsp := realptr;
    fsp := lsp
  end (*constfactor*) ;

  procedure constterm(fsys: setofsys; var fsp: stp; var fvalu: valu);
  var lvp: csp; lv: valu; lop: operatort; lsp: stp; lc, rc: cardinal;
      ovf: boolean;
  begin
    constfactor(fsys+[mulop], fsp, fvalu);
    while (sy = mulop) and (op in [mul,rdiv,idiv,imod,andop,smul]) do begin
      chkstd; lv := fvalu; lsp := fsp; lop := op; insymbol;
      constfactor(fsys+[mulop], fsp, fvalu);
      lvp := nil;
      if ((lop in [mul,minus]) and ((lsp = realptr) or (fsp = realptr))) or
         (lop = rdiv) then
        begin new(lvp,reel); pshcst(lvp); lvp^.cclass := reel end;
      cstintcrd(lsp, lv, fsp, fvalu); { reconcile integer and cardinal }
      if (lsp = crdptr) and (fsp = crdptr) then begin
        { cardinal operators }
        lc := i2c(lv.ival); rc := i2c(fvalu.ival);
        case lop of { operator }
          { * } mul: begin
                       if (lc <> 0) and (rc <> 0) then
                         if lc > i2c(crdmax) div rc then
                           begin error(306); lc := 0 end;
                       fvalu.ival := c2i(lc*rc)
                     end;
          { /* } smul: begin
                        ovf := false;
                        if (lc <> 0) and (rc <> 0) then
                          ovf := lc > i2c(crdmax) div rc;
                        if ovf then fvalu.ival := crdmax
                        else fvalu.ival := c2i(lc*rc)
                      end;
          { / } rdiv: lvp^.rval := cstrel(lsp, lv)/cstrel(fsp, fvalu);
          { div } idiv: if rc = 0 then error(300)
                        else fvalu.ival := c2i(lc div rc);
          { mod } imod: if rc = 0 then error(300)
                        else fvalu.ival := c2i(lc mod rc);
          { and } andop: fvalu.ival := c2i(lc and rc)
        end
      end else case lop of { operator }
        { /* } smul: if (lsp = intptr) and (fsp = intptr) then begin
                      ovf := false;
                      if (lv.ival <> 0) and (fvalu.ival <> 0) then
                        ovf := abs(lv.ival) > pmmaxint div abs(fvalu.ival);
                      if ovf then begin
                        if (lv.ival < 0) = (fvalu.ival < 0) then
                          fvalu.ival := pmmaxint
                        else fvalu.ival := -pmmaxint-1
                      end else fvalu.ival := lv.ival*fvalu.ival
                    end else error(134);
        { * } mul: if (lsp = intptr) and (fsp = intptr) then begin
                     ovf := false;
                     if (lv.ival <> 0) and (fvalu.ival <> 0) then
                       ovf := abs(lv.ival) > pmmaxint div abs(fvalu.ival);
                     if ovf then begin error(306); fvalu.ival := 0 end
                     else fvalu.ival := lv.ival*fvalu.ival
                    end else if (lsp = realptr) and (fsp = realptr) then
                      lvp^.rval := lv.valp^.rval*fvalu.valp^.rval
                    else if (lsp = realptr) and ((fsp = intptr) or
                                                 (fsp = crdptr)) then
                      lvp^.rval := lv.valp^.rval*cstrel(fsp, fvalu)
                    else if ((lsp = intptr) or (lsp = crdptr)) and
                            (fsp = realptr) then
                      lvp^.rval := cstrel(lsp, lv)*fvalu.valp^.rval
                    else error(134);
        { / } rdiv: if (lsp = intptr) and (fsp = intptr) then
                       lvp^.rval := lv.ival/fvalu.ival
                     else if (lsp = realptr) and (fsp = realptr) then
                       lvp^.rval := lv.valp^.rval/fvalu.valp^.rval
                     else if (lsp = realptr) and ((fsp = intptr) or
                                                  (fsp = crdptr)) then
                       lvp^.rval := lv.valp^.rval/cstrel(fsp, fvalu)
                     else if ((lsp = intptr) or (lsp = crdptr)) and
                             (fsp = realptr) then
                       lvp^.rval := cstrel(lsp, lv)/fvalu.valp^.rval
                     else error(134);
        { div } idiv: if (lsp = intptr) and (fsp = intptr) then
                       fvalu.ival := lv.ival div fvalu.ival
                     else error(134);
        { mod } imod: if (lsp = intptr) and (fsp = intptr) then
                       fvalu.ival := lv.ival mod fvalu.ival
                     else error(134);
        { and } andop: if ((lsp = intptr) and (fsp = intptr)) or
                         ((lsp = boolptr) and (fsp = boolptr)) then
                       if (lv.ival < 0) or (fvalu.ival < 0) then error(213)
                       else fvalu.ival := band(lv.ival, fvalu.ival)
                     else error(134);
      end;
      if lvp <> nil then 
         begin fvalu.intval := false; fvalu.valp := lvp end; { place result }
      { mixed types or / = real }
      if (lsp = realptr) or (lop = rdiv) then fsp := realptr
    end
  end (*constterm*) ;

  procedure constexpr(fsys: setofsys; var fsp: stp; var fvalu: valu);
  var sign: (none,pos,neg); lvp,svp: csp; lv: valu; lop: operatort; lsp: stp;
      lc, rc: cardinal; ovf: boolean;
  begin sign := none; svp := nil;
    if (sy = addop) and (op in [plus,minus]) then
              begin if op = plus then sign := pos else sign := neg;
                insymbol
              end;
    constterm(fsys+[addop], fsp, fvalu);
    if sign > none then begin { apply sign to number }
      if (fsp <> intptr) and (fsp <> crdptr) and (fsp <> realptr) and
         not lngt(fsp) then error(106);
      if sign = neg then { must flip sign }
        if lngt(fsp) then begin
          { the negative of a long is a long integer, which it must fit }
          if (fsp = lcrdptr) and (fvalu.valp^.lhi < 0) then error(306);
          new(lvp,lint); pshcst(lvp); lvp^.cclass := lint;
          lvp^.llo := patinc(patnot(fvalu.valp^.llo));
          lvp^.lhi := patnot(fvalu.valp^.lhi);
          if lvp^.llo = 0 then lvp^.lhi := patinc(lvp^.lhi);
          fvalu.valp := lvp; fsp := lintptr
        end else if fsp = crdptr then begin
          { the negative of a cardinal is an integer, which it must fit }
          if crdbig(fvalu.ival) then begin error(306); fvalu.ival := 0 end;
          fvalu.ival := -fvalu.ival; fsp := intptr
        end else if fsp = intptr then fvalu.ival := -fvalu.ival
        else if fsp = realptr then begin new(lvp,reel); pshcst(lvp);
          lvp^.cclass := reel; lvp^.rval := -fvalu.valp^.rval;
          fvalu.valp := lvp; svp := lvp;
        end else begin fvalu.intval := true; fvalu.ival := 0 end
    end;
    while (sy = addop) and (op in [plus,minus,orop,xorop,splus,sminus]) do begin
      chkstd; lv := fvalu; lsp := fsp; lop := op; insymbol;
      constterm(fsys+[addop], fsp, fvalu);
      lvp := nil;
      if (lop in [plus,minus]) and ((lsp = realptr) or (fsp = realptr)) then
        begin new(lvp,reel); pshcst(lvp); lvp^.cclass := reel end;
      cstintcrd(lsp, lv, fsp, fvalu); { reconcile integer and cardinal }
      if (lsp = crdptr) and (fsp = crdptr) then begin
        { cardinal operators }
        lc := i2c(lv.ival); rc := i2c(fvalu.ival);
        case lop of { operator }
          { + } plus: begin
                        if lc > i2c(crdmax)-rc then
                          begin error(306); lc := 0; rc := 0 end;
                        fvalu.ival := c2i(lc+rc)
                      end;
          { - } minus: begin
                         if rc > lc then begin error(306); rc := lc end;
                         fvalu.ival := c2i(lc-rc)
                       end;
          { /+ } splus: if lc > i2c(crdmax)-rc then fvalu.ival := crdmax
                        else fvalu.ival := c2i(lc+rc);
          { /- } sminus: if rc > lc then fvalu.ival := 0
                         else fvalu.ival := c2i(lc-rc);
          { or } orop: fvalu.ival := c2i(lc or rc);
          { xor } xorop: fvalu.ival := c2i(lc xor rc)
        end
      end else case lop of { operator }
        { /+ } splus: if (lsp = intptr) and (fsp = intptr) then begin
                        ovf := false;
                        if (lv.ival<0) = (fvalu.ival<0) then
                          ovf := pmmaxint-abs(lv.ival) < abs(fvalu.ival);
                        if ovf then begin
                          if lv.ival < 0 then fvalu.ival := -pmmaxint-1
                          else fvalu.ival := pmmaxint
                        end else fvalu.ival := lv.ival+fvalu.ival
                      end else error(134);
        { /- } sminus: if (lsp = intptr) and (fsp = intptr) then begin
                         ovf := false;
                         if (lv.ival<0) <> (fvalu.ival<0) then
                           ovf := pmmaxint-abs(lv.ival) < abs(fvalu.ival);
                         if ovf then begin
                           if lv.ival < 0 then fvalu.ival := -pmmaxint-1
                           else fvalu.ival := pmmaxint
                         end else fvalu.ival := lv.ival-fvalu.ival
                       end else error(134);
        { + } plus: if (lsp = intptr) and (fsp = intptr) then begin
                      ovf := false;
                      if (lv.ival<0) = (fvalu.ival<0) then
                        ovf := pmmaxint-abs(lv.ival) < abs(fvalu.ival);
                      if ovf then begin error(306); fvalu.ival := 0 end
                      else fvalu.ival := lv.ival+fvalu.ival
                    end else if (lsp = realptr) and (fsp = realptr) then
                      lvp^.rval := lv.valp^.rval+fvalu.valp^.rval
                    else if (lsp = realptr) and ((fsp = intptr) or
                                                 (fsp = crdptr)) then
                      lvp^.rval := lv.valp^.rval+cstrel(fsp, fvalu)
                    else if ((lsp = intptr) or (lsp = crdptr)) and
                            (fsp = realptr) then
                      lvp^.rval := cstrel(lsp, lv)+fvalu.valp^.rval
                    else error(134);
        { - } minus: if (lsp = intptr) and (fsp = intptr) then begin
                       ovf := false;
                       if (lv.ival<0) <> (fvalu.ival<0) then
                         ovf := pmmaxint-abs(lv.ival) < abs(fvalu.ival);
                       if ovf then begin error(306); fvalu.ival := 0 end
                       else fvalu.ival := lv.ival-fvalu.ival
                     end else if (lsp = realptr) and (fsp = realptr) then
                       lvp^.rval := lv.valp^.rval-fvalu.valp^.rval
                    else if (lsp = realptr) and ((fsp = intptr) or
                                                 (fsp = crdptr)) then
                      lvp^.rval := lv.valp^.rval-cstrel(fsp, fvalu)
                    else if ((lsp = intptr) or (lsp = crdptr)) and
                            (fsp = realptr) then
                      lvp^.rval := cstrel(lsp, lv)-fvalu.valp^.rval
                     else error(134);
        { or } orop: if ((lsp = intptr) and (fsp = intptr)) or
                         ((lsp = boolptr) and (fsp = boolptr)) then
                       if (lv.ival < 0) or (fvalu.ival < 0) then error(213)
                       else fvalu.ival := bor(lv.ival, fvalu.ival)
                     else error(134);
        { xor } xorop: if ((lsp = intptr) and (fsp = intptr)) or
                         ((lsp = boolptr) and (fsp = boolptr)) then
                       if (lv.ival < 0) or (fvalu.ival < 0) then error(213)
                       else fvalu.ival := bxor(lv.ival, fvalu.ival)
                     else error(134)
      end;
      { if left negated, recycle it just once }
      if svp <> nil then begin putcst(svp); svp := nil end;
      if lvp <> nil then fvalu.valp := lvp; { place result }
      if lsp = realptr then fsp := realptr { mixed types = real }
    end
  end (*constexpr*) ;

  procedure checkbnds(fsp: stp);
    var lmin,lmax,ssz: integer;
        fsp2: stp;
  begin
    if fsp <> nil then begin
      { if set use the base type for the check }
      fsp2 := fsp;
      if fsp^.form = power then fsp := fsp^.elset;
      if fsp <> nil then
        if (fsp <> intptr) and (fsp <> crdptr) then
          if not realt(fsp) then
            if fsp^.form <= subrange then
              begin
                getbounds(fsp,lmin,lmax);
                { the bounds of a subrange of cardinal are cardinals, and
                  are checked as such }
                if crdt(fsp) then gen2u(45(*chk*),lmin,lmax)
                else if fsp2^.form = power then begin
                  { the set checked is the one in gattr, which can be longer
                    or shorter than the set it goes to }
                  ssz := fsp2^.size;
                  if gattr.typtr <> nil then
                    if gattr.typtr^.form = power then ssz := gattr.typtr^.size;
                  genchks(lmin,lmax,ssz,fsp2)
                end else gen2t(45(*chk*),lmin,lmax,fsp2)
              end
    end
  end (*checkbnds*);

  { find number of containers }
  function containers(lsp: stp): integer;
  var cc: integer;
  begin cc := 0;
    while lsp <> nil do
      if lsp^.form = arrayc then begin lsp := lsp^.abstype; cc := cc+1 end
      else lsp := nil;
    containers := cc
  end;

  { Find if a type is a vector or a matrix, and give its dimensions: 1 for a
    vector, 2 for a matrix, and 0 for neither. A vector is a single dimension
    array, or container, of integers or reals, with an integer index that
    starts at 1. A matrix is the same of two dimensions, and if fixed the two
    are of equal length. See Pascaline 6.35. }
  function vecdim(fsp: stp): integer;
  var d, cc: integer; lmin, lmax, lmax2: integer; ep: stp;
  begin d := 0; ep := nil;
    if fsp <> nil then begin
      if fsp^.form = arrays then begin
        if fsp^.inxtype <> nil then if intt(fsp^.inxtype) then begin
          getbounds(fsp^.inxtype, lmin, lmax);
          if lmin = 1 then begin ep := fsp^.aeltype; d := 1 end
        end;
        if ep <> nil then if ep^.form = arrays then begin
          { second dimension }
          fsp := ep; ep := nil; d := 0;
          if fsp^.inxtype <> nil then if intt(fsp^.inxtype) then begin
            getbounds(fsp^.inxtype, lmin, lmax2);
            if (lmin = 1) and (lmax2 = lmax) then
              begin ep := fsp^.aeltype; d := 2 end
          end
        end
      end else if fsp^.form = arrayc then begin
        cc := containers(fsp);
        if cc = 1 then begin ep := fsp^.abstype; d := 1 end
        else if cc = 2 then begin
          ep := fsp^.abstype; if ep <> nil then ep := ep^.abstype; d := 2
        end
      end;
      if ep = nil then d := 0
      else if not (intt(ep) or crdt(ep) or lngt(ep) or realt(ep)) then d := 0
    end;
    vecdim := d
  end;

  { find base size of container or array series }
  function containerbase(lsp: stp): integer;
  var bp: stp;
  begin bp := nil;
    while lsp <> nil do
      if lsp^.form = arrayc then lsp := lsp^.abstype
      else if lsp^.form = arrays then lsp := lsp^.aeltype
      else begin bp := lsp; lsp := nil end;
    if bp = nil then containerbase := 0
    else containerbase := bp^.size
  end;

  procedure loadaddress; forward;

  procedure load;
  begin
    with gattr do
      if typtr <> nil then
        { a long is loaded as its address }
        if typtr^.form = longs then loadaddress else
        begin
          { find if the operand is an integer known not to be negative, which
            lets it join a cardinal without conversion. A cardinal constant
            that is not above maxint is the same thing, and is made that. }
          if kind = cst then begin
            if typtr = crdptr then
              begin if not crdbig(cval.ival) then typtr := intptr end;
            nneg := false;
            if typtr = intptr then nneg := cval.ival >= 0
          end else if kind = varbl then begin
            nneg := false;
            if typtr^.form = subrange then
              if basetype(typtr) = intptr then nneg := typtr^.min.ival >= 0
          end;
          case kind of
            cst: if (typtr^.form <= subrange) and (not realt(typtr)) then
                     if typtr = boolptr then gen2(51(*ldc*),3,cval.ival)
                     else
                       if typtr=charptr then
                         gen2(51(*ldc*),6,cval.ival)
                       else gen2(51(*ldc*),1,cval.ival)
                 else
                   if typtr = nilptr then gen2(51(*ldc*),4,0)
                   else
                     if cstptrix >= cstoccmax then error(254)
                     else
                       begin cstptrix := cstptrix + 1;
                         cstptr[cstptrix] := cval.valp;
                         if typtr = srealptr then
                           gen2(51(*ldc*),7,cstptrix)
                         else if typtr = lrealptr then
                           gen2(51(*ldc*),8,cstptrix)
                         else if realt(typtr) then
                           gen2(51(*ldc*),2,cstptrix)
                         else
                           gen2(51(*ldc*),5,cstptrix)
                       end;
            varbl: case access of
                     drct:   if vlevel<=1 then begin
                               if (chkext(symptr) or chkfix(symptr)) and
                                  (dplmt <> 0) then begin
                                 { labeled base with offset, need to change
                                   to address load with offset }
                                 if chkfix(symptr) then
                                   gen1s(114(*lto*),dplmt,symptr)
                                 else gen1s(37(*lao*),dplmt,symptr);
                                 gen1t(35(*ind*),dplmt,typtr);
                               end else begin
                                 if chkfix(symptr) then
                                   gen1ts(8(*ltc*),dplmt,typtr,symptr)
                                 else gen1ts(39(*ldo*),dplmt,typtr,symptr)
                               end
                             end else 
                               gen2t(54(*lod*),level-(level-vlevel),dplmt,
                                     typtr);
                     indrct: gen1t(35(*ind*),idplmt,typtr);
                     inxd:   error(400)
                   end;
            expr: ; { already loaded }
          end;
          kind := expr;
          { operand is loaded, and subranges are now normalized to their
            base type }
          typtr := basetype(typtr);
          symptr := nil { break variable association }
        end
  end (*load*) ;

  procedure gettmp(var a: stkoff; len: addrrange; auto: boolean);
  var p, fp: tmpptr;
  begin
    fp := nil; p := tmplst; alignau(stackal, len);
    while p <> nil do begin if not p^.occu and (p^.len = len) then fp := p; p := p^.next end;
    if fp = nil then begin
      if tmpfre <> nil then begin fp := tmpfre; tmpfre := tmpfre^.next end
      else new(fp); 
      fp^.next := tmplst; tmplst := fp;
      lc := lc-len; fp^.off := lc;
      fp^.len := len
    end;
    fp^.occu := true; 
    fp^.auto := auto;
    a := fp^.off;
    { uncomment for diagnostic }
    {
    writeln; writeln('gettmp: address: ', a:1, ' occu: ', fp^.occu, ' auto: ', fp^.auto)
    }
  end;

  procedure puttmp(a: stkoff);
  var p, fp: tmpptr;
  begin
    { uncomment for diagnostic }
    {
    writeln; writeln('puttmp: address: ', a:1);
    }
    fp := nil; p := tmplst;
    while p <> nil do begin if p^.off = a then fp := p; p := p^.next end;
    if fp = nil then error(518);
    fp^.occu := false
  end;

  procedure puttmps;
  var p: tmpptr;
  begin
    if tmplst <> nil then begin
      p := tmplst;
      while p^.next <> nil do p := p^.next;
      p^.next := tmpfre
    end else tmpfre := tmplst;
    tmplst := nil
  end;

  procedure clrtmp;
  var p: tmpptr;
  begin
    p := tmplst;
    while p <> nil do 
      begin if p^.auto then p^.occu := false; 
            p := p^.next 
      end
  end;

  { push the address of a new temporary for a long }
  procedure lngtmp;
  var tmpoff: stkoff;
  begin
    gettmp(tmpoff, intsize*2, true); gen2(50(*lda*),level,tmpoff)
  end;

  { Set gattr as a loaded long of the given type. A loaded long is its
    address on the stack, in the same way as a set. }
  procedure lngatr(fsp: stp);
  begin
    with gattr do begin
      typtr := fsp; symptr := nil; nneg := false; kind := varbl;
      packing := false; packcom := false; tagfield := false; ptrref := false;
      pickup := false; dblptr := false; access := indrct; idplmt := 0
    end
  end;

  { load a long constant from the two words of its pattern, into a
    temporary. Leaves the address of that. }
  procedure lngcst(lo, hi: integer);
  begin
    gen2(51(*ldc*),1,lo);
    if ((hi = 0) and (lo >= 0)) or ((hi = -1) and (lo < 0)) then
      begin lngtmp; gen0(155(*sxl*)) end { is the extension of the low word }
    else begin gen2(51(*ldc*),1,hi); lngtmp; gen0(164(*mkl*)) end
  end;

  procedure loadaddress;
  var tmpoff: stkoff; lsize: addrrange; lsp: stp; lnn: boolean;
  begin
    tmpoff := 0; { set no temp }
    with gattr do
      if typtr <> nil then
        begin
          case kind of
            cst:   if stringt(typtr) then
                     if cstptrix >= cstoccmax then error(254)
                     else
                       begin cstptrix := cstptrix + 1;
                         cstptr[cstptrix] := cval.valp;
                         gen1(38(*lca*),cstptrix)
                       end
                   else if sett(typtr) then
                     if cstptrix >= cstoccmax then error(254)
                     else
                       begin cstptrix := cstptrix + 1;
                         cstptr[cstptrix] := cval.valp;
                         gen2(51(*ldc*),5,cstptrix)
                       end
                   else if lngt(typtr) then begin
                     lsp := typtr; lnn := cval.valp^.lhi >= 0;
                     lngcst(cval.valp^.llo, cval.valp^.lhi);
                     lngatr(lsp);
                     { a long integer constant that is not negative joins a
                       long cardinal without conversion }
                     nneg := (lsp = lintptr) and lnn
                   end else error(403);
            varbl: case access of
                     drct:   if vlevel <= 1 then begin
                               if chkfix(symptr) then
                                 gen1s(114(*lto*),dplmt,symptr)
                               else gen1s(37(*lao*),dplmt,symptr);
                               { if there is an offset left in the address,
                                 apply it now. An imported (external) or fixed
                                 base is a link-time symbol that lao/lto emit
                                 without the offset, so a nonzero field offset
                                 must be added to the address here -- otherwise
                                 the address, and any store or var-parameter
                                 pass through it, lands on the base. }
                               if (chkext(symptr) or chkfix(symptr)) and
                                  (dplmt <> 0) then
                                  gen1t(34(*inc*),dplmt,nilptr);
                             end else gen2(50(*lda*),level-(level-vlevel),dplmt);
                     indrct: if idplmt <> 0 then
                               gen1t(34(*inc*),idplmt,nilptr);
                     inxd:   error(404)
                   end;
            expr:  begin
                     gettmp(tmpoff, typtr^.size, true); lsize := typtr^.size;
                     gen2(50(*lda*),level,tmpoff);
                     alignau(stackal,lsize);
                     gen2(128(*sfs*),typtr^.size,lsize);
                     mesl(lsize+ptrsize);
                     gen2(50(*lda*),level,tmpoff)
                   end;
          end;
          if typtr^.form = arrayc then if pickup then begin
            { it's a container, load a complex pointer based on that }
            if dblptr then gen0(111(*ldp*)) else begin
              gen0(98(*lcp*));
              { if level is at bottom, simplify the template }
              if containers(typtr) = 1 then gen0(108(*spc*))
            end
          end;
          kind := varbl; access := indrct; idplmt := tmpoff; packing := false;
          symptr := nil { break variable association }
        end
  end (*loadaddress*) ;

  procedure store(var fattr: attr);
    var lsize: addrrange;
  begin
    with fattr do
      if typtr <> nil then
        case access of
          drct:   if vlevel <= 1 then gen1ts(43(*sro*),dplmt,typtr,symptr)
                  { the result of an sreal function is held as a real }
                  else if frs and (typtr = srealptr) then
                    gen2t(56(*str*),level-(level-vlevel),dplmt,realptr)
                  else gen2t(56(*str*),level-(level-vlevel),dplmt,typtr);
          indrct: if idplmt <> 0 then error(401)
                  else if typtr^.form in [power,records,arrays] then begin
                    lsize := typtr^.size;
                    alignu(parmptr,lsize);
                    gen2t(26(*sto*),typtr^.size, lsize,typtr);
                    { gen2t already accounts for set sto via cdxs;
                      records/arrays need explicit adjustment }
                    if not sett(typtr) then mesl(adrsize+lsize)
                  end else
                    gen0t(26(*sto*),typtr);
          inxd:   error(402)
        end
  end (*store*) ;

  { convert loaded cardinal operand to integer. It is checked to lie in the
    integers. }
  procedure cvtint;
  begin
    if gattr.typtr = crdptr then begin
      if debug then gen2t(45(*chk*),0,pmmaxint,intptr);
      gattr.typtr := intptr; gattr.nneg := true
    end
  end;

  { convert loaded integer operand to cardinal. It is checked not to be
    negative, unless that is known. The check is the same one as for cardinal
    to integer, since a negative integer and a cardinal above maxint are the
    same patterns. }
  procedure cvtcrd;
  begin
    if gattr.typtr = intptr then begin
      if debug and not gattr.nneg then gen2t(45(*chk*),0,pmmaxint,intptr);
      gattr.typtr := crdptr
    end
  end;

  { Convert the loaded operand to the long type fsp. An integer or cardinal
    is extended to a temporary. Between the long types the pattern is the
    same, and is checked to lie in both. }
  procedure cvtlng(fsp: stp);
  begin
    if gattr.typtr <> nil then begin
      if gattr.typtr = intptr then begin
        if fsp = lcrdptr then begin
          { must not be negative, then it extends as a cardinal }
          if debug and not gattr.nneg then gen2t(45(*chk*),0,pmmaxint,intptr);
          lngtmp; gen0(156(*zxl*))
        end else begin lngtmp; gen0(155(*sxl*)) end;
        lngatr(fsp)
      end else if gattr.typtr = crdptr then
        begin lngtmp; gen0(156(*zxl*)); lngatr(fsp) end
      else if lngt(gattr.typtr) then begin
        if gattr.typtr <> fsp then begin
          if debug then gen0(161(*ltk*));
          gattr.typtr := fsp
        end
      end
    end
  end;

  { convert the loaded long operand to integer or cardinal, which is
    checked to hold it }
  procedure cvtshr(fsp: stp);
  begin
    if lngt(gattr.typtr) then begin
      if gattr.typtr = lintptr then
        begin if fsp = crdptr then gen0(158(*ltu*)) else gen0(157(*lti*)) end
      else
        begin if fsp = crdptr then gen0(160(*ktu*)) else gen0(159(*kti*)) end;
      gattr.typtr := fsp; gattr.kind := expr; gattr.nneg := false
    end
  end;

  { convert the loaded long operand to real }
  procedure cvtlrl;
  begin
    if lngt(gattr.typtr) then begin
      if gattr.typtr = lintptr then gen0(162(*fll*)) else gen0(163(*flk*));
      gattr.typtr := realptr; gattr.kind := expr; gattr.nneg := false
    end
  end;

  { Convert the loaded real operand to the real type given. All of the real
    types are held the same on the stack, as the real is. To widen does
    nothing there, and to narrow to sreal rounds the value to what an sreal
    holds. }
  procedure cvtrl(fsp: stp);
  begin
    if rlmix(fsp, gattr.typtr) then begin
      { bring it to real }
      if gattr.typtr = srealptr then genrl(165(*wdr*),srealptr)
      else if gattr.typtr = lrealptr then genrl(167(*nrr*),lrealptr);
      { and from real to the type }
      if fsp = srealptr then genrl(167(*nrr*),srealptr)
      else if fsp = lrealptr then genrl(165(*wdr*),lrealptr);
      gattr.typtr := fsp; gattr.kind := expr
    end
  end;

  { Widen the loaded real operand under the top of stack to the real type
    given. The operand is in lattr. }
  procedure cvtrlo(var lattr: attr; fsp: stp);
  begin
    if rlmix(fsp, lattr.typtr) then begin
      if lattr.typtr = srealptr then genrl(166(*wdo*),srealptr);
      if fsp = lrealptr then genrl(166(*wdo*),lrealptr);
      lattr.typtr := fsp
    end
  end;

  { Reconcile the operands of a binary operator where one or both is real.
    The left is in lattr and the right in gattr, and both are loaded. An
    integer is converted to the real type of the other operand, and a
    cardinal to real. Then the lesser of two real types is widened to the
    greater, which is the type of the result. }
  procedure realopr(var lattr: attr);
  begin
    if realt(lattr.typtr) then begin
      if gattr.typtr = intptr then
        begin genrl(10(*flt*),lattr.typtr); gattr.typtr := lattr.typtr end
      else if gattr.typtr = crdptr then
        begin gen0u(10(*flt*)); gattr.typtr := realptr end
    end else if realt(gattr.typtr) then begin
      if lattr.typtr = intptr then
        begin genrl(9(*flo*),gattr.typtr); lattr.typtr := gattr.typtr end
      else if lattr.typtr = crdptr then
        begin gen0u(9(*flo*)); lattr.typtr := realptr end
    end;
    if rlmix(lattr.typtr, gattr.typtr) then begin
      if rlord(lattr.typtr) > rlord(gattr.typtr) then cvtrl(lattr.typtr)
      else cvtrlo(lattr, gattr.typtr)
    end
  end;

  { Reconcile the operands of a binary operator where one or both is a long.
    The left is in lattr and the right in gattr, and both are loaded. With a
    real, the long is converted to real. Otherwise the result is long, and
    both are made that: a long cardinal if neither is signed (where an
    integer known not to be negative counts as not signed), and a long
    integer if not. rl is true if the operator is real division, and
    both are made real. On return the types are the same if the operands can
    be combined. }
  procedure lngopr(var lattr: attr; rl: boolean);
  var tattr: attr; tmpoff: stkoff; lsp: stp; lsize: addrrange;

  function usg(var a: attr): boolean;
  begin
    usg := (a.typtr = crdptr) or (a.typtr = lcrdptr) or
           ((a.typtr = intptr) and a.nneg) or
           ((a.typtr = lintptr) and a.nneg)
  end;

  begin
    if rl or realt(lattr.typtr) or realt(gattr.typtr) then begin
      if lngt(gattr.typtr) then cvtlrl
      else if gattr.typtr = intptr then
        begin gen0(10(*flt*)); gattr.typtr := realptr end
      else if gattr.typtr = crdptr then
        begin gen0u(10(*flt*)); gattr.typtr := realptr end;
      if lngt(lattr.typtr) and realt(gattr.typtr) then begin
        { convert left, with the right held in a temp }
        gettmp(tmpoff, realsize, true);
        gen2t(56(*str*),level,tmpoff,realptr);
        tattr := gattr; gattr := lattr; cvtlrl; lattr := gattr;
        gattr := tattr;
        gen2t(54(*lod*),level,tmpoff,realptr)
      end else if lattr.typtr = intptr then
        begin gen0(9(*flo*)); lattr.typtr := realptr end
      else if lattr.typtr = crdptr then
        begin gen0u(9(*flo*)); lattr.typtr := realptr end;
      realopr(lattr) { reconcile the real types }
    end else if numt(lattr.typtr) and numt(gattr.typtr) then begin
      if usg(lattr) and usg(gattr) then lsp := lcrdptr else lsp := lintptr;
      cvtlng(lsp); { convert right }
      if (lattr.typtr <> lsp) and
         (debug or not lngt(lattr.typtr)) then begin
        { convert left, under the right }
        if lngt(lattr.typtr) then lsize := ptrsize else lsize := intsize;
        gen1(72(*swp*),lsize);
        tattr := gattr; gattr := lattr; cvtlng(lsp); lattr := gattr;
        gattr := tattr;
        gen1(72(*swp*),ptrsize)
      end;
      lattr.typtr := lsp
    end
  end;

  { Generate a binary operator where one or both operands is a long. The
    left is in lattr and the right in gattr, and both are loaded. }
  procedure lngbin(var lattr: attr; lop: operatort);
  var lsp: stp; u: boolean;
  begin
    lngopr(lattr, lop = rdiv);
    if realt(lattr.typtr) and (lattr.typtr = gattr.typtr) and
       (lop in [mul,rdiv,plus,minus]) then begin
      case lop of
        mul:   genrl(16(*mpr*),gattr.typtr);
        rdiv:  genrl(7(*dvr*),gattr.typtr);
        plus:  genrl(3(*adr*),gattr.typtr);
        minus: genrl(22(*sbr*),gattr.typtr)
      end;
      gattr.kind := expr
    end else if lngt(lattr.typtr) and (lattr.typtr = gattr.typtr) and
                (lop in [mul,idiv,imod,plus,minus,andop,orop,xorop]) and
                not (iso7185 and (lop in [andop,orop,xorop])) then begin
      lsp := gattr.typtr; u := lsp = lcrdptr;
      if (lop in [andop,orop,xorop]) and not u and debug then begin
        { the bit operators on long integer take no negative }
        gen0(161(*ltk*)); gen1(72(*swp*),ptrsize);
        gen0(161(*ltk*)); gen1(72(*swp*),ptrsize)
      end;
      lngtmp; { place result }
      case lop of
        mul:   if u then gen0(144(*mpk*)) else gen0(139(*mpl*));
        idiv:  if u then gen0(145(*dvk*)) else gen0(140(*dvl*));
        imod:  if u then gen0(146(*mdk*)) else gen0(141(*mdl*));
        plus:  if u then gen0(142(*adk*)) else gen0(137(*adl*));
        minus: if u then gen0(143(*sbk*)) else gen0(138(*sbl*));
        andop: gen0(147(*anl*));
        orop:  gen0(148(*orl*));
        xorop: gen0(149(*xrl*))
      end;
      lngatr(lsp)
    end else begin error(134); gattr.typtr := nil end
  end;

  { Generate a relational operator where one or both operands is a long. The
    left is in lattr and the right in gattr, and both are loaded. Leaves the
    boolean result. The caller sets the result type. }
  procedure lngcmp(var lattr: attr; lop: operatort);
  var gt: integer;
  begin
    lngopr(lattr, false);
    if realt(lattr.typtr) and (lattr.typtr = gattr.typtr) then
      case lop of
        ltop: gen2(53(*les*),ord(rltypind(gattr.typtr)),realsize);
        leop: gen2(52(*leq*),ord(rltypind(gattr.typtr)),realsize);
        gtop: gen2(49(*grt*),ord(rltypind(gattr.typtr)),realsize);
        geop: gen2(48(*geq*),ord(rltypind(gattr.typtr)),realsize);
        neop: gen2(55(*neq*),ord(rltypind(gattr.typtr)),realsize);
        eqop: gen2(47(*equ*),ord(rltypind(gattr.typtr)),realsize)
      end
    else if lngt(lattr.typtr) and (lattr.typtr = gattr.typtr) then begin
      { there is equal and greater than, and the others are made of those
        by swapping the operands, and reversing the result }
      if gattr.typtr = lcrdptr then gt := 154(*gtk*) else gt := 153(*gtl*);
      case lop of
        ltop: begin gen1(72(*swp*),ptrsize); gen0(gt) end;
        leop: begin gen0(gt); gen0t(19(*not*),boolptr) end;
        gtop: gen0(gt);
        geop: begin gen1(72(*swp*),ptrsize); gen0(gt);
                    gen0t(19(*not*),boolptr) end;
        neop: begin gen0(152(*eql*)); gen0t(19(*not*),boolptr) end;
        eqop: gen0(152(*eql*))
      end
    end else error(129)
  end;

  { convert loaded operand to the type of the place it is assigned or passed
    to, for integer, cardinal, the long types and real between each other
    (integer to real is done by the callers) }
  procedure cvtasg(fsp: stp);
  begin
    if gattr.typtr <> nil then
      if lngt(fsp) then cvtlng(fsp)
      else if lngt(gattr.typtr) then begin
        if intt(fsp) then cvtshr(intptr)
        else if crdt(fsp) then cvtshr(crdptr)
        else if realt(fsp) then begin cvtlrl; cvtrl(fsp) end
      end
      else if intt(fsp) then cvtint
      else if crdt(fsp) then cvtcrd
      else if realt(fsp) and (gattr.typtr = crdptr) then
        begin gen0u(10(*flt*)); gattr.typtr := realptr; cvtrl(fsp) end
      else if rlmix(fsp, gattr.typtr) then cvtrl(fsp)
  end;

  { Reconcile the operands of a binary operator between integer and cardinal.
    The left is in lattr and the right in gattr, and both are loaded. If one
    is integer and the other cardinal, and the integer is known not to be
    negative, then it is taken as a cardinal. Otherwise the cardinal is
    converted to integer. Also reconciles cardinal with real by conversion to
    real.  On return the types are the same if the operands can be combined.
    The result of the operator is marked as not negative if that follows from
    the operands and the operator. }
  procedure intcrdopr(var lattr: attr; lop: operatort);
  begin
    { reconcile with, and between, the real types }
    if realt(lattr.typtr) or realt(gattr.typtr) then realopr(lattr);
    if (lattr.typtr = crdptr) and (gattr.typtr = intptr) then begin
      if gattr.nneg then gattr.typtr := crdptr
      else begin
        { convert left, under the right }
        if debug then begin
          gen1(72(*swp*),intsize);
          gen2t(45(*chk*),0,pmmaxint,intptr);
          gen1(72(*swp*),intsize)
        end;
        lattr.typtr := intptr; lattr.nneg := true
      end
    end else if (lattr.typtr = intptr) and (gattr.typtr = crdptr) then begin
      if lattr.nneg then lattr.typtr := crdptr else cvtint
    end else if (lattr.typtr = crdptr) and (gattr.typtr = realptr) then
      begin gen0u(9(*flo*)); lattr.typtr := realptr end
    else if (lattr.typtr = realptr) and (gattr.typtr = crdptr) then
      begin gen0u(10(*flt*)); gattr.typtr := realptr end;
    gattr.nneg := lattr.nneg and gattr.nneg and
                  (lop in [mul,idiv,imod,andop,plus,orop,xorop,smul,splus])
  end;

  { rationalize binary container operator }
  procedure containerop(var lattr: attr);
  var cc: integer; len:addrrange;
  begin
    { check one or both operands is container }
    if (lattr.typtr^.form = arrayc) or
       (gattr.typtr^.form = arrayc) then begin
      { one or both are containers, find the index level }
      if lattr.typtr^.form = arrayc then
        cc := containers(lattr.typtr)
      else
        cc := containers(gattr.typtr);
      if gattr.kind = expr then begin
        { have to pull pointer over stack bubble }
        len := gattr.typtr^.size;
        alignu(parmptr,len);
        gen1(118(*lsa*),len);
        gen0(126(*lsp*));
        gen1(118(*lsa*),ptrsize*2)
      end;
      if gattr.typtr^.form = arrays then begin
        { right is fixed }
        if cc = 1 then begin
          { load simple template }
          gen2(51(*ldc*),1,spana(gattr.typtr));
          gen1(72(*swp*),stackelsize);
          gen2(124(*mpc*),0,0)
        end else
          { load complex fixed template }
          gen1(105(*lft*),gattr.typtr^.tmpl)
      end else if lattr.typtr^.form = arrays then begin
        { left is fixed }
        if cc = 1 then begin
          { load simple template }
          gen2(51(*ldc*),1,spana(lattr.typtr));
          gen1(72(*swp*),ptrsize*3); { swap under right side and fix addr }
          gen2(124(*mpc*),1,1)
        end else 
          { load complex fixed template }
          gen1(105(*lft*),lattr.typtr^.tmpl)
      end;
      { compare templates }
      if cc = 1 then gen0(99(*cps*)) { simple compare }
      else gen1(100(*cpc*),cc); { complex compare }
    end
  end;

  function parnum(fcp: ctp): integer;
    var pn: integer;
  begin
    pn := 0; fcp := fcp^.pflist;
    while fcp <> nil do begin pn := pn+1; fcp := fcp^.next end;
    parnum := pn
  end;

  function partype(fcp: ctp; pn: integer): stp;
  begin fcp := fcp^.pflist;
    while (pn > 1) and (fcp <> nil) do begin fcp := fcp^.next; pn := pn-1 end;
    if fcp = nil then partype := nil else partype := fcp^.idtype
  end;

  { compare parameter type to actual type }
  function cmptyp(pt, at: stp): boolean;
  begin cmptyp := false;
    if comptypes(pt, at) then cmptyp := true
    else if realt(pt) and intt(at) then cmptyp := true
    else if rlmix(pt, at) then cmptyp := true
  end;

  function ischrcst(var at: attr): boolean;
  begin
    ischrcst := (at.typtr = charptr) and (at.kind = cst)
  end;

  { true if fcp is a routine whose body is currently being compiled. Used so an
    overload does not resolve to itself within its own body -- the self
    reference falls through to a prior definition or the built-in operator. }
  function curblk(fcp: ctp): boolean;
  var i: disprange; f: boolean;
  begin f := false;
    for i := top downto 2 do
      if display[i].occur = blck then
        if display[i].bname <> nil then
          if display[i].bname = fcp then f := true;
    curblk := f
  end;

  { find matching uary operator overload }
  procedure fndopr1(opr: operatort; var fcp: ctp);
    var dt: disprange; fcp2: ctp;
  begin fcp := nil;
    if not iso7185 then begin
      dt := top; { search top down }
      repeat
        while (dt > 0) and (display[dt].oprprc[opr] = nil) do dt := dt-1;
        fcp2 := display[dt].oprprc[opr];
        fcp := nil; { set not found }
        while fcp2 <> nil do begin
          if parnum(fcp2) = 1 then
            if cmptyp(partype(fcp2, 1), gattr.typtr) then
              if not curblk(fcp2) then fcp := fcp2;
          fcp2 := fcp2^.grpnxt
        end;
        if dt > 0 then dt := dt-1
      until (fcp <> nil) or (dt = 0)
    end
  end;

  { find matching binary operator overload }
  procedure fndopr2(opr: operatort; var lattr: attr; var fcp: ctp);
    var dt: disprange; fcp2: ctp;
  begin fcp := nil;
    if not iso7185 then begin
      dt := top; { search top down }
      repeat
        while (dt > 0) and (display[dt].oprprc[opr] = nil) do dt := dt-1;
        fcp2 := display[dt].oprprc[opr];
        fcp := nil; { set not found }
        while fcp2 <> nil do begin
          if parnum(fcp2) = 2 then
            if cmptyp(partype(fcp2, 1), lattr.typtr) then
              if cmptyp(partype(fcp2, 2), gattr.typtr) then
                if not curblk(fcp2) then fcp := fcp2;
          fcp2 := fcp2^.grpnxt
        end;
        if dt > 0 then dt := dt-1
      until (fcp <> nil) or (dt = 0)
    end
  end;

  { Find the size of set needed to hold the member of a set constructor in
    the attribute given, before it is loaded. A constant needs a set up to
    its value. A member of a bounded type needs a set up to the top of the
    type. An integer or cardinal has no bound of use, and takes the size of
    the set the expression is destined for, or the base size for none. }
  function mbrlen(var a: attr): integer;
  var lmin, lmax, l: integer;
  begin l := setsize;
    if a.typtr <> nil then begin
      if a.kind = cst then begin
        if a.cval.intval then l := setlen(a.cval.ival)
      end else if (a.typtr^.form = subrange) or
                  ((a.typtr^.form = scalar) and (a.typtr <> intptr) and
                   (a.typtr <> crdptr) and not realt(a.typtr)) then begin
        getbounds(a.typtr, lmin, lmax); l := setlen(lmax)
      end else if settgt <> nil then l := settgt^.size
    end;
    mbrlen := l
  end;

  { Generate a set operator on the sets in lattr and gattr, whose addresses
    are loaded. The result is a temporary of the size of the larger of them,
    and gattr is left as that. }
  procedure setopr(fop: oprange; var lattr: attr);
  var ls, rs, ds: integer; tmpoff: stkoff; lsp: stp;
  begin
    ls := lattr.typtr^.size; rs := gattr.typtr^.size;
    ds := ls; if rs > ds then ds := rs;
    gettmp(tmpoff,ds,true);
    gen2(50(*lda*),level,tmpoff);
    gen3(fop,ls,rs,ds);
    if rs <> ds then begin
      { the result is not of the size of the right, give it its own type }
      new(lsp,power); pshstc(lsp);
      with lsp^ do begin
        form := power; elset := gattr.typtr^.elset; size := ds;
        packing := false; matchpack := false
      end;
      if lsp^.elset = nil then lsp^.elset := lattr.typtr^.elset;
      gattr.typtr := lsp
    end;
    gattr.kind := varbl; gattr.access := indrct; gattr.idplmt := 0
  end;

  { Extend the set in gattr, whose address is loaded, to the size of the set
    type given, if it is shorter. It is joined with the empty set in a
    temporary of that size. A set that is longer is left, and is cut to the
    size on the move. }
  procedure setext(fsp: stp);
  var tmpoff: stkoff; lvp: csp;
  begin
    if (fsp <> nil) and (gattr.typtr <> nil) then
      if (fsp^.form = power) and (gattr.typtr^.form = power) then
        if gattr.typtr^.size < fsp^.size then begin
          newset(lvp);
          if cstptrix = cstoccmax then error(254)
          else begin
            cstptrix := cstptrix+1; cstptr[cstptrix] := lvp;
            gen2(51(*ldc*),5,cstptrix);
            gettmp(tmpoff,fsp^.size,true);
            gen2(50(*lda*),level,tmpoff);
            gen3(28(*uni*),gattr.typtr^.size,setsize,fsp^.size);
            gattr.typtr := fsp;
            gattr.kind := varbl; gattr.access := indrct; gattr.idplmt := 0
          end
        end
  end;

  procedure expression(fsys: setofsys; threaten: boolean); forward;

  procedure callop1(fcp: ctp); forward;

  procedure callop2(fcp: ctp; var lattr: attr); forward;

  { check any overloads exist for given operator }
  function isopr(opt: operatort): boolean;
    var dt: disprange;
  begin isopr := false;
    dt := top;
    while (dt > 0) and (display[dt].oprprc[opt] = nil) do dt := dt-1;
    isopr := display[dt].oprprc[opt] <> nil
  end;

  { true if an assignment (:=) operator overload exists whose destination
    (first) parameter matches the given type. Used to force the destination
    address onto the stack so the overload's out parameter can be passed. }
  function isasgnopr(typ: stp): boolean;
    var dt: disprange; fcp2: ctp; f: boolean;
  begin f := false;
    if not iso7185 then begin
      dt := top;
      while dt > 0 do begin
        fcp2 := display[dt].oprprc[bcmop];
        while fcp2 <> nil do begin
          if parnum(fcp2) = 2 then
            if cmptyp(partype(fcp2, 1), typ) then f := true;
          fcp2 := fcp2^.grpnxt
        end;
        dt := dt-1
      end
    end;
    isasgnopr := f
  end;

  function taggedrec(fsp: stp): boolean;
  var b: boolean;
  begin b := false;
    if fsp <> nil then
      if fsp^.form = tagfld then b := true
      else if fsp^.form = records then
        if fsp^.recvar <> nil then
          b := fsp^.recvar^.form = tagfld;
    taggedrec := b
  end;

  { compute parameter space for overflow params only (SYS V AMD64).
    Uses separate int/float counters: first 6 int params in registers,
    first 6 float params in float registers, rest on stack. }
  function parmspc7(plst: ctp): addrrange;
  var lp: addrrange; ipc, fpc, n: integer; stk: boolean;
  begin
    ipc := 0; fpc := 0; lp := 0;
    while plst <> nil do begin
      stk := false;
      if plst^.klass = vars then begin
        if plst^.idtype <> nil then begin
          if realt(plst^.idtype) then begin
            fpc := fpc+1; if fpc > 6 then stk := true
          end else begin
            if plst^.idtype^.form = arrayc then n := 2 else n := 1;
            ipc := ipc+n; if ipc > 6 then stk := true
          end
        end
      end else if (plst^.klass = proc) or (plst^.klass = func) then begin
        ipc := ipc+2; if ipc > 6 then stk := true
      end;
      if stk then begin
        if (plst^.idtype <> nil) and (plst^.klass = vars) then begin
          if (plst^.part = ptval) or (plst^.part = ptview) then begin
            if plst^.idtype^.form <= power then
              lp := lp+plst^.idtype^.size
            else if plst^.idtype^.form = arrayc then
              lp := lp+ptrsize*2
            else lp := lp+ptrsize
          end else begin
            if plst^.idtype^.form = arrayc then lp := lp+ptrsize*2
            else lp := lp+ptrsize
          end
        end else if (plst^.klass = proc) or (plst^.klass = func) then
          lp := lp+ptrsize*2;
        alignu(parmptr,lp)
      end;
      plst := plst^.next
    end;
    parmspc7 := lp
  end;

  { compute parameter space for overflow params only (Windows x64).
    A single positional slot counter is used: the first 4 parameter slots
    are in registers regardless of type, the rest overflow to the stack.
    Container arrays and proc/func params consume 2 slots. }
  function parmspcw(plst: ctp): addrrange;
  var lp: addrrange; pc, n: integer; stk: boolean;
  begin
    pc := 0; lp := 0;
    while plst <> nil do begin
      stk := false;
      if plst^.klass = vars then begin
        if plst^.idtype <> nil then begin
          if plst^.idtype^.form = arrayc then n := 2 else n := 1;
          pc := pc+n; if pc > 4 then stk := true
        end
      end else if (plst^.klass = proc) or (plst^.klass = func) then begin
        pc := pc+2; if pc > 4 then stk := true
      end;
      if stk then begin
        if (plst^.idtype <> nil) and (plst^.klass = vars) then begin
          if (plst^.part = ptval) or (plst^.part = ptview) then begin
            if plst^.idtype^.form <= power then
              lp := lp+plst^.idtype^.size
            else if plst^.idtype^.form = arrayc then
              lp := lp+ptrsize*2
            else lp := lp+ptrsize
          end else begin
            if plst^.idtype^.form = arrayc then lp := lp+ptrsize*2
            else lp := lp+ptrsize
          end
        end else if (plst^.klass = proc) or (plst^.klass = func) then
          lp := lp+ptrsize*2;
        alignu(parmptr,lp)
      end;
      plst := plst^.next
    end;
    parmspcw := lp
  end;

  { compute parameter space for overflow params only (AAPCS64 ARM64).
    The first 8 integer/pointer parameters and the first 8 floating point
    value parameters are in registers, the rest overflow to the stack.
    Container arrays and proc/func params consume 2 integer slots. }
  function parmspca(plst: ctp): addrrange;
  var lp: addrrange; ipc, fpc, n: integer; stk: boolean;
  begin
    ipc := 0; fpc := 0; lp := 0;
    while plst <> nil do begin
      stk := false;
      if plst^.klass = vars then begin
        if plst^.idtype <> nil then begin
          if (realt(plst^.idtype)) and (plst^.vkind = actual) then begin
            fpc := fpc+1; if fpc > 8 then stk := true
          end else begin
            if plst^.idtype^.form = arrayc then n := 2 else n := 1;
            ipc := ipc+n; if ipc > 8 then stk := true
          end
        end
      end else if (plst^.klass = proc) or (plst^.klass = func) then begin
        ipc := ipc+2; if ipc > 8 then stk := true
      end;
      if stk then begin
        if (plst^.idtype <> nil) and (plst^.klass = vars) then begin
          if (plst^.part = ptval) or (plst^.part = ptview) then begin
            if plst^.idtype^.form <= power then
              lp := lp+plst^.idtype^.size
            else if plst^.idtype^.form = arrayc then
              lp := lp+ptrsize*2
            else lp := lp+ptrsize
          end else begin
            if plst^.idtype^.form = arrayc then lp := lp+ptrsize*2
            else lp := lp+ptrsize
          end
        end else if (plst^.klass = proc) or (plst^.klass = func) then
          lp := lp+ptrsize*2;
        alignu(parmptr,lp)
      end;
      plst := plst^.next
    end;
    parmspca := lp
  end;

  procedure selector(fsys: setofsys; fcp: ctp; skp: boolean);
  var lattr: attr; lcp: ctp; lsize: addrrange; lmin,lmax: integer;
      id: stp; lastptr: boolean; cc: integer; ct: boolean;
      filadr: stkoff; vms: boolean;
  function schblk(fcp: ctp): boolean;
  var i: disprange; f: boolean;
  begin
     f := false;
     for i := top downto 2 do 
       if display[i].occur = blck then
         if display[i].bname <> nil then 
           if display[i].bname^.grppar = fcp^.grppar then
             f := true;
     schblk := f
  end;
  procedure checkvrnt(lcp: ctp);
  var vp: stp; vl: ctp; gattrs: attr; tmpoff: stkoff; spilled: boolean;
  begin
    if chkvar then begin
    if lcp^.klass = field then begin
      vp := lcp^.varnt; vl := lcp^.varlb;
      if (vp <> nil) and (vl <> nil) then
        if (vl^.name <> nil) or chkudtf then begin { is a variant }
        { Spill an indirect base address to a temp once, so a function call in
          that address is evaluated a single time. Each tag check and the
          caller's field access reload the base from the temp instead of
          duplicating the address tree (which re-executed the function). }
        spilled := false;
        if gattr.access = indrct then begin
          gettmp(tmpoff, ptrsize, true);
          gen2t(56(*str*),level,tmpoff,nilptr);
          spilled := true
        end;
        if chkudtf and (vl^.name = nil) and (vp <> nil) then begin
          { tagfield is unnamed and checking is on, force tagfield
            assignment }
          gattrs := gattr;
          with gattr, vl^ do begin
            typtr := idtype;
            case access of
              drct:   dplmt := dplmt + fldaddr;
              indrct: begin
                        idplmt := idplmt + fldaddr;
                        gen2t(54(*lod*),level,tmpoff,nilptr)
                      end;
              inxd:   error(406)
            end;
            loadaddress;
            gen2(51(*ldc*),1,vp^.varval.ival);
            if chkvbk then
              genctaivtcvb(95(*cvb*),vl^.varsaddr-fldaddr,vl^.varssize,
                           vl^.vartl,vl^.idtype);
            if debug then
              genctaivtcvb(82(*ivt*),vl^.varsaddr-fldaddr,vl^.varssize,
                           vl^.vartl,vl^.idtype);
            gen0t(26(*sto*),basetype(idtype));
          end;
          gattr := gattrs
        end;
        gattrs := gattr;
        with gattr, vl^ do begin
          typtr := idtype;
          case access of
            drct:   dplmt := dplmt + fldaddr;
            indrct: begin
                      idplmt := idplmt + fldaddr;
                      gen2t(54(*lod*),level,tmpoff,nilptr)
                    end;
            inxd:   error(406)
          end;
          load;
          gen0(78(*cks*));
          while vp <> nil do begin
            gen1t(75(*ckv*),vp^.varval.ival, basetype(idtype));
            vp := vp^.caslst
          end;
          gen0(77(*cke*));
        end;
        gattr := gattrs;
        { reload the spilled base so the caller's field access has it }
        if spilled then gen2t(54(*lod*),level,tmpoff,nilptr)
      end
    end
  end
  end;
  begin { selector }
    lastptr := false; { set last index op not ptr }
    with fcp^, gattr do
      begin symptr := nil; typtr := idtype; spv := false; kind := varbl;
        packing := false; packcom := false; tagfield := false; ptrref := false;
        vartl := -1; pickup := true; dblptr := false;
        nneg := false; { not known to be not negative }
        frs := klass = func; { set if function result }
        case klass of
          vars: begin symptr := fcp;
              if typtr <> nil then
                begin packing := typtr^.packing; dblptr := fcp^.dblptr end;
              if vkind = actual then
                begin access := drct; vlevel := vlev;
                  { don't offset far }
                  if chkext(fcp) then dplmt := 0 else dplmt := vaddr
                end
              else
                begin
                  { if container, just load the address of it, the complex
                    pointer is loaded when the address is loaded }
                  ct := false; if typtr <> nil then ct := typtr^.form = arrayc;
                  if ct then gen2(50(*lda*),level-(level-vlev),vaddr)
                  else gen2t(54(*lod*),level-(level-vlev),vaddr,nilptr);
                  access := indrct; idplmt := 0
                end;
            end;
          fixedt: begin symptr := fcp;
              if typtr <> nil then packing := typtr^.packing;
              access := drct; vlevel := 0; dplmt := 0
            end;
          field:
            with display[disx] do begin
              gattr.packcom := display[disx].packing;
              if typtr <> nil then
                gattr.packing := display[disx].packing or typtr^.packing;
              gattr.ptrref := display[disx].ptrref;
              gattr.tagfield := fcp^.tagfield;
              gattr.taglvl := fcp^.taglvl;
              gattr.varnt := fcp^.varnt;
              if gattr.tagfield then
                gattr.vartagoff := fcp^.varsaddr-fldaddr;
              gattr.varssize := fcp^.varssize;
              gattr.vartl := fcp^.vartl;
              if occur = crec then
                begin access := drct; vlevel := clev;
                  dplmt := cdspl
                end
              else if occur = vrec then
                begin
                  { override to local for with statement }
                  gen2t(54(*lod*),level,vdspl,nilptr);
                  access := indrct; idplmt := 0
                end
              else
                begin
                  if level = 1 then gen1t(39(*ldo*),vdspl,nilptr)
                  else gen2t(54(*lod*),level,vdspl,nilptr);
                  access := indrct; idplmt := 0
                end;
              checkvrnt(fcp);
              if occur = crec then
                dplmt := cdspl + fldaddr
              else
                idplmt := fldaddr
            end;
          func:
            if pfdeckind = standard then
              begin error(150); typtr := nil end
            else
              begin
                if pfkind = formal then error(151)
                else
                  if not schblk(fcp) then error(192);
                  begin access := drct; vlevel := pflev + 1;
                    { determine size of FR. This is a bit of a hack
                      against the fact that int/ptr results fit in
                      the upper half of the FR. }
                    id := basetype(fcp^.idtype);
                    lsize := parmsize; if id <> nil then lsize := id^.size;
                    if amd64_sysv then begin
                      { aggregate, or (error case) missing, result types take the
                        frame address; simple results fit the FR upper half }
                      dplmt := marksize+ptrsize+adrsize+parmspc7(pflist);
                      if fcp^.idtype <> nil then
                        if not (fcp^.idtype^.form in [records, arrays, power, longs]) then
                          dplmt := -((pflev+1)*ptrsize + 6*ptrsize+realsize)
                    end else if windows then begin
                      { as amd64_sysv, but the overflow parameters sit above
                        the caller allocated 32 byte shadow space and the
                        register pad holds 4 int slots plus the result }
                      dplmt := marksize+ptrsize+adrsize+4*ptrsize+parmspcw(pflist);
                      if fcp^.idtype <> nil then
                        if not (fcp^.idtype^.form in [records, arrays, power, longs]) then
                          dplmt := -((pflev+1)*ptrsize + 5*ptrsize)
                    end else if arm64_sysv then begin
                      { as amd64_sysv, but the register pad holds 8 int
                        slots plus the result }
                      dplmt := marksize+ptrsize+adrsize+parmspca(pflist);
                      if fcp^.idtype <> nil then
                        if not (fcp^.idtype^.form in [records, arrays, power, longs]) then
                          dplmt := -((pflev+1)*ptrsize + 9*ptrsize)
                    end else
                      dplmt := marksize+ptrsize+adrsize+locpar { addr of fr }
                  end
              end;
            proc: { nothing, its an error case }
        end (*case*)
      end (*with*);
    if not (sy in selectsys + fsys) and not skp then
      begin error(59); skip(selectsys + fsys) end;
    while sy in selectsys do
      begin
  (*[*) if sy = lbrack then
          begin gattr.ptrref := false;
            repeat lattr := gattr;
              with lattr do
                if typtr <> nil then begin
                  if not arrayt(typtr) then begin error(138); typtr := nil end
                end;
              loadaddress;
              { an index is not a vector operand }
              vms := vecmode; vecmode := false;
              insymbol; expression(fsys + [comma,rbrack], false);
              vecmode := vms;
              load;
              cvtint; { a cardinal indexes as an integer }
              if gattr.typtr <> nil then
                if gattr.typtr^.form<>scalar then error(113)
                else if not comptypes(gattr.typtr,intptr) then
                       gen0t(58(*ord*),gattr.typtr);
              if lattr.typtr <> nil then
                with lattr.typtr^ do
                  begin
                    if form = arrayc then begin
                      { note containers merge index and bounds check }
                      if gattr.typtr <> intptr then error(139)
                    end else if comptypes(inxtype,gattr.typtr) then
                      begin
                        if inxtype <> nil then
                          begin getbounds(inxtype,lmin,lmax);
                            if debug then
                              gen2t(45(*chk*),lmin,lmax,intptr);
                            if lmin>0 then gen1t(31(*dec*),lmin,intptr)
                            else if lmin<0 then
                              gen1t(34(*inc*),-lmin,intptr);
                            (*or simply gen1(31,lmin)*)
                          end
                      end
                    else error(139);
                    with gattr do
                      begin
                        if lattr.typtr^.form = arrays then typtr := aeltype
                        else typtr := abstype;
                        kind := varbl;
                        access := indrct; idplmt := 0; packing := false;
                        packcom := false; tagfield := false; ptrref := false;
                        vartl := -1; pickup := false; dblptr := false;
                      end;
                    if gattr.typtr <> nil then
                      begin
                        gattr.packcom := lattr.packing;
                        gattr.packing :=
                          lattr.packing or gattr.typtr^.packing;
                        lsize := gattr.typtr^.size; { get base size }
                        cc := containers(lattr.typtr);
                        if lattr.typtr^.form = arrays then gen1(36(*ixa*),lsize)
                        else if cc = 1 then
                          gen1(103(*cxs*),lsize) { simple container index }
                        else begin { complex container index }
                          gen2(104(*cxc*),cc,containerbase(gattr.typtr));
                          { if level is at bottom, simplify the template }
                          if cc = 2 then gen0(108(*spc*))
                        end
                      end
                  end
              else gattr.typtr := nil
            until sy <> comma;
            if sy = rbrack then insymbol else error(12);
            lastptr := false { set not pointer op }
          end (*if sy = lbrack*)
        else
  (*.*)   if sy = period then
            begin
              with gattr do
                begin
                  if typtr <> nil then begin
                    if typtr^.form <> records then
                      begin error(140); typtr := nil end
                  end;
                  insymbol;
                  if sy = ident then
                    begin
                      if typtr <> nil then
                        begin searchsection(typtr^.fstfld,lcp);
                          if lcp = nil then
                            begin error(152); typtr := nil end
                          else
                            with lcp^ do
                              begin checkvrnt(lcp);
                                typtr := idtype;
                                gattr.packcom := gattr.packing;
                                if typtr <> nil then
                                  gattr.packing :=
                                    gattr.packing or typtr^.packing;
                                gattr.tagfield := lcp^.tagfield;
                                gattr.taglvl := lcp^.taglvl;
                                gattr.varnt := lcp^.varnt;
                                if gattr.tagfield then
                                  gattr.vartagoff := lcp^.varsaddr-fldaddr;
                                gattr.varssize := lcp^.varssize;
                                { only set ptr offset ref if last was ptr }
                                gattr.ptrref := lastptr;
                                gattr.vartl := lcp^.vartl;
                                gattr.pickup := false;
                                gattr.dblptr := false;
                                case access of
                                  drct:   dplmt := dplmt + fldaddr;
                                  indrct: idplmt := idplmt + fldaddr;
                                  inxd:   error(407)
                                end
                              end
                        end;
                      insymbol
                    end (*sy = ident*)
                  else error(2)
                end; (*with gattr*)
              lastptr := false { set last not ptr op }
            end (*if sy = period*)
          else
  (*^*)     begin
              if gattr.typtr <> nil then
                with gattr,typtr^ do
                  if form = pointer then
                    begin load;
                      typtr := eltype;
                      if debug then begin
                         if taggedrec(eltype) then
                           gen2t(80(*ckl*),1,maxaddr,nilptr)
                         else gen2t(45(*chk*),1,maxaddr,nilptr);
                      end;
                      if eltype <> nil then
                        if eltype^.form = arrayc then begin
                        { it's a container, load a complex pointer based on
                          that }
                        gen1(130(*mdc*),containers(eltype)*intsize);
                        { if level is at bottom, simplify the template }
                        if containers(eltype) = 1 then gen0(108(*spc*))
                      end;
                      with gattr do
                        begin kind := varbl; access := indrct; idplmt := 0;
                          packing := false; packcom := false;
                          tagfield := false; ptrref := true; vartl := -1;
                          pickup := false; dblptr := false;
                        end
                    end
                  else
                    if form = files then begin loadaddress;
                       { store file address to temp }
                       gettmp(filadr, ptrsize, true);
                       gen2t(56(*str*),level,filadr,nilptr);
                       { load file address for buffer validate }
                       gen2t(54(*lod*),level,filadr,nilptr);
                       { generate buffer validate for file }
                       if typtr = textptr then
                         gen1(30(*csp*), 46(*fbv*))
                       else begin
                         gen2(51(*ldc*),1,filtype^.size);
                         gen1(30(*csp*),47(*fvb*))
                       end;
                       { load file address for buffer index }
                       gen2t(54(*lod*),level,filadr,nilptr);
                       { index buffer }
                       gen1t(34(*inc*),fileidsize,gattr.typtr);
                       typtr := filtype;
                    end else error(141);
              insymbol;
              lastptr := true { set last was ptr op }
            end;
        if not (sy in fsys + selectsys) then
          begin error(6); skip(fsys + selectsys) end
      end (*while*)
  end (*selector*) ;

  procedure fixpar(fsp,asp: stp);
    var cc: integer;
  begin
    if fsp <> nil then begin
      if (asp^.form = arrays) and (fsp^.form = arrayc) then begin
        { fixed into container }
        cc := containers(fsp);
        if cc = 1 then begin
          { load simple template }
          gen2(51(*ldc*),1,spana(asp));
          gen1(72(*swp*),stackelsize);
          gen2(124(*mpc*),0,0)
        end else
          { load complex fixed template }
          gen1(105(*lft*),asp^.tmpl)
      end else if (asp^.form = arrayc) and
                  (fsp^.form = arrays) then begin
        { container into fixed, load template for fixed side }
        cc := containers(asp);
        if cc = 1 then begin
          { load simple template }
          gen2(51(*ldc*),1,span(fsp));
          gen2(51(*ldc*),4,0) { load dummy address }
        end else begin
          { load complex fixed template }
          gen2(51(*ldc*),4,0); { load dummy address }
          gen1(105(*lft*),fsp^.tmpl);
        end;
        { compare templates }
        if cc = 1 then gen0(99(*cps*)) { simple compare }
        else gen1(100(*cpc*),cc); { complex compare }
        { discard the templates }
        gen1(71(*dmp*),ptrsize*2);
        gen1(72(*swp*),ptrsize);
        gen1(71(*dmp*),ptrsize)
      end
    end
  end;

  procedure call(fsys: setofsys; fcp: ctp; inherit: boolean; isfunc: boolean);
    var lkey: keyrng; vms: boolean;

    procedure variable(fsys: setofsys; threaten: boolean);
      var lcp: ctp;
    begin
      if sy = ident then
        begin searchid([vars,fixedt,field],lcp); insymbol end
      else begin error(2); lcp := uvarptr end;
      if threaten and (lcp^.klass = vars) then with lcp^ do begin
        if vlev < level then threat := true;
        if forcnt > 0 then error(195);
        if part = ptview then error(290)
      end;
      selector(fsys,lcp, false);
      if gattr.kind = expr then error(287)
    end (*variable*) ;

    procedure chkhdr;
    var lcp: ctp; dummy: boolean;
    begin
      if sy = ident then begin { test for file }
        searchidnenm([vars],lcp,dummy);
        if (lcp = inputptr) and not inputptr^.hdr then error(175)
        else if (lcp = outputptr) and not outputptr^.hdr then error(176)
        else if (lcp = prdptr) and not prdptr^.hdr then error(217)
        else if (lcp = prrptr) and not prrptr^.hdr then error(218)
        else if (lcp = errorptr) and not errorptr^.hdr then error(219)
        else if (lcp = listptr) and not listptr^.hdr then error(220)
        else if (lcp = commandptr) and not commandptr^.hdr then error(221)
      end
    end;

    procedure getputresetrewriteprocedure;
    begin chkhdr; variable(fsys + [rparent], false); loadaddress;
      if gattr.typtr <> nil then
        if gattr.typtr^.form <> files then error(116);
      if lkey <= 2 then begin
        if gattr.typtr = textptr then gen1(30(*csp*),lkey(*get,put*))
        else begin
          if gattr.typtr <> nil then
            gen2(51(*ldc*),1,gattr.typtr^.filtype^.size);
          if lkey = 1 then gen1(30(*csp*),38(*gbf*))
          else gen1(30(*csp*),39(*pbf*))
        end
      end else
        if gattr.typtr = textptr then begin
          if lkey = 3 then gen1(30(*csp*),25(*reset*))
          else gen1(30(*csp*),26(*rewrite*))
        end else begin
          if lkey = 3 then gen1(30(*csp*),36(*reset*))
          else gen1(30(*csp*),37(*rewrite*))
        end
    end (*getputresetrewrite*) ;

    procedure pageprocedure;
    begin
      if sy = lparent then
      begin insymbol; chkhdr;
        variable(fsys + [rparent], false); loadaddress;
        if gattr.typtr <> nil then
          if gattr.typtr <> textptr then error(116);
        if sy = rparent then insymbol else error(4)
      end else begin
        if not outputptr^.hdr then error(176);
        gen1(37(*lao*),outputptr^.vaddr);
      end;
      gen1(30(*csp*),24(*page*))
    end (*page*) ;

    procedure readprocedure;
      var lsp : stp;
          txt: boolean; { is a text file }
          deffil: boolean; { default file was loaded }
          test: boolean;
          lmin,lmax: integer;
          len:addrrange;
          fld, spad: boolean;
          cp: boolean;
          cststr: boolean;
          r: integer; { radix of read }
          filadr: stkoff; { temp for file address }
          firstparam: boolean; { processing first parameter }
    begin
      txt := true; deffil := true; cp := false; filadr := 0;
      if sy  = lparent then
        begin insymbol; chkhdr; cststr := false;
          if sy = stringconst then begin chkstd; cststr := true; 
            expression(fsys + [comma,colon,rparent,hexsy,octsy,binsy], false)
          end else 
            variable(fsys + [comma,colon,rparent,hexsy,octsy,binsy], true);
          if gattr.typtr <> nil then cp := gattr.typtr^.form = arrayc;
          lsp := gattr.typtr; test := false;
          if lsp <> nil then
            if lsp^.form = files then
              with gattr, lsp^ do
                begin
                  txt := lsp = textptr;
                  if not txt and (lkey = 11) then error(116);
                  loadaddress; deffil := false;
                  { store file address to temp }
                  gettmp(filadr, ptrsize, false);
                  gen2t(56(*str*),level,filadr,nilptr);
                  if sy = rparent then
                    begin if lkey = 5 then error(116);
                      test := true
                    end
                  else
                    if sy <> comma then
                      begin error(116);
                        skip(fsys + [comma,colon,rparent])
                      end;
                  if sy = comma then
                    begin insymbol; cststr := false;
                      if sy = stringconst then begin chkstd; cststr := true;
                        expression(fsys + [comma,colon,rparent,hexsy,octsy,binsy], false)
                      end else 
                        variable(fsys + [comma,colon,rparent,hexsy,octsy,binsy], true);
                      if gattr.typtr <> nil then 
                        cp := gattr.typtr^.form = arrayc
                    end
                  else test := true
                end
            else if not inputptr^.hdr then error(175);
         { if default file, allocate temp before loop }
         if deffil then begin
           gen1(37(*lao*),inputptr^.vaddr);
           gettmp(filadr, ptrsize, false);
           gen2t(56(*str*),level,filadr,nilptr);
           deffil := false
         end;
         firstparam := true;
         if not test then
          repeat
            if firstparam then begin
              { First param: gattr from pre-loop variable() call.
                Address may already be on stack from variable(). }
              loadaddress
            end else begin
              { Subsequent params: load file first, then parse param }
              gen2t(54(*lod*),level,filadr,nilptr);
              cststr := false;
              if sy = stringconst then begin chkstd; cststr := true;
                expression(fsys + [comma,colon,rparent,hexsy,octsy,binsy], false)
              end else
                variable(fsys + [comma,colon,rparent,hexsy,octsy,binsy], true);
              if gattr.typtr <> nil then cp := gattr.typtr^.form = arrayc;
              loadaddress
            end;
            if stringt(gattr.typtr) and not complext(gattr.typtr) then begin
              { make common string pointer into complex }
              len := gattr.typtr^.size div charmax;
              gen2(51(*ldc*),1,len); gen1(72(*swp*),intsize);
              gen2(124(*mpc*),0,0)
            end;
            if firstparam then begin
              { First param: load file from temp and swap under param }
              if gattr.typtr <> nil then begin
                gen2t(54(*lod*),level,filadr,nilptr);
                if cp or stringt(gattr.typtr) then
                  gen1(72(*swp*),ptrsize+intsize)
                else gen1(72(*swp*),ptrsize)
              end;
              firstparam := false
            end;
            if txt then begin
              { check radix markers }
              r := 10;
              if sy = hexsy then begin r := 16; insymbol end
              else if sy = octsy then begin r := 8; insymbol end
              else if sy = binsy then begin r := 2; insymbol end;
              lsp := gattr.typtr; fld := false; spad := false;
              if sy = colon then begin { field }
                chkstd; if cststr then error(296); insymbol;
                if (sy = mulop) and (op = mul) then begin
                  spad := true; insymbol;
                  if not stringt(lsp) then error(215);
                end else begin
                  expression(fsys + [comma,rparent], false);
                  if gattr.typtr <> nil then
                    if not intct(gattr.typtr) then error(116);
                  load; cvtint; fld := true
                end
              end;
              if lsp <> nil then
                if lngt(lsp) then begin
                  { longs take the radix as a parameter }
                  gen2(51(*ldc*),1,r);
                  if lsp = lcrdptr then begin
                    if fld then gen1(30(*csp*),127(*rdkf*))
                    else gen1(30(*csp*),126(*rdk*))
                  end else begin
                    if fld then gen1(30(*csp*),125(*rdlf*))
                    else gen1(30(*csp*),124(*rdl*))
                  end
                end else
                if (lsp^.form <= subrange) or
                   (stringt(lsp) and not iso7185) then
                  if crdt(lsp) then begin
                    { cardinals take the radix as a parameter. Note a
                      subrange of cardinal is not bounds checked as read. }
                    gen2(51(*ldc*),1,r);
                    if fld then gen1(30(*csp*),119(*rduf*))
                    else gen1(30(*csp*),118(*rdu*))
                  end else if comptypes(intptr,lsp) then begin
                    if debug then begin
                      getbounds(lsp, lmin, lmax);
                      gen1t(51(*ldc*),lmin,basetype(lsp));
                      gen1t(51(*ldc*),lmax,basetype(lsp));
                      if fld then begin
                        if isbyte(lsp) then begin
                          if r = 10 then gen1(30(*csp*),90(*rxbf*))
                          else if r = 16 then gen1(30(*csp*),112(*rbxh*))
                          else if r = 8 then gen1(30(*csp*),113(*rbxo*))
                          else if r = 2 then gen1(30(*csp*),114(*rbxb*))
                        end else begin
                          if r = 10 then gen1(30(*csp*),74(*ribf*))
                          else if r = 16 then gen1(30(*csp*),100(*rdih*))
                          else if r = 8 then gen1(30(*csp*),101(*rdio*))
                          else if r = 2 then gen1(30(*csp*),102(*rdib*))
                        end
                      end else begin
                        if isbyte(lsp) then begin
                          if r = 10 then gen1(30(*csp*),89(*rxb*))
                          else if r = 16 then gen1(30(*csp*),109(*rxbh*))
                          else if r = 8 then gen1(30(*csp*),110(*rxbo*))
                          else if r = 2 then gen1(30(*csp*),111(*rxbb*))
                        end else begin 
                          if r = 10 then gen1(30(*csp*),40(*rib*))
                          else if r = 16 then gen1(30(*csp*),97(*ribh*))
                          else if r = 8 then gen1(30(*csp*),98(*ribo*))
                          else if r = 2 then gen1(30(*csp*),99(*ribb*))
                        end
                      end
                    end else if fld then begin
                               if isbyte(lsp) then begin
                                 if r = 10 then gen1(30(*csp*),88(*rdxf*))
                                 else if r = 16 then gen1(30(*csp*),106(*rxfh*))
                                 else if r = 8 then gen1(30(*csp*),107(*rxfo*))
                                 else if r = 2 then gen1(30(*csp*),108(*rxfb*))
                               end else begin
                                 if r = 10 then gen1(30(*csp*),75(*rdif*))
                                 else if r = 16 then gen1(30(*csp*),94(*rifh*))
                                 else if r = 8 then gen1(30(*csp*),95(*rifo*))
                                 else if r = 2 then gen1(30(*csp*),96(*rifb*))
                               end
                             end else begin
                               if isbyte(lsp) then begin
                                 if r = 10 then gen1(30(*csp*),87(*rdx*))
                                 else if r = 16 then gen1(30(*csp*),103(*rdxh*))
                                 else if r = 8 then gen1(30(*csp*),104(*rdxo*))
                                 else if r = 2 then gen1(30(*csp*),105(*rdxb*))
                               end else begin
                                 if r = 10 then gen1(30(*csp*),3(*rdi*))
                                 else if r = 16 then gen1(30(*csp*),91(*rdih*))
                                 else if r = 8 then gen1(30(*csp*),92(*rdio*))
                                 else if r = 2 then gen1(30(*csp*),93(*rdib*))
                               end
                             end
                  end else
                    if lsp = srealptr then begin
                      if fld then gen1(30(*csp*),129(*rsrf*))
                      else gen1(30(*csp*),128(*rsr*))
                    end else if realt(lsp) then
                      if fld then gen1(30(*csp*),76(*rdrf*))
                      else gen1(30(*csp*),4(*rdr*))
                    else
                      if comptypes(charptr,lsp) then begin
                        if debug then begin
                          getbounds(lsp, lmin, lmax);
                          gen2(51(*ldc*),6,lmin);
                          gen2(51(*ldc*),6,lmax);
                          if fld then gen1(30(*csp*),77(*rcbf*))
                          else gen1(30(*csp*),41(*rcb*))
                        end else if fld then gen1(30(*csp*),78(*rdcf*))
                                 else gen1(30(*csp*),5(*rdc*))
                      end else if stringt(lsp) then begin
                        if fld then gen1(30(*csp*),79(*rdsf*))
                        else if spad then gen1(30(*csp*),80(*rdsp*))
                        else begin
                          if cststr then gen1(30(*csp*),86(*rdsc*))
                          else gen1(30(*csp*),73(*rds*))
                        end
                      end else error(153)
                else error(116);
            end else begin { binary file }
              if not comptypes(gattr.typtr,lsp^.filtype) then error(129);
              gen2(51(*ldc*),1,lsp^.filtype^.size);
              gen1(30(*csp*),35(*rbf*))
            end;
            test := sy <> comma;
            if not test then insymbol
          until test;
          if sy = rparent then insymbol else error(4)
        end
      else begin
        if not inputptr^.hdr then error(175);
        if lkey = 5 then error(116);
        gen1(37(*lao*),inputptr^.vaddr);
        { store default file address to temp }
        gettmp(filadr, ptrsize, false);
        gen2t(56(*str*),level,filadr,nilptr);
      end;
      if lkey = 11 then begin
        { push file from temp for readln }
        gen2t(54(*lod*),level,filadr,nilptr);
        gen1(30(*csp*),21(*rln*))
      end;
      { free the file temp }
      puttmp(filadr)
    end (*read*) ;

    procedure writeprocedure;
      var lsp,lsp1: stp; default, default1: boolean; llkey: 1..15;
          len:addrrange;
          txt: boolean; { is a text file }
          byt: boolean; { is a byte file }
          deffil: boolean; { default file was loaded }
          test: boolean;
          r: integer; { radix of print }
          spad: boolean; { write space padded string }
          ledz: boolean; { use leading zeros }
          rdf: integer; { default field of real }
          tmpoff: stkoff; { temp for sreal }
          onstk: boolean; { expression result on stack }
          filadr: stkoff; { temp for file address }
          firstparam: boolean; { processing first parameter }
          lsize: addrrange;
    begin llkey := lkey; txt := true; deffil := true; byt := false;
      filadr := 0;
      if sy = lparent then
      begin insymbol; chkhdr;
      expression(fsys + [comma,colon,rparent,hexsy,octsy,binsy], false);
      onstk := gattr.kind = expr;
      lsp := gattr.typtr; test := false;
      if lsp <> nil then
        if lsp^.form = files then
          with gattr, lsp^ do
            begin lsp1 := lsp;
              txt := lsp = textptr;
              if not txt then begin
                if lkey = 12 then error(116);
                byt := isbyte(lsp^.filtype)
              end;
              loadaddress; deffil := false;
              { store file address to temp }
              gettmp(filadr, ptrsize, false);
              gen2t(56(*str*),level,filadr,nilptr);
              if sy = rparent then
                begin if llkey = 6 then error(116);
                  test := true
                end
              else
                if sy <> comma then
                  begin error(116); skip(fsys+[comma,rparent]) end;
              if sy = comma then
                begin insymbol;
                  expression(fsys+[comma,colon,rparent,hexsy,octsy,binsy],
                             false);
                  onstk := gattr.kind = expr
                end
              else test := true
            end
        else if not outputptr^.hdr then error(176);
      { if default file, allocate temp before loop }
      if deffil then begin
        gen1(37(*lao*),outputptr^.vaddr);
        gettmp(filadr, ptrsize, false);
        gen2t(56(*str*),level,filadr,nilptr);
        deffil := false
      end;
      firstparam := true;
      if not test then
      repeat
        if firstparam then begin
          { First param: gattr from pre-loop expression() call.
            Value may already be on stack from expression(). }
        end else begin
          { Subsequent params: load file first, then parse param }
          gen2t(54(*lod*),level,filadr,nilptr);
          expression(fsys + [comma,colon,rparent,hexsy,octsy,binsy],
                     false);
          onstk := gattr.kind = expr
        end;
        lsp := gattr.typtr;
        if lsp <> nil then
          if lsp^.form <= subrange then load else loadaddress;
        lsp := basetype(lsp); { remove any subrange }
        if stringt(lsp) and not complext(lsp) then begin
          len := lsp^.size div charmax;
          gen2(51(*ldc*),1,len);
          gen1(72(*swp*),stackelsize); { swap ptr and len }
          gen2(124(*mpc*),0,0)
        end;
        if firstparam then begin
          { First param: load file from temp and swap under param }
          if lsp <> nil then begin
            gen2t(54(*lod*),level,filadr,nilptr);
            lsize := lsp^.size; alignau(stackal, lsize);
            if lsp^.form <= subrange then gen1(72(*swp*),lsize)
            else
              if (lsp^.form = arrayc) or stringt(lsp) then
                gen1(72(*swp*),ptrsize*2)
              else gen1(72(*swp*),ptrsize)
          end;
          firstparam := false
        end;
        if txt then begin
          { check radix markers }
          r := 10;
          if sy = hexsy then begin r := 16; insymbol end
          else if sy = octsy then begin r := 8; insymbol end
          else if sy = binsy then begin r := 2; insymbol end;
          if (r <> 10) and (lsp <> intptr) and (lsp <> crdptr) and
             not lngt(lsp) then error(214);
          spad := false; { set no padded string }
          ledz := false; { set no leading zero }
          if sy = colon then
            begin insymbol;
              if (sy = mulop) and (op = mul) then begin
                spad := true; insymbol;
                if not stringt(lsp) then error(215)
              end else begin
                if sy = numsy then
                  begin chkstd; ledz := true; insymbol end;
                expression(fsys + [comma,colon,rparent], false);
                if gattr.typtr <> nil then
                  if not intct(gattr.typtr) then error(116);
                load; cvtint;
              end;
              default := false
            end
          else default := true;
          if sy = colon then
            begin insymbol;
              expression(fsys + [comma,rparent], false);
              if gattr.typtr <> nil then
                if basetype(gattr.typtr) <> intptr then error(116);
              if not realt(lsp) then error(124);
              load; default1 := false
            end else default1 := true;
          if lngt(lsp) then
            begin if default then gen2(51(*ldc*),1,intdeff);
              { longs take the radix as a parameter }
              gen2(51(*ldc*),1,r);
              if lsp = lcrdptr then begin
                if ledz then gen1(30(*csp*),123(*wkz*))
                else gen1(30(*csp*),122(*wrk*))
              end else begin
                if ledz then gen1(30(*csp*),121(*wlz*))
                else gen1(30(*csp*),120(*wrl*))
              end
            end
          else if lsp = crdptr then
            begin if default then gen2(51(*ldc*),1,intdeff);
              { cardinals take the radix as a parameter }
              gen2(51(*ldc*),1,r);
              if ledz then gen1(30(*csp*),117(*wuz*))
              else gen1(30(*csp*),116(*wru*))
            end
          else if lsp = intptr then
            begin if default then gen2(51(*ldc*),1,intdeff);
              if ledz then begin { leading zeros }
                if r = 10 then gen1(30(*csp*),69(*wiz*))
                else if r = 16 then gen1(30(*csp*),70(*wizh*))
                else if r = 8 then gen1(30(*csp*),71(*wizo*))
                else if r = 2 then gen1(30(*csp*),72(*wizb*))
              end else begin
                if r = 10 then gen1(30(*csp*),6(*wri*))
                else if r = 16 then gen1(30(*csp*),65(*wrih*))
                else if r = 8 then gen1(30(*csp*),66(*wrio*))
                else if r = 2 then gen1(30(*csp*),67(*wrib*))
              end
            end
          else
            if realt(lsp) then
              begin
                { an sreal has a lesser default field, which sets the
                  number of digits written }
                if lsp = srealptr then rdf := sreldeff else rdf := reldeff;
                if default1 then begin
                  if default then gen2(51(*ldc*),1,rdf);
                  gen1(30(*csp*),8(*wrr*))
                end else begin
                  if default then gen2(51(*ldc*),1,rdf);
                  gen1(30(*csp*),28(*wrf*))
                end
              end
            else
              if lsp = charptr then
                begin if default then gen2(51(*ldc*),1,chrdeff);
                  gen1(30(*csp*),9(*wrc*))
                end
              else
                if lsp = boolptr then
                  begin if default then gen2(51(*ldc*),1,boldeff);
                    gen1(30(*csp*),27(*wrb*))
                  end
                else
                  if lsp <> nil then
                    begin
                      if lsp^.form = scalar then error(236)
                      else
                        if stringt(lsp) then begin
                          if default and not spad then
                            { no field, need to duplicate len to make the 
                              field }
                              gen0(127(*cpl*)); { copy length }
                          if spad then gen1(30(*csp*),68(*wrsp*))
                          else gen1(30(*csp*),10(*wrs*));
                        end else error(116)
                    end
        end else begin { binary file }
          { the real types are given to each other }
          if rlmix(basetype(lsp1^.filtype),lsp) then
            begin cvtrl(basetype(lsp1^.filtype)); lsp := gattr.typtr end;
          if not comptypes(lsp1^.filtype,lsp) then error(129);
          if lsp <> nil then
            if ((lsp = intptr) or (lsp = crdptr)) and not byt then
              gen1(30(*csp*),31(*wbi*))
            else
              if lsp = srealptr then begin
                { an sreal is written from a temp, as a structure is }
                gettmp(tmpoff, srealsize, true);
                gen2t(56(*str*),level,tmpoff,srealptr);
                gen2(50(*lda*),level,tmpoff);
                gen2(51(*ldc*),1,srealsize);
                gen1(30(*csp*),30(*wbf*))
              end else
              if realt(lsp) then gen1(30(*csp*),32(*wbr*))
              else
                if lsp = charptr then gen1(30(*csp*),33(*wbc*))
                else
                  if lsp = boolptr then gen1(30(*csp*),34(*wbb*))
                  else
                    if lsp^.form <= subrange then begin
                      if byt then gen1(30(*csp*),48(*wbx*))
                      else gen1(30(*csp*),31(*wbi*))
                    end else begin
                            gen2(51(*ldc*),1,lsp1^.filtype^.size);
                            gen1(30(*csp*),30(*wbf*))
                          end
        end;
        test := sy <> comma;
        if not test then insymbol
      until test;
      if sy = rparent then insymbol else error(4)
      end else begin
        if not outputptr^.hdr then error(176);
        if lkey = 6 then error(116);
        gen1(37(*lao*),outputptr^.vaddr);
        { store default file address to temp }
        gettmp(filadr, ptrsize, false);
        gen2t(56(*str*),level,filadr,nilptr);
      end;
      if llkey = 12 then begin (*writeln*)
        { push file from temp for writeln }
        gen2t(54(*lod*),level,filadr,nilptr);
        gen1(30(*csp*),22(*wln*))
      end;
      { free the file temp }
      puttmp(filadr)
    end (*write*) ;

    procedure packprocedure;
      var lsp,lsp1: stp; lb, bs: integer; lattr: attr;
    begin variable(fsys + [comma,rparent], false); loadaddress;
      lsp := nil; lsp1 := nil; lb := 1; bs := 1;
      lattr := gattr;
      if gattr.typtr <> nil then
        with gattr.typtr^ do
          if form = arrays then
            begin lsp := inxtype; lsp1 := aeltype;
              if (inxtype = charptr) or (inxtype = boolptr) then lb := 0
              else if inxtype^.form = subrange then lb := inxtype^.min.ival;
              bs := aeltype^.size
            end
          else error(116);
      if sy = comma then insymbol else error(20);
      expression(fsys + [comma,rparent], false); load;
      if gattr.typtr <> nil then
        if gattr.typtr^.form <> scalar then error(116)
        else
          if not comptypes(lsp,gattr.typtr) then error(116);
      gen2(51(*ldc*),1,lb);
      gen0(21(*sbi*));
      gen2(51(*ldc*),1,bs);
      gen0(15(*mpi*));
      if sy = comma then insymbol else error(20);
      variable(fsys + [rparent], false); loadaddress;
      if gattr.typtr <> nil then
        with gattr.typtr^ do
          if form = arrays then
            begin
              if not comptypes(aeltype,lsp1) then error(116)
            end
          else error(116);
      if (gattr.typtr <> nil) and (lattr.typtr <> nil) then
        gen2(62(*pck*),gattr.typtr^.size,lattr.typtr^.size)
    end (*pack*) ;

    procedure unpackprocedure;
      var lsp,lsp1: stp; lattr,lattr1: attr; lb, bs: integer;
    begin variable(fsys + [comma,rparent], false); loadaddress;
      lattr := gattr;
      lsp := nil; lsp1 := nil; lb := 1; bs := 1;
      if gattr.typtr <> nil then
        with gattr.typtr^ do
          if form = arrays then lsp1 := aeltype
          else error(116);
      if sy = comma then insymbol else error(20);
      variable(fsys + [comma,rparent], false); loadaddress;
      lattr1 := gattr;
      if gattr.typtr <> nil then
        with gattr.typtr^ do
          if form = arrays then
            begin
              if not comptypes(aeltype,lsp1) then error(116);
              if (inxtype = charptr) or (inxtype = boolptr) then lb := 0
              else if inxtype^.form = subrange then lb := inxtype^.min.ival;
              bs := aeltype^.size;
              lsp := inxtype;
            end
          else error(116);
      if sy = comma then insymbol else error(20);
      expression(fsys + [rparent], false); load;
      if gattr.typtr <> nil then
        if gattr.typtr^.form <> scalar then error(116)
        else
          if not comptypes(lsp,gattr.typtr) then error(116);
      gen2(51(*ldc*),1,lb);
      gen0(21(*sbi*));
      gen2(51(*ldc*),1,bs);
      gen0(15(*mpi*));
      if (lattr.typtr <> nil) and (lattr1.typtr <> nil) then
        gen2(63(*upk*),lattr.typtr^.size,lattr1.typtr^.size)
    end (*unpack*) ;

    procedure newdisposeprocedure(disp: boolean);
      label 1;
      var lsp,lsp1,lsp2,lsp3: stp; varts: integer;
          lsize: addrrange; lval: valu; tagc: integer; tagrec: boolean;
          ct: boolean; cc,pc: integer;
    begin
      if disp then begin
        expression(fsys + [comma, rparent], false);
        load
      end else begin
        variable(fsys + [comma,rparent], false);
        loadaddress
      end;
      ct := false;
      if gattr.typtr <> nil then
        if gattr.typtr^.form = pointer then
          if gattr.typtr^.eltype <> nil then
            ct := gattr.typtr^.eltype^.form = arrayc;
      if ct then begin { container array }
        if disp then gen0(113(*vdd*))
        else begin lsp := gattr.typtr^.eltype;
          cc := containers(lsp); { find no. containers }
          pc := 0;
          while sy = comma do begin insymbol;
            expression(fsys+[comma,rparent], false); load;
            if gattr.typtr <> nil then
              if basetype(gattr.typtr) <> intptr then error(243);
            pc := pc+1;
            gen1(72(*swp*),ptrsize) { keep the var address on top }
          end;
          if pc <> cc then error(269);
          { issue vector init dynamic instruction }
          gen2(112(*vin*),pc,containerbase(lsp));
          { remove initializers, var addr }
          mesl(pc*intsize+adrsize)
        end
      end else begin
        lsp := nil; varts := 0; lsize := 0; tagc := 0; tagrec := false;
        if gattr.typtr <> nil then
          with gattr.typtr^ do
            if form = pointer then
              begin
                if eltype <> nil then
                  begin lsize := eltype^.size;
                    if eltype^.form = records then lsp := eltype^.recvar
                  end
              end
            else error(116);
        tagrec := taggedrec(lsp);
        while sy = comma do
          begin insymbol;constexpr(fsys + [comma,rparent],lsp1,lval);
            if not lval.intval then
                  begin lval.intval := true; lval.ival := 1 end;
            varts := varts + 1; lsp2 := lsp1;
            (*check to insert here: is constant in tagfieldtype range*)
            if lsp = nil then error(158)
            else
              if lsp^.form <> tagfld then error(162)
              else
                if lsp^.tagfieldp <> nil then
                  if stringt(lsp1) or (realt(lsp1)) then error(159)
                  else
                    if comptypes(lsp^.tagfieldp^.idtype,lsp1) then
                      begin
                        lsp3 := lsp; lsp1 := lsp^.fstvar;
                        while lsp1 <> nil do
                          with lsp1^ do
                            if varval.ival = lval.ival then
                              begin lsize := size; lsp := subvar;
                                if debug then begin
                                  if lsp3^.vart = nil then error(510);
                                  if lsp2=charptr then
                                    gen2(51(*ldc*),6,lsp3^.vart^[varval.ival])
                                  else
                                    gen2(51(*ldc*),1,lsp3^.vart^[varval.ival])
                                end;
                                tagc := tagc+1;
                                goto 1
                              end
                            else lsp1 := nxtvar;
                        lsize := lsp^.size; lsp := nil;
                      end
                    else error(116);
      1:  end (*while*) ;
        if debug and tagrec then gen2(51(*ldc*),1,tagc);
        gen2(51(*ldc*),1,lsize);
        if debug and tagrec then begin
          if lkey = 9 then gen1(30(*csp*),42(*nwl*))
          else gen1(30(*csp*),43(*dsl*));
          mesl(tagc*intsize)
        end else begin
          if lkey = 9 then gen1(30(*csp*),12(*new*))
          else gen1(30(*csp*),29(*dsp*))
        end
      end
    end (*newdisposeprocedure*) ;

    procedure absfunction;
    begin
      if gattr.typtr <> nil then
        if gattr.typtr = intptr then gen0(0(*abi*))
        else if gattr.typtr = crdptr then { a cardinal is its own absolute }
        else if gattr.typtr = lintptr then
          begin lngtmp; gen0(151(*abl*)); lngatr(lintptr) end
        else if gattr.typtr = lcrdptr then { as is a long cardinal }
        else
          if realt(gattr.typtr) then genrl(1(*abr*),gattr.typtr)
          else begin error(125); gattr.typtr := intptr end
    end (*abs*) ;

    procedure sqrfunction;
    var tmpoff: stkoff; lsp: stp;
    begin
      if gattr.typtr <> nil then
        if gattr.typtr = intptr then gen0(24(*sqi*))
        else if gattr.typtr = crdptr then begin
          { there is no square instruction for cardinal, it is multiplied
            by itself from a temp }
          gettmp(tmpoff, intsize, true);
          gen2t(56(*str*),level,tmpoff,intptr);
          gen2t(54(*lod*),level,tmpoff,intptr);
          gen2t(54(*lod*),level,tmpoff,intptr);
          gen0(134(*mpu*))
        end else if lngt(gattr.typtr) then begin
          { nor for the longs. The address is taken twice. }
          lsp := gattr.typtr;
          gettmp(tmpoff, ptrsize, true);
          gen2t(56(*str*),level,tmpoff,nilptr);
          gen2t(54(*lod*),level,tmpoff,nilptr);
          gen2t(54(*lod*),level,tmpoff,nilptr);
          lngtmp;
          if lsp = lcrdptr then gen0(144(*mpk*)) else gen0(139(*mpl*));
          lngatr(lsp)
        end else
          if realt(gattr.typtr) then genrl(25(*sqr*),gattr.typtr)
          else begin error(125); gattr.typtr := intptr end
    end (*sqr*) ;

    procedure truncfunction;
    begin
      if gattr.typtr <> nil then
        if not realt(gattr.typtr) then error(125);
      genrl(27(*trc*),gattr.typtr);
      gattr.typtr := intptr
    end (*trunc*) ;

    procedure roundfunction;
    begin
      if gattr.typtr <> nil then
        if not realt(gattr.typtr) then error(125);
      genrl(61(*rnd*),gattr.typtr);
      gattr.typtr := intptr
    end (*round*) ;

    procedure oddfunction;
    begin
      if gattr.typtr <> nil then
        if lngt(gattr.typtr) then begin
          { the low bit of a long is taken, as a cardinal }
          lngcst(1, 0); lngtmp; gen0(147(*anl*)); gen0(160(*ktu*))
        end else if (gattr.typtr <> intptr) and (gattr.typtr <> crdptr) then
          error(125);
      gen0(20(*odd*));
      gattr.typtr := boolptr
    end (*odd*) ;

    procedure ordfunction;
    begin
      cvtshr(intptr); { the ordinal of a long is it as an integer }
      cvtint; { the ordinal of a cardinal is it as an integer }
      if gattr.typtr <> nil then
        if gattr.typtr^.form >= pointer then error(125);
      gen0t(58(*ord*),gattr.typtr);
      gattr.typtr := intptr
    end (*ord*) ;

    procedure chrfunction;
    begin
      cvtshr(intptr); cvtint;
      if gattr.typtr <> nil then
        if gattr.typtr <> intptr then error(125);
      gen0(59(*chr*));
      gattr.typtr := charptr
    end (*chr*) ;

    procedure predsuccfunction;
    var lsp: stp;
    begin
      if gattr.typtr <> nil then
        if (gattr.typtr^.form <> scalar) and not lngt(gattr.typtr) then
          error(125);
      if lngt(gattr.typtr) then begin
        { nor is there one for the longs, one is added or subtracted }
        lsp := gattr.typtr; lngcst(1, 0); lngtmp;
        if lsp = lcrdptr then
          begin if lkey = 7 then gen0(143(*sbk*)) else gen0(142(*adk*)) end
        else
          begin if lkey = 7 then gen0(138(*sbl*)) else gen0(137(*adl*)) end;
        lngatr(lsp)
      end else if gattr.typtr = crdptr then begin
        { there is no increment or decrement instruction for cardinal }
        gen2(51(*ldc*),1,1);
        if lkey = 7 then gen0(133(*sbu*)) else gen0(132(*adu*))
      end else if lkey = 7 then gen1t(31(*dec*),1,gattr.typtr)
      else gen1t(34(*inc*),1,gattr.typtr)
    end (*predsucc*) ;

    procedure eofeolnfunction;
    begin
      if sy = lparent then
        begin insymbol; variable(fsys + [rparent], false);
          if sy = rparent then insymbol else error(4);
          loadaddress
        end
      else begin
        if not inputptr^.hdr then error(175);
        gen1(37(*lao*),inputptr^.vaddr);
        gattr.typtr := textptr
      end;
      if gattr.typtr <> nil then
        if gattr.typtr^.form <> files then error(125)
        else if (lkey = 10) and (gattr.typtr <> textptr) then error(116);
      if lkey = 9 then begin
        if gattr.typtr = textptr then gen1(30(*csp*),44(*eof*))
        else gen1(30(*csp*),45(*efb*))
      end else gen1(30(*csp*),14(*eln*));
        gattr.typtr := boolptr
    end (*eof*) ;

    procedure assignprocedure;
      var len: addrrange; lattr: attr;
    begin chkstd; chkhdr;
      variable(fsys+[comma,rparent], false); loadaddress;
      if gattr.typtr <> nil then
        if gattr.typtr^.form <> files then error(125);
      if sy = comma then insymbol else error(20);
      lattr := gattr;
      expression(fsys + [rparent], false); loadaddress;
      if not stringt(gattr.typtr) then error(208);
      if gattr.typtr <> nil then begin
        len := gattr.typtr^.size div charmax;
        if not complext(gattr.typtr) then begin
          gen2(51(*ldc*),1,len);
          gen1(72(*swp*),stackelsize); { swap ptr and len }
          gen2(124(*mpc*),0,0)
        end;
        if lattr.typtr = textptr then { text }
          gen1(30(*csp*),49(*asst*))
        else { binary }
          gen1(30(*csp*),59(*assb*))
      end
    end;

    procedure closeupdateappendprocedure;
    begin chkstd; chkhdr;
      variable(fsys+[rparent], false); loadaddress;
      if gattr.typtr <> nil then
        if gattr.typtr^.form <> files then error(125);
      if lkey = 20 then begin
        if gattr.typtr = textptr then { text }
          gen1(30(*csp*),50(*clst*))
        else { binary }
          gen1(30(*csp*),60(*clst*))
      end else if lkey = 24 then begin
        if gattr.typtr = textptr then error(262);
        gen1(30(*csp*),52(*upd*))
      end else begin
        if gattr.typtr = textptr then { text }
          gen1(30(*csp*),53(*appt*))
        else { binary }
          gen1(30(*csp*),61(*appb*))
      end
    end;

    procedure positionprocedure;
    begin chkstd; chkhdr;
      variable(fsys+[comma,rparent], false); loadaddress;
      if gattr.typtr <> nil then begin
        if gattr.typtr^.form <> files then error(125);
        if gattr.typtr = textptr then error(262);
      end;
      if sy = comma then insymbol else error(20);
      expression(fsys + [rparent], false); load;
      if gattr.typtr <> nil then
        if gattr.typtr <> intptr then error(125);
      gen1(30(*csp*),51(*pos*));
    end;

    procedure deleteprocedure;
    var len: addrrange;
    begin chkstd;
      expression(fsys + [rparent], false); loadaddress;
      if not stringt(gattr.typtr) then error(208);
      if gattr.typtr <> nil then begin
        if not complext(gattr.typtr) then begin
          len := gattr.typtr^.size div charmax;
          gen2(51(*ldc*),1,len);
          gen1(72(*swp*),stackelsize); { swap ptr and len }
          gen2(124(*mpc*),0,0)
        end;
        gen1(30(*csp*),54(*del*));
      end
    end;

    procedure changeprocedure;
    var len: addrrange;
    begin chkstd;
      expression(fsys + [comma,rparent], false); loadaddress;
      if not stringt(gattr.typtr) then error(208);
      if gattr.typtr <> nil then
        if not complext(gattr.typtr) then begin
          len := gattr.typtr^.size div charmax;
          gen2(51(*ldc*),1,len);
          gen1(72(*swp*),stackelsize); { swap ptr and len }
          gen2(124(*mpc*),0,0)
        end;
      if sy = comma then insymbol else error(20);
      expression(fsys + [rparent], false); loadaddress;
      if not stringt(gattr.typtr) then error(208);
      if gattr.typtr <> nil then
        if not complext(gattr.typtr) then begin
          len := gattr.typtr^.size div charmax;
          gen2(51(*ldc*),1,len);
          gen1(72(*swp*),stackelsize); { swap ptr and len }
          gen2(124(*mpc*),0,0)
        end;
      gen1(30(*csp*),55(*chg*));
    end;

    procedure lengthlocationfunction;
    begin chkstd; chkhdr;
      if sy = lparent then insymbol else error(9);
      variable(fsys+[rparent], false); loadaddress;
      if gattr.typtr <> nil then begin
        if gattr.typtr^.form <> files then error(125);
        if gattr.typtr = textptr then error(262);
      end;
      if lkey = 21 then gen1(30(*csp*),56(*len*))
      else gen1(30(*csp*),57(*loc*));
      if sy = rparent then insymbol else error(4);
      gattr.typtr := intptr
    end;

    procedure existsfunction;
    var len: addrrange;
    begin chkstd;
      if sy = lparent then insymbol else error(9);
      expression(fsys + [rparent], false); loadaddress;
      if not stringt(gattr.typtr) then error(208);
      if gattr.typtr <> nil then begin
        if not complext(gattr.typtr) then begin
          len := gattr.typtr^.size div charmax;
          gen2(51(*ldc*),1,len);
          gen1(72(*swp*),stackelsize); { swap ptr and len }
          gen2(124(*mpc*),0,0)
        end;
        gen1(30(*csp*),58(*exs*))
      end;
      if sy = rparent then insymbol else error(4);
      gattr.typtr := boolptr
    end;

    procedure haltprocedure;
    begin chkstd;
      gen1(30(*csp*),62(*hlt*))
    end;

    procedure assertprocedure;
    var len: addrrange;
    begin chkstd;
      expression(fsys+[comma,rparent], false); load;
      if gattr.typtr <> nil then
        if gattr.typtr <> boolptr then error(135);
      if sy = comma then begin insymbol;
        expression(fsys + [rparent], false); loadaddress;
        if not stringt(gattr.typtr) then error(208);
        if gattr.typtr <> nil then begin
          if not complext(gattr.typtr) then begin
            len := gattr.typtr^.size div charmax;
            gen2(51(*ldc*),1,len);
            gen1(72(*swp*),stackelsize); { swap ptr and len }
            gen2(124(*mpc*),0,0)
          end;
          gen1(30(*csp*),64(*asts*))
        end
      end else
        gen1(30(*csp*),63(*ast*))
    end;

    procedure throwprocedure;
    begin chkstd;
      variable(fsys+[rparent], false); loadaddress;
      if gattr.typtr <> nil then begin
        if gattr.typtr^.form <> exceptf then error(226);
      end;
      gen1(30(*csp*),85(*thw*))
    end;

    procedure referprocedure;
    var lcp: ctp; test: boolean;
    begin chkstd;
       { accept a comma separated list of identifiers }
       repeat
          if sy <> ident then begin
             error(2); skip(fsys + [comma,rparent])
          end else begin
             searchid([types,konst,vars,fixedt,field,func,proc],lcp);
             lcp^.refer := true;
             insymbol
          end;
          test := sy <> comma;
          if not test then insymbol
       until test
    end;

    procedure seterrprocedure;
    begin chkstd;
      expression(fsys + [rparent], false); load;
      if gattr.typtr <> nil then
        if gattr.typtr <> intptr then error(125);
      gen1(30(*csp*),115(*sete*));
    end;

    procedure maxfunction;
      var lattr: attr; lvl, lmn, lmx: integer; lsp, lsp1: stp; lvalu: valu;
          arrf: boolean;
    begin chkstd;
      if sy = lparent then insymbol else error(9);
      variable(fsys+[rparent,comma], false);
      lattr := gattr;
      { fixed array? guard the nil type separately -- Pascal does not
        short-circuit 'and', so the form test must not run when typtr is nil
        (e.g. the argument was not a variable) }
      arrf := false;
      if lattr.typtr <> nil then arrf := lattr.typtr^.form = arrays;
      if arrf then begin
        { fixed array: max is the static upper bound (last index) at the level.
          The level, if given, must be a constant since the geometry is static. }
        lvl := 1;
        if sy = comma then begin insymbol;
          constexpr(fsys + [rparent], lsp1, lvalu);
          if lvalu.intval then lvl := lvalu.ival else error(125)
        end;
        lsp := lattr.typtr; lmx := 0;
        while (lvl > 1) and (lsp <> nil) do
          if lsp^.form = arrays then begin lsp := lsp^.aeltype; lvl := lvl-1 end
          else lvl := 1;
        if lsp <> nil then if lsp^.form = arrays then if lsp^.inxtype <> nil then
          getbounds(lsp^.inxtype, lmn, lmx);
        { drop any address the selector loaded for an indirect reference }
        if lattr.access <> drct then gen1(71(*dmp*),ptrsize);
        gen2(51(*ldc*),1,lmx)
      end else begin
        { container: runtime length at the level }
        loadaddress;
        if lattr.typtr <> nil then
          if lattr.typtr^.form <> arrayc then error(273);
        if sy = comma then begin insymbol;
          expression(fsys + [rparent], false); load;
          if gattr.typtr <> nil then if gattr.typtr <> intptr then error(125)
        end else gen2(51(*ldc*),1,1); { default level 1 }
        gen1(106(*max*),containers(lattr.typtr))
      end;
      if sy = rparent then insymbol else error(4);
      gattr.typtr := intptr
    end;

    procedure callnonstandard(fcp: ctp; inherit: boolean);
      var nxt,lcp,fcpe,fcps,nxts: ctp; lsp: stp; lkind: idkind; lb: boolean;
          locpar, llc, soff: addrrange; varp: boolean; lsize: addrrange;
          frlab: integer; prcnt: integer; ovrl: boolean;
          test: boolean; match: boolean; e: boolean; mm: boolean;
          pasg: boolean; { is the write of a property }
          riplbl: integer; rp: ripptr; tmpoff: stkoff; lsize2: addrrange;
          stg: stp; { saves the set destined for }
    { This overload does not match, sequence to the next, same parameter.
      Set sets fcp -> new proc/func, nxt -> next parameter in new list. 
      fcp = nil, nxt = nil for no next found. }
    procedure nxtprc;
      var pc: integer; fcpn, fcpf: ctp;
      { compare parameter lists until current }
      function cmplst(pl1, pl2: ctp): boolean;
        var pc: integer;
      begin cmplst := false; pc := 1;
        while (pc < prcnt) and (pl1 <> nil) and (pl2 <> nil) and cmppar(pl1, pl2) do begin
          pl1 := pl1^.next;
          pl2 := pl2^.next;
          pc := pc+1
        end;
        { compared all list left }
        cmplst := pc = prcnt
      end;
    begin pc := 1;
      fcpn := fcp^.grpnxt; { go next proc/func, which may not exist }
      fcpf := nil; { set none found }
      while fcpn <> nil do begin { search next for match }
        if (isfunc and (fcpn^.klass = func)) or (not isfunc and (fcpn^.klass = proc)) then
          if cmplst(fcp^.pflist, fcpn^.pflist) then
            begin fcpf := fcpn; fcpn := nil end
          else fcpn := fcpn^.grpnxt { next group proc/func }
        else fcpn := fcpn^.grpnxt
      end;
      fcp := fcpf; nxt := nil; { set found/not found }
      if fcp <> nil then begin { recover parameter position in new list }
        nxt := fcp^.pflist;
        while pc < prcnt do begin if nxt <> nil then nxt := nxt^.next; pc := pc+1 end
      end
    end;
    begin { callnonstandard }
      pasg := prpasg; prpasg := false;
      soff := abs(topnew); { save stack net offset }
      fcpe := fcp; fcp := fcp^.grppar; locpar := 0;
      genlabel(frlab);
      while ((isfunc and (fcp^.klass <> func)) or 
             (not isfunc and (fcp^.klass <> proc))) and (fcp^.grpnxt <> nil) do
        fcp := fcp^.grpnxt;
      if isfunc and (fcp^.klass <> func) then error(292)
      else if not isfunc and (fcp^.klass <> proc) then error(293);
      prcnt := 1; ovrl := fcp^.grpnxt <> nil;
      with fcp^ do
        begin nxt := pflist; lkind := pfkind;
          { I don't know why these are dups, guess is a badly formed far call }
          if pfkind = actual then begin { it's a system call }
            if not sysrot then gensfr(frlab)
          end else gensfr(frlab) { its an indirect }
        end;
      if (sy = lparent) or pasg then
        begin llc := lc; insymbol;
          repeat lb := false; (*decide whether proc/func must be passed*)
            if nxt = nil then begin
              { out of parameters, try to find another overload }
              nxtprc;
              if fcp = nil then begin
                { dispatch error according to overload status }
                if ovrl then error(275) else error(126);
                fcp := fcpe
              end
            end;
            e := false;
            if (sy = ident) and (fcp^.grpnxt <> nil) then begin
              { next is id, and proc/func is overload, try proc/func parameter }
              match := false;
              searchidnenm([proc,func],lcp,mm);
              fcps := fcp; nxts := nxt;
              if (lcp <> nil) and (nxt <> nil) then 
                if lcp^.klass in [proc,func] then begin
                { Search matching overload. For proc/func parameters, we allow
                  all features of the target to match, including function
                  result. Note nxtprc can return an overload with fewer
                  parameters than the current position, leaving nxt nil; such
                  an overload cannot match a proc/func parameter. }
                repeat
                  if nxt <> nil then begin
                    if nxt^.klass = proc then begin
                      if cmpparlst(nxt^.pflist, lcp^.pflist) then match := true
                    end else if nxt^.klass = func then begin
                      if cmpparlst(nxt^.pflist, lcp^.pflist) then
                        if comptypes(lcp^.idtype,nxt^.idtype) then match := true
                    end
                  end;
                  if not match then nxtprc { no match get next overload }
                until match or (fcp = nil);
                { proc/func param not found, reset to previous place }
                if fcp = nil then begin fcp := fcps; nxt := nxts end
              end
            end;
            { match same thing for all procs/funcs }
            if nxt <> nil then lb := nxt^.klass in [proc,func];
            if lb then   (*pass function or procedure*)
              begin
                if sy <> ident then
                  begin error(2); skip(fsys + [comma,rparent]) end
                else if nxt <> nil then
                  begin
                    if nxt^.klass = proc then searchid([proc],lcp)
                    else
                      begin searchid([func],lcp);
                        { compare result types }
                        if not comptypes(lcp^.idtype,nxt^.idtype) then
                          if not e then error(128)
                      end;
                    { compare parameter lists }
                    if (nxt^.klass in [proc,func]) and
                       (lcp^.klass in [proc,func]) then
                      if not cmpparlst(nxt^.pflist, lcp^.pflist) then
                        if not e then error(189);
                    if lcp^.pfkind = actual then 
                      genlpa(lcp^.pfname,level-(level-lcp^.pflev))
                    else gen2(74(*lip*),level-(level-lcp^.pflev),lcp^.pfaddr);
                    locpar := locpar+ptrsize*2;
                    insymbol;
                    if not (sy in fsys + [comma,rparent]) then
                      begin error(6); skip(fsys + [comma,rparent]) end
                  end
              end (*if lb*)
            else
              begin varp := false;
                if nxt <> nil then varp := (nxt^.vkind = formal) and (nxt^.part <> ptview);
                { a set expression is destined for the parameter }
                stg := settgt; settgt := nil;
                if nxt <> nil then if nxt^.idtype <> nil then
                  if nxt^.idtype^.form = power then settgt := nxt^.idtype;
                expression(fsys + [comma,rparent], varp);
                settgt := stg;
                { find the appropriate overload }
                match := false;
                repeat
                  if (nxt <> nil) and (gattr.typtr <> nil) then
                    if nxt^.idtype <> nil then begin
                      if comptypes(nxt^.idtype, gattr.typtr) or 
                         { special rule: const char matches container }
                         ((nxt^.idtype^.form = arrayc) and 
                          chart(gattr.typtr) and (gattr.kind = cst)) then 
                        match := true
                      else if realt(nxt^.idtype) and
                              ((gattr.typtr = intptr) or
                               (gattr.typtr = crdptr) or
                               lngt(gattr.typtr)) then match := true
                      { integer and cardinal pass to each other by value }
                      else if (intcrd(nxt^.idtype, gattr.typtr) or
                               rlmix(nxt^.idtype, gattr.typtr)) and
                              ((nxt^.vkind = actual) or
                               (nxt^.part = ptview)) then match := true
                    end;
                    if not match then nxtprc { no match get next overload }
                until match or (fcp = nil);
                if fcp = nil then begin
                  { the value written to a property is not of its type }
                  if pasg then error(129)
                  else if ovrl then error(277) else error(189);
                  e := true; fcp := fcpe end;
                { override variable status for view parameter }
                if nxt <> nil then varp := (nxt^.vkind = formal) and not (nxt^.part = ptview);
                if varp and (gattr.kind <> varbl) then error(278);
                if gattr.typtr <> nil then
                  begin
                    if nxt <> nil then
                      begin lsp := nxt^.idtype;
                        if lsp <> nil then
                          begin
                            if (nxt^.vkind = actual) or (nxt^.part = ptview) then begin
                              if not comptypes(lsp,gattr.typtr) and not
                                 { special rule: const char matches container }
                                 ((nxt^.idtype^.form = arrayc) and 
                                  chart(gattr.typtr) and (gattr.kind = cst)) and not
                                 (realt(lsp) and 
                                  ((gattr.typtr = intptr) or
                                   (gattr.typtr = crdptr) or
                                   lngt(gattr.typtr))) and not
                                 intcrd(lsp,gattr.typtr) and not
                                 rlmix(lsp,gattr.typtr) then 
                                if not e then error(142);
                              if not structt(lsp) then
                                begin load;
                                  { convert between integer and cardinal, and
                                    cardinal to real }
                                  if intcrd(lsp,gattr.typtr) or
                                     rlmix(lsp,gattr.typtr) or
                                     (realt(lsp) and
                                      ((gattr.typtr = crdptr) or
                                       lngt(gattr.typtr))) then cvtasg(lsp);
                                  if debug then checkbnds(lsp);
                                  if realt(lsp)
                                     and (gattr.typtr = intptr) then
                                    begin genrl(10(*flt*),lsp);
                                      gattr.typtr := lsp
                                    end;
                                  locpar := locpar+lsp^.size;
                                  alignu(parmptr,locpar);
                                end
                              else if lngt(lsp) then
                                begin { a long is passed by its address }
                                  load; cvtasg(lsp);
                                  locpar := locpar+ptrsize;
                                  alignu(parmptr,locpar)
                                end
                              else if stringt(lsp) and ischrcst(gattr) then
                                begin { is char to string }
                                  gen2(51(*ldc*),1,1);
                                  gensca(chr(gattr.cval.ival));
                                  gen2(124(*mpc*),0,0);
                                  locpar := locpar+ptrsize*2;
                                  alignu(parmptr,locpar)
                                end else begin
                                  loadaddress;
                                  { a set is passed as one of the size of the
                                    parameter }
                                  if lsp^.form = power then begin
                                    if debug then checkbnds(lsp);
                                    setext(lsp)
                                  end;
                                  fixpar(lsp,gattr.typtr);
                                  if iscconv(fcp) then
                                    if stringt(lsp) then
                                      if gattr.typtr <> nil then
                                        gen1(131(*s2c*),gattr.typtr^.size);
                                  if lsp^.form = arrayc then
                                    locpar := locpar+ptrsize*2
                                  else locpar := locpar+ptrsize;
                                  alignu(parmptr,locpar)
                                end
                            end else begin
                              if gattr.kind = varbl then
                                begin if gattr.packcom then error(197);
                                  if gattr.tagfield then error(198);
                                  loadaddress;
                                  fixpar(lsp,gattr.typtr);
                                  if lsp^.form = arrayc then
                                    locpar := locpar+ptrsize*2
                                  else locpar := locpar+ptrsize;
                                  alignu(parmptr,locpar);
                                end
                              else error(154);
                              if (lsp^.form = arrayc) and not iso7185 then begin
                                if not comptypes(lsp, gattr.typtr)
                                   and not e then error(289)
                              end else if lsp <> gattr.typtr then
                                if not e then error(199)
                            end
                          end
                      end
                  end
              end;
            if nxt <> nil then nxt := nxt^.next;
            prcnt := prcnt+1;
            test := (sy <> comma) or pasg;
            if not test then insymbol;
          until test;
          { keep gettmp allocations from parameter evaluation in dataseg }
          if llc < lc then lc := llc;
          if not pasg then if sy = rparent then insymbol else error(4)
        end (*if lparent*);
      { not out of proto parameters, sequence until we are or there are no
        candidate overloads }
      if nxt <> nil then begin
        while (fcp <> nil) and (nxt <> nil) do begin
          nxtprc;
          if fcp = nil then if ovrl then error(277) else error(189)
        end
      end;
      if fcp = nil then begin if ovrl then error(277) else error(189); 
                              fcp := fcpe end;
      { find function result size }
      lsize := 0;
      if (fcp^.klass = func) and (fcp^.idtype <> nil) then begin
          lsize := fcp^.idtype^.size;
          alignu(parmptr,lsize)
      end;
      if prcode then begin prtlabel(frlab); writeln(prr,'=',lsize:1) end;
      if lkind = actual then
        begin if fcp = nil then if ovrl then error(275) else error(126);
          with fcp^ do
            begin
              if sysrot then gen1(30(*csp*),pfname)
              else begin
                if (pfattr = fpavirtual) or (pfattr = fpaoverride) then begin
                  if inherit then begin
                    fcp := ovrpf(fcp); if fcp = nil then error(516);
                    if fcp^.pfattr <> fpaoverride then error(507);
                    { inherited calls will never be far }
                    if fcp^.klass = func then
                      gencuvcvf(125(*cvf*), locpar, fcp^.pfvaddr,fcp,nil)
                    else
                      gencuvcvf(91(*cuv*), locpar, fcp^.pfvaddr,fcp,nil)
                  end else begin
                    lcp := fcp^.grppar;
                    if lcp^.pfvid <> nil then begin
                      if fcp^.klass = func then
                        gencuvcvf(125(*cvf*), locpar, lcp^.pfvid^.vaddr,fcp, lcp^.pfvid)
                      else
                        gencuvcvf(91(*cuv*), locpar, lcp^.pfvid^.vaddr,fcp, lcp^.pfvid)
                    end
                  end
                end else begin
                  if inherit then error(234);
                  if not fcp^.pext then
                    if fcp^.pfdeckind = declared then
                      if fcp^.pfkind = actual then
                        if fcp^.extern in [extpascal, extmodule] then
                          error(299);
                  if fcp^.klass = func then
                    gencupcuf(122(*cuf*),locpar,pfname,fcp)
                  else
                    gencupcuf(46(*cup*),locpar,pfname,fcp)
                end;
                mesl(-lsize);
                { for set function results, convert sfr stack data to temp address }
                if sett(fcp^.idtype) or lngt(fcp^.idtype) then begin
                  gettmp(tmpoff, lsize, true);
                  lsize2 := lsize; alignau(stackal, lsize2);
                  gen2(50(*lda*),level,tmpoff);
                  gen2(128(*sfs*),lsize,lsize2);
                  mesl(lsize2+ptrsize);
                  gen2(50(*lda*),level,tmpoff)
                end
              end
            end
        end
      else begin { call procedure or function parameter }
        gen2(50(*lda*),level-(level-fcp^.pflev),fcp^.pfaddr);
        if fcp^.klass = func then gencipcif(123(*cif*), fcp)
        else gencipcif(67(*cip*), fcp);
        { rip offset is a forward reference: the distance from the post-call
          stack position back to the caller's mark is display + data segment
          + expression depth + function result; the data segment is added at
          resolution }
        genlabel(riplbl);
        new(rp); rp^.next := riplst; rp^.lab := riplbl;
        rp^.off := level*ptrsize+lsize+soff; riplst := rp;
        gen1(32(*rip*),riplbl);
        mesl(locpar); { remove stack parameters }
        mesl(-lsize);
        { for set function results, convert sfr stack data to temp address }
        if sett(fcp^.idtype) or lngt(fcp^.idtype) then begin
          gettmp(tmpoff, lsize, true);
          lsize2 := lsize; alignau(stackal, lsize2);
          gen2(50(*lda*),level,tmpoff);
          gen2(128(*sfs*),lsize,lsize2);
          mesl(lsize2+ptrsize);
          gen2(50(*lda*),level,tmpoff)
        end
      end;
      gattr.typtr := fcp^.idtype
    end (*callnonstandard*) ;

  begin (*call*)
    { parameters are not vector operands }
    vms := vecmode; vecmode := false;
    if fcp^.pfdeckind = standard then
      begin lkey := fcp^.key; if inherit then error(233);
        if fcp^.klass = proc then
          begin
            if not(lkey in [5,6,11,12,17,29]) then
              if sy = lparent then insymbol else error(9);
            case lkey of
              1,2,
              3,4:    getputresetrewriteprocedure;
              17:     pageprocedure;
              5,11:   readprocedure;
              6,12:   writeprocedure;
              7:      packprocedure;
              8:      unpackprocedure;
              9,18:   newdisposeprocedure(lkey = 18);
              19:     assignprocedure;
              20, 24,
              25:     closeupdateappendprocedure;
              23:     positionprocedure;
              27:     deleteprocedure;
              28:     changeprocedure;
              29:     haltprocedure;
              30:     assertprocedure;
              31:     throwprocedure;
              32:     referprocedure;
              33:     seterrprocedure;

              10,13:  error(508)
            end;
            if not(lkey in [5,6,11,12,17,29]) then
              if sy = rparent then insymbol else error(4)
          end
        else
          begin
            if (lkey <= 8) or (lkey = 16) then
              begin
                if sy = lparent then insymbol else error(9);
                expression(fsys+[rparent], false); load
              end;
            case lkey of
              1:     absfunction;
              2:     sqrfunction;
              3:     truncfunction;
              16:    roundfunction;
              4:     oddfunction;
              5:     ordfunction;
              6:     chrfunction;
              7,8:   predsuccfunction;
              9,10:  eofeolnfunction;
              21,22: lengthlocationfunction;
              26:    existsfunction;
              32:    maxfunction;
            end;
            if (lkey <= 8) or (lkey = 16) then
              if sy = rparent then insymbol else error(4)
          end;
      end (*standard procedures and functions*)
    else begin callnonstandard(fcp,inherit); markline end;
    vecmode := vms
  end (*call*) ;

  function psize(sp: stp): addrrange;
  var ps: addrrange;
  begin ps := 0;
    if sp <> nil then begin
      if sp^.form = arrayc then ps := ptrsize*2
      else if not structt(sp) then ps := sp^.size
      else ps := ptrsize;
      alignu(parmptr, ps)
    end;
    psize := ps
  end;

  { call operator type with 1 parameter }
  procedure callop1(fcp: ctp);
    var frlab: integer; lsize: addrrange; locpar, locpars: addrrange;
        sp: stp;
  begin
    sp := partype(fcp, 1);
    genlabel(frlab); gensfr(frlab);
    { find uncoerced parameters size }
    locpars := psize(gattr.typtr);
    { find final parameters size }
    locpar := psize(sp);
    { find function result size }
    lsize := fcp^.idtype^.size;
    alignu(parmptr,lsize);
    { generate a stack hoist of parameters. Basically the common math on stack
      not formatted the same way as function calls, so we hoist the parameters
      over the mark, call and then drop the function result downwards. }
    if gattr.typtr <> nil then
        if (gattr.kind = expr) and structt(gattr.typtr) then
          gen1(118(*lsa*),lsize)
        else gen2(116(*cpp*),lsize,locpars);
    { do coercions }
    if realt(sp) and intt(gattr.typtr) then
      begin genrl(10(*flt*),sp); gattr.typtr := sp end
    else if rlmix(sp, gattr.typtr) then cvtrl(sp);
    fixpar(sp,gattr.typtr);
    if prcode then begin prtlabel(frlab); writeln(prr,'=',lsize:1) end;
    if fcp^.klass = func then gencupcuf(122(*cuf*),locpar,fcp^.pfname,fcp)
    else gencupcuf(46(*cup*),locpar,fcp^.pfname,fcp); { := operator is a proc }
    gen2(117(*cpr*),lsize,locpars);
    gattr.typtr := fcp^.idtype; gattr.nneg := false
  end;

  { call operator type with 2 parameters }
  { In a vector or matrix assignment, turn the access of a whole vector or
    matrix in gattr to that of its element at the indexes of the assignment.
    An operand (opr) is checked to be of the lengths of that assigned, where
    that is not known by its type. }
  procedure vecelem(opr: boolean);
  var sattr: attr; d: integer; tmpoff: stkoff; sp: stp; chk: boolean;

    { Find the length check of dimension d of the operand as a value that
      is zero, and add it to the index. It is made a part of the index so
      that it is carried out: a value that is found and then dumped is not. }
    procedure lenchk(d: integer);
    var tattr: attr; lmin, lmax: integer;
    begin
      if sattr.typtr^.form = arrayc then begin
        { the length of the container, against that assigned }
        tattr := gattr; gattr := sattr;
        if gattr.access = indrct then gen2t(54(*lod*),level,tmpoff,nilptr);
        loadaddress; gen2(51(*ldc*),1,d); gen1(106(*max*),vecdms);
        gattr := tattr;
        if vecfix then begin
          gen2t(45(*chk*),veclen[d],veclen[d],intptr);
          gen2(51(*ldc*),1,veclen[d])
        end else gen2t(54(*lod*),level,veclnt[d],intptr);
        gen0(21(*sbi*));
        if not vecfix then gen2t(45(*chk*),0,0,intptr)
      end else begin
        { fixed operand to a container }
        getbounds(sp^.inxtype, lmin, lmax); sp := sp^.aeltype;
        gen2t(54(*lod*),level,veclnt[d],intptr);
        gen2t(45(*chk*),lmax,lmax,intptr);
        gen2(51(*ldc*),1,lmax); gen0(21(*sbi*))
      end;
      gen0(2(*adi*))
    end;

    { Index the array accessed in gattr by the index of dimension d, as the
      selector does for [i]. The index is in the bounds by the type, and
      containers check it. }
    procedure vecindex(d: integer);
    var lattr: attr; lsize: addrrange; cc: integer;
    begin
      lattr := gattr; loadaddress;
      gen2t(54(*lod*),level,vecidx[d],intptr);
      if chk then lenchk(d);
      with lattr.typtr^ do begin
        if form = arrays then gen1t(31(*dec*),1,intptr);
        with gattr do begin
          if lattr.typtr^.form = arrays then typtr := aeltype
          else typtr := abstype;
          kind := varbl;
          access := indrct; idplmt := 0; packing := false;
          packcom := false; tagfield := false; ptrref := false;
          vartl := -1; pickup := false; dblptr := false
        end;
        if gattr.typtr <> nil then begin
          gattr.packcom := lattr.packing;
          gattr.packing := lattr.packing or gattr.typtr^.packing;
          lsize := gattr.typtr^.size;
          cc := containers(lattr.typtr);
          if form = arrays then gen1(36(*ixa*),lsize)
          else if cc = 1 then gen1(103(*cxs*),lsize)
          else begin
            gen2(104(*cxc*),cc,containerbase(gattr.typtr));
            if cc = 2 then gen0(108(*spc*))
          end
        end
      end
    end;

  begin
    sattr := gattr; sp := gattr.typtr; tmpoff := 0;
    chk := false;
    if opr and debug and (vectyp <> nil) then
      chk := (gattr.typtr^.form = arrayc) or not vecfix;
    if chk and (gattr.typtr^.form = arrayc) and (gattr.access = indrct) then
      begin
      { the access is used more than once, so an address that was found is
        kept }
      gettmp(tmpoff, ptrsize, true);
      gen2t(56(*str*),level,tmpoff,nilptr);
      gen2t(54(*lod*),level,tmpoff,nilptr)
    end;
    for d := 1 to vecdms do vecindex(d);
    veccnt := veccnt+1
  end;

  procedure callop2(fcp: ctp; var lattr: attr);
    var frlab: integer; lsize: addrrange;
        locpar, locpars, lpl, lpr, lpls, lprs: addrrange;
        lsp, rsp: stp; tattr: attr;
    { check actual type can be coerced into formal }
    function fungible(fsp,asp: stp): boolean;
    begin fungible := false;
      if (fsp <> nil) and (asp <> nil) then begin
        if realt(fsp) and intt(asp) then fungible := true
        else if rlmix(fsp, asp) then fungible := true
        else if ((fsp^.form = arrayc) and (asp^.form = arrays)) or
                ((fsp^.form = arrays) and (asp^.form = arrayc)) then
          fungible := true
      end
    end;
  begin
    lsp := partype(fcp, 1); rsp := partype(fcp, 2);
    genlabel(frlab); gensfr(frlab);
    { find uncoerced parameters size }
    lpls := psize(lattr.typtr); lprs := psize(gattr.typtr);
    locpars := lpls+lprs;
    { find final parameters size }
    lpl := psize(lsp); lpr := psize(rsp); locpar := lpl+lpr;
    { find function result size }
    lsize := 0;
    if fcp^.klass = func then begin
        lsize := fcp^.idtype^.size;
        alignu(parmptr,lsize)
    end;
    { generate a stack hoist of parameters. Basically the common math on stack
      not formatted the same way as function calls, so we hoist the parameters
      over the mark, call and then drop the function result downwards. }
    if fungible(lsp, lattr.typtr) or (lattr.kind = expr) or
       fungible(rsp, gattr.typtr) or (gattr.kind = expr) then begin
      { bring the parameters up and convert them one by one }
      if lattr.typtr <> nil then
        if (lattr.kind = expr) and structt(lattr.typtr) then
          gen1(118(*lsa*),lsize+lprs)
        else gen2(116(*cpp*),lsize+lprs,lpls);
      { do coercions }
      if realt(lsp) and intt(lattr.typtr) then
        begin genrl(10(*flt*),lsp); lattr.typtr := lsp end
      else if rlmix(lsp, lattr.typtr) then
        begin tattr := gattr; gattr := lattr; cvtrl(lsp); lattr := gattr;
              gattr := tattr end;
      fixpar(lsp,lattr.typtr);
      if gattr.typtr <> nil then
        if (gattr.kind = expr) and structt(gattr.typtr) then
          gen1(118(*lsa*),lsize+lpl)
        else gen2(116(*cpp*),lsize+lpl,lprs);
      { do coercions }
      if realt(rsp) and intt(gattr.typtr) then
        begin genrl(10(*flt*),rsp); gattr.typtr := rsp end
      else if rlmix(rsp, gattr.typtr) then cvtrl(rsp);
      fixpar(rsp,gattr.typtr);
    end else gen2(116(*cpp*),lsize,locpar); { get both params }
    if prcode then begin prtlabel(frlab); writeln(prr,'=',lsize:1) end;
    if fcp^.klass = func then gencupcuf(122(*cuf*),locpar,fcp^.pfname,fcp)
    else gencupcuf(46(*cup*),locpar,fcp^.pfname,fcp); { := operator is a proc }
    gen2(117(*cpr*),lsize,locpars);
    gattr.typtr := fcp^.idtype; gattr.nneg := false
  end;

  procedure expression(fsys: setofsys; threaten: boolean);
    var lattr: attr; lop: operatort; typind: char; lsize, lsizspc: addrrange;
        fcp: ctp; lschrcst, rschrcst, revcmp: boolean;
        lc, rc: char; vc: integer;

    procedure simpleexpression(fsys: setofsys; threaten: boolean);
      var lattr: attr; lop: operatort; fsy: symbol; fop: operatort; fcp: ctp;
          vc: integer;

      procedure term(fsys: setofsys; threaten: boolean);
        var lattr: attr; lop: operatort; fcp: ctp;
            vc: integer;

        procedure factor(fsys: setofsys; threaten: boolean);
          var lcp,fcp: ctp; lvp: csp; varpart: boolean; inherit: boolean;
              cstpart: csp; lsp: stp; tattr, rattr: attr; test: boolean;
              tmpoff: stkoff; vc: integer;
              ssz: integer; { size of the variable part of a set constructor }
              msz: integer; { size of a member of it }

          { place a member of a set constructor, a single value or a range
            that is loaded, in a set of the size found for it, and join that
            to the variable part of the constructor }
          procedure setmbr(fop: oprange);
          var nsz: integer;
          begin
            gettmp(tmpoff,msz,true);
            gen2(50(*lda*),level,tmpoff);
            gen1(fop,msz);
            if varpart then begin
              nsz := ssz; if msz > nsz then nsz := msz;
              gettmp(tmpoff,nsz,true);
              gen2(50(*lda*),level,tmpoff);
              gen3(28(*uni*),ssz,msz,nsz); ssz := nsz
            end else begin varpart := true; ssz := msz end;
            gattr.kind := varbl; gattr.access := indrct; gattr.idplmt := 0
          end;

        begin
          if not (sy in facbegsys) then
            begin error(58); skip(fsys + facbegsys);
              gattr.typtr := nil
            end;
          while sy in facbegsys do
            begin inherit := false;
              if sy = inheritedsy then begin insymbol; inherit := true;
                if not (sy in facbegsys) then
                begin error(58); skip(fsys + facbegsys);
                      gattr.typtr := nil end;
                if sy <> ident then error(233);
              end;
              if sy in facbegsys then case sy of
        (*id*)    ident:
                  begin searchid([types,konst,vars,fixedt,field,func,proc],lcp);
                    insymbol;
                    if inherit then prpinh(lcp);
                    if hasfunc(lcp) then
                      begin call(fsys,lcp, inherit, true);
                        with gattr do
                          begin kind := expr; nneg := false;
                            if typtr <> nil then begin
                              if typtr^.form=subrange then
                                typtr := typtr^.rangetype;
                              { set function results are address-based (temp addr on stack) }
                              if sett(typtr) or lngt(typtr) then
                                begin kind := varbl; access := indrct; idplmt := 0 end
                            end
                          end
                      end
                    else begin if inherit then error(233);
                      if lcp^.klass = konst then
                        with gattr, lcp^ do
                          begin typtr := idtype; kind := cst;
                            cval := values
                          end
                      else
                        if lcp^.klass = types then begin
                          { type convert/restrict }
                          chkstd;
                          { if simple undefined error and no () trailer,
                            then assume it is just an undefined id }
                          if (lcp <> utypptr) or (sy = lparent) then
                            if sy <> lparent then begin
                              { #256: a type identifier used where a value is
                                expected, with no '(' cast trailer }
                              error(396);
                              gattr.typtr := lcp^.idtype; gattr.kind := expr
                            end else begin
                              if lcp^.idtype <> nil then
                                if (lcp^.idtype^.form <> scalar) and
                                   (lcp^.idtype^.form <> subrange) and
                                   (lcp^.idtype^.form <> longs) then
                                error(223);
                              insymbol; expression(fsys + [rparent], false);
                              load;
                              if sy = rparent then insymbol else error(4);
                              if gattr.typtr <> nil then
                                if (gattr.typtr^.form <> scalar) and
                                   (gattr.typtr^.form <> subrange) and
                                   (gattr.typtr^.form <> longs) then
                                   error(224);
                              { a long converts only with the other integer
                                types }
                              if (lngt(lcp^.idtype) or lngt(gattr.typtr)) and
                                 not (numt(lcp^.idtype) and
                                      numt(gattr.typtr)) then error(224);
                              { convert between integer and cardinal }
                              if intcrd(lcp^.idtype, gattr.typtr) or
                                 rlmix(lcp^.idtype, gattr.typtr) or
                                 (realt(lcp^.idtype) and
                                  (gattr.typtr = crdptr)) then
                                cvtasg(lcp^.idtype)
                              { and an integer to a real }
                              else if realt(lcp^.idtype) and
                                      intt(gattr.typtr) then
                                genrl(10(*flt*), lcp^.idtype);
                              { bounds check to target type }
                              if not lngt(lcp^.idtype) then
                                checkbnds(lcp^.idtype);
                              gattr.typtr := lcp^.idtype; { retype }
                              gattr.nneg := false
                            end
                        end else
                          begin selector(fsys,lcp,false);
                            if threaten and (lcp^.klass = vars) then with lcp^ do begin
                              if vlev < level then threat := true;
                              if forcnt > 0 then error(195);
                              if part = ptview then error(290)
                            end;
                            { a whole vector in a vector assignment is its
                              element }
                            if vecmode then
                              if (gattr.typtr <> nil) and
                                 (gattr.kind = varbl) then
                                if arrayt(gattr.typtr) then
                                  if comptypes(vectyp, gattr.typtr) then
                                    vecelem(true);
                            if gattr.typtr<>nil then(*elim.subr.types to*)
                              with gattr,typtr^ do(*simplify later tests*)
                          end
                    end
                  end;
        (*cst*)   intconst:
                  begin
                    with gattr do
                      begin
                        { a number above maxint is a cardinal, and one
                          above that a long cardinal }
                        if not val.intval then typtr := lcrdptr
                        else if crdbig(val.ival) then typtr := crdptr
                        else typtr := intptr;
                        kind := cst; cval := val
                      end;
                    insymbol
                  end;
                  realconst:
                  begin
                    with gattr do
                      begin typtr := realptr; kind := cst;
                        cval := val
                      end;
                    insymbol
                  end;
                  stringconst:
                  begin
                    with gattr do
                      begin
                        if lgth = 1 then typtr := charptr
                        else
                          begin new(lsp,arrays); pshstc(lsp);
                            with lsp^ do
                              begin form:=arrays; aeltype := charptr;
                                packing := true; inxtype := nil; tmpl := -1;
                                size := lgth*charsize
                              end;
                            arrtmp(lsp); { output fixed template }
                            typtr := lsp
                          end;
                        kind := cst; cval := val
                      end;
                    insymbol
                  end;
        (* ( *)   lparent:
                  begin insymbol; expression(fsys + [rparent], false);
                    if sy = rparent then insymbol else error(4)
                  end;
        (*not*)   notsy:
                  begin vc := veccnt; insymbol; factor(fsys, false);
                    { vectors take only +, - and * }
                    if vecmode and (veccnt <> vc) then error(134);
                    if gattr.kind <> expr then
                      if gattr.typtr <> nil then
                        if not structt(gattr.typtr) then load else loadaddress;
                    fndopr1(notop, fcp);
                    if fcp <> nil then callop1(fcp) else begin
                      if lngt(gattr.typtr) and not iso7185 then begin
                        { not of a long cardinal is all of its bits
                          reversed. Of a long integer it is all but the
                          sign, and it cannot be negative. }
                        lsp := gattr.typtr;
                        if lsp = lcrdptr then lngcst(-1, -1)
                        else begin
                          if debug then gen0(161(*ltk*));
                          lngcst(-1, pmmaxint)
                        end;
                        lngtmp; gen0(149(*xrl*)); lngatr(lsp)
                      end else if (gattr.typtr = crdptr) and not iso7185 then begin
                        { not of a cardinal is all of its bits reversed }
                        gen2(51(*ldc*),1,-1); gen0u(83(*xor*))
                      end else if (gattr.typtr = boolptr) or
                         ((gattr.typtr = intptr) and not iso7185) then
                        gen0t(19(*not*),gattr.typtr)
                      else begin error(135); gattr.typtr := nil end;
                      gattr.nneg := false
                    end
                  end;
        (*[*)     lbrack:
                  begin insymbol; newset(cstpart); varpart := false;
                    ssz := setsize;
                    new(lsp,power); pshstc(lsp);
                    with lsp^ do
                      begin form:=power; elset:=nil;size:=setsize;
                            packing := false; matchpack := false end;
                    if sy = rbrack then
                      begin
                        with gattr do
                          begin typtr := lsp; kind := cst end;
                        insymbol
                      end
                    else
                      begin
                        repeat
                          expression(fsys + [comma,range,rbrack], false);
                          rattr.typtr := nil;
                          msz := mbrlen(gattr);
                          if sy = range then begin insymbol;
                            { if the left side is not constant, load it
                              and coerce it to integer now }
                            if gattr.kind <> cst then begin
                              load;
                              if not comptypes(gattr.typtr,intptr)
                              then gen0t(58(*ord*),gattr.typtr);
                            end;
                            tattr := gattr;
                            expression(fsys + [comma,rbrack], false);
                            rattr := gattr; gattr := tattr;
                            { the set holds either end of the range }
                            if mbrlen(rattr) > msz then msz := mbrlen(rattr)
                          end;
                          if gattr.typtr <> nil then
                            if (gattr.typtr^.form <> scalar) and
                               (gattr.typtr^.form <> subrange) then
                              begin error(136); gattr.typtr := nil end
                            else if realt(gattr.typtr) then
                              begin error(109); gattr.typtr := nil end
                            else
                              if comptypes(lsp^.elset,gattr.typtr) then
                                begin
                                  if rattr.typtr <> nil then begin { x..y form }
                                    if (rattr.typtr^.form <> scalar) and
                                       (rattr.typtr^.form <> subrange) then
                                      begin error(136); rattr.typtr := nil end
                                    else if realt(rattr.typtr) then
                                      begin error(109); rattr.typtr := nil end
                                    else
                                      if comptypes(lsp^.elset,rattr.typtr) then
                                        begin
                                          { constants go to the constant
                                            part, others are placed at run
                                            time }
                                          test := false;
                                          if (gattr.kind = cst) and
                                             (rattr.kind = cst) then begin
                                            if (rattr.cval.ival < setlow) or
                                               (gattr.cval.ival < setlow) then
                                              error(304)
                                            else test := true
                                          end;
                                          if test then
                                            setadd(cstpart, gattr.cval.ival,
                                                   rattr.cval.ival)
                                          else
                                            begin
                                              if gattr.kind = cst then begin
                                                load;
                                                if not comptypes(gattr.typtr,intptr)
                                                  then gen0t(58(*ord*),gattr.typtr)
                                              end;
                                              tattr := gattr; gattr := rattr;
                                              load;
                                              gattr := tattr;
                                              if not comptypes(rattr.typtr,intptr)
                                              then gen0t(58(*ord*),rattr.typtr);
                                              setmbr(64(*rgs*))
                                            end
                                        end
                                      else error(137)
                                  end else begin
                                    test := false;
                                    if gattr.kind = cst then begin
                                      if gattr.cval.ival < setlow then
                                        error(304)
                                      else test := true
                                    end;
                                    if test then
                                      setadd(cstpart, gattr.cval.ival,
                                             gattr.cval.ival)
                                    else
                                      begin load;
                                        if not comptypes(gattr.typtr,intptr)
                                        then gen0t(58(*ord*),gattr.typtr);
                                        setmbr(23(*sgs*))
                                      end
                                  end;
                                  lsp^.elset := gattr.typtr;
                                  gattr.typtr := lsp
                                end
                              else begin error(137); gattr.typtr := nil end;
                          test := sy <> comma;
                          if not test then insymbol
                        until test;
                        if sy = rbrack then insymbol else error(12)
                      end;
                    if varpart then
                      begin
                        if not cstnul(cstpart) then
                          begin
                            if cstptrix = cstoccmax then error(254)
                            else
                              begin cstptrix := cstptrix + 1;
                                cstptr[cstptrix] := cstpart;
                                gen2(51(*ldc*),5,cstptrix);
                                msz := cstlen(cstpart);
                                if ssz > msz then msz := ssz;
                                gettmp(tmpoff,msz,true);
                                gen2(50(*lda*),level,tmpoff);
                                gen3(28(*uni*),ssz,cstlen(cstpart),msz);
                                ssz := msz;
                                gattr.kind := varbl; gattr.access := indrct;
                                gattr.idplmt := 0
                              end
                          end;
                        { the set is of the size of its largest member }
                        lsp^.size := ssz
                      end
                    else
                      begin
                        { a constant is of the size its members need }
                        lsp^.size := cstlen(cstpart);
                        gattr.kind := cst;
                        gattr.cval.intval := false;
                        gattr.cval.valp := cstpart
                      end
                  end;
        (*nil*)   nilsy: with gattr do
                           begin typtr := nilptr; kind := cst;
                                 cval.intval := true;
                                 cval.ival := nilval;
                                 insymbol
                           end
              end (*case*) ;
              if not (sy in fsys) then
                begin error(6); skip(fsys + facbegsys) end
            end (*while*)
        end (*factor*) ;

      begin (*term*)
        vc := veccnt;
        factor(fsys + [mulop], threaten);
        while sy = mulop do
          begin
            if gattr.kind <> expr then
              if gattr.typtr <> nil then
                if not structt(gattr.typtr) then load else loadaddress;
            lattr := gattr; lop := op;
            insymbol; factor(fsys + [mulop], threaten);
            { vectors take only +, - and * }
            if vecmode and (veccnt <> vc) and not (lop in [mul,smul]) then
              error(134);
            if gattr.kind <> expr then
              if gattr.typtr <> nil then
                if not structt(gattr.typtr) then load else loadaddress;
            if (lattr.typtr <> nil) and (gattr.typtr <> nil) then
              if lngt(lattr.typtr) or lngt(gattr.typtr) then
                lngbin(lattr, lop)
              else case lop of
      (***)     mul: begin fndopr2(lop, lattr, fcp);
                  if fcp <> nil then callop2(fcp, lattr) else begin
                    intcrdopr(lattr, lop);
                    if (lattr.typtr=intptr) and (gattr.typtr=intptr)
                        then gen0(15(*mpi*))
                    else if (lattr.typtr=crdptr) and (gattr.typtr=crdptr)
                        then gen0(134(*mpu*))
                        else
                          begin
                            { convert either integer to real }
                            if lattr.typtr = intptr then
                              begin gen0(9(*flo*));
                                lattr.typtr := realptr
                              end
                            else
                              if gattr.typtr = intptr then
                                begin gen0(10(*flt*));
                                  gattr.typtr := realptr
                                end;
                            if realt(lattr.typtr) and
                               (lattr.typtr = gattr.typtr) then genrl(16(*mpr*),gattr.typtr)
                            else if (lattr.typtr^.form=power) and
                                    comptypes(lattr.typtr,gattr.typtr) then begin
                              setopr(12(*int*), lattr)
                            end
                            else begin error(134); gattr.typtr:=nil end
                          end
                  end
                end;
      (* /* *)  smul: begin fndopr2(lop, lattr, fcp);
                  if fcp <> nil then callop2(fcp, lattr) else begin
                    intcrdopr(lattr, lop);
                    if (lattr.typtr = intptr) and (gattr.typtr = intptr) then
                      gen0s(170(*mps*),'i')
                    else if (lattr.typtr = crdptr) and
                            (gattr.typtr = crdptr) then gen0s(170(*mps*),'u')
                    else begin error(134); gattr.typtr := nil end
                  end
                end;
      (* / *)   rdiv: begin fndopr2(lop, lattr, fcp);
                  if fcp <> nil then callop2(fcp, lattr) else begin
                    intcrdopr(lattr, lop);
                    { convert either integer or cardinal to real }
                    if gattr.typtr = intptr then
                      begin gen0(10(*flt*)); gattr.typtr := realptr end
                    else if gattr.typtr = crdptr then
                      begin gen0u(10(*flt*)); gattr.typtr := realptr end;
                    if lattr.typtr = intptr then
                      begin gen0(9(*flo*)); lattr.typtr := realptr end
                    else if lattr.typtr = crdptr then
                      begin gen0u(9(*flo*)); lattr.typtr := realptr end;
                    if realt(lattr.typtr) and
                       (lattr.typtr = gattr.typtr) then genrl(7(*dvr*),gattr.typtr)
                    else begin error(134); gattr.typtr := nil end
                  end
                end;
      (*div*)   idiv: begin fndopr2(lop, lattr, fcp);
                  if fcp <> nil then callop2(fcp, lattr) else begin
                    intcrdopr(lattr, lop);
                    if (lattr.typtr = intptr) and (gattr.typtr = intptr) then
                      gen0(6(*dvi*))
                    else if (lattr.typtr = crdptr) and
                            (gattr.typtr = crdptr) then gen0(135(*dvu*))
                    else begin error(134); gattr.typtr := nil end
                  end
                end;
      (*mod*)   imod: begin fndopr2(lop, lattr, fcp);
                  if fcp <> nil then callop2(fcp, lattr) else begin
                    intcrdopr(lattr, lop);
                    if (lattr.typtr = intptr) and (gattr.typtr = intptr) then
                      gen0(14(*mod*))
                    else if (lattr.typtr = crdptr) and
                            (gattr.typtr = crdptr) then gen0(136(*mdu*))
                    else begin error(134); gattr.typtr := nil end
                  end
                end;
      (*and*)   andop: begin fndopr2(lop, lattr, fcp);
                  if fcp <> nil then callop2(fcp, lattr) else begin
                    intcrdopr(lattr, lop);
                    if ((lattr.typtr = boolptr) and (gattr.typtr = boolptr)) or
                       ((lattr.typtr=intptr) and (gattr.typtr=intptr) and
                        not iso7185) then gen0(4(*and*))
                    else if (lattr.typtr=crdptr) and (gattr.typtr=crdptr) and
                            not iso7185 then gen0u(4(*and*))
                    else begin error(134); gattr.typtr := nil end
                  end
                end
              end (*case*)
            else gattr.typtr := nil
          end (*while*)
      end (*term*) ;

    begin (*simpleexpression*)
      vc := veccnt;
      fsy := sy; fop := op;
      if (sy = addop) and (op in [plus,minus]) then insymbol;
      term(fsys + [addop], threaten);
      if (fsy = addop) and (fop in [plus, minus]) then begin
        if gattr.kind <> expr then
            if gattr.typtr <> nil then
              if not structt(gattr.typtr) then load else loadaddress;
        fndopr1(fop, fcp);
        if fcp <> nil then callop1(fcp) else begin
          if lngt(gattr.typtr) then begin
            if fop = minus then begin
              { the negative of a long cardinal is a long integer }
              cvtlng(lintptr); lngtmp; gen0(150(*ngl*)); lngatr(lintptr)
            end
          end else if fop = minus then begin
            { the negative of a cardinal is an integer }
            cvtint;
            if gattr.typtr = intptr then gen0(17(*ngi*))
            else
              if realt(gattr.typtr) then genrl(18(*ngr*),gattr.typtr)
              else begin error(134); gattr.typtr := nil end;
            gattr.nneg := false
          end else begin
            if (gattr.typtr <> intptr) and (gattr.typtr <> crdptr) and
               (not realt(gattr.typtr)) then
              begin error(134); gattr.typtr := nil end
          end
        end
      end;
      while sy = addop do
        begin
          if gattr.kind <> expr then
            if gattr.typtr <> nil then
              if not structt(gattr.typtr) then load else loadaddress;
          lattr := gattr; lop := op;
          insymbol; term(fsys + [addop], threaten);
          { vectors take only +, - and * }
          if vecmode and (veccnt <> vc) and
             not (lop in [plus,minus,splus,sminus]) then error(134);
          if gattr.kind <> expr then
            if gattr.typtr <> nil then
              if not structt(gattr.typtr) then load else loadaddress;
          if (lattr.typtr <> nil) and (gattr.typtr <> nil) then
            if lngt(lattr.typtr) or lngt(gattr.typtr) then
              lngbin(lattr, lop)
            else case lop of
    (*/+,/-*)  splus,sminus: begin fndopr2(lop, lattr, fcp);
                 if fcp <> nil then callop2(fcp, lattr) else begin
                   intcrdopr(lattr, lop);
                   if (lattr.typtr = intptr) and (gattr.typtr = intptr) then begin
                     if lop = splus then gen0s(168(*ads*),'i')
                     else gen0s(169(*sbs*),'i')
                   end else if (lattr.typtr = crdptr) and
                               (gattr.typtr = crdptr) then begin
                     if lop = splus then gen0s(168(*ads*),'u')
                     else gen0s(169(*sbs*),'u')
                   end else begin error(134); gattr.typtr := nil end
                 end
               end;
    (*+,-*)    plus,minus: begin fndopr2(lop, lattr, fcp);
                 if fcp <> nil then callop2(fcp, lattr) else begin
                   intcrdopr(lattr, lop);
                   if (lattr.typtr = intptr) and (gattr.typtr = intptr) then begin
                     if lop = plus then gen0(2(*adi*)) else gen0(21(*sbi*))
                   end else if (lattr.typtr = crdptr) and
                               (gattr.typtr = crdptr) then begin
                     if lop = plus then gen0(132(*adu*)) else gen0(133(*sbu*))
                   end else begin
                     { convert either integer to real }
                     if lattr.typtr = intptr then
                       begin gen0(9(*flo*));
                         lattr.typtr := realptr
                       end
                     else
                       if gattr.typtr = intptr then
                         begin gen0(10(*flt*));
                           gattr.typtr := realptr
                         end;
                     if realt(lattr.typtr) and
                        (lattr.typtr = gattr.typtr) then begin
                       if lop = plus then genrl(3(*adr*),gattr.typtr) else genrl(22(*sbr*),gattr.typtr)
                     end else if (lattr.typtr^.form=power) and
                                 comptypes(lattr.typtr,gattr.typtr) then begin
                       if lop = plus then setopr(28(*uni*), lattr)
                       else setopr(5(*dif*), lattr)
                     end else begin error(134); gattr.typtr:=nil end
                   end
                 end
               end;
    (*or,xor*) orop, xorop: begin fndopr2(lop, lattr, fcp);
                 if fcp <> nil then callop2(fcp, lattr) else begin
                   intcrdopr(lattr, lop);
                   if ((lattr.typtr=boolptr) and (gattr.typtr=boolptr)) or
                      ((lattr.typtr=intptr) and (gattr.typtr=intptr) and
                       not iso7185) then begin
                      if lop = orop then gen0(13(*ior*)) else gen0(83(*ixor*))
                   end else if (lattr.typtr=crdptr) and (gattr.typtr=crdptr) and
                               not iso7185 then begin
                      if lop = orop then gen0u(13(*ior*)) else gen0u(83(*ixor*))
                   end else begin error(134); gattr.typtr := nil end
                 end
               end
            end (*case*)
          else gattr.typtr := nil
        end (*while*)
    end (*simpleexpression*) ;

  begin (*expression*)
    vc := veccnt;
    revcmp := false;
    simpleexpression(fsys + [relop], threaten);
    lschrcst := ischrcst(gattr);
      if lschrcst then lc := chr(gattr.cval.ival);
    if sy = relop then begin
      if gattr.typtr <> nil then
        if not structt(gattr.typtr) then load
        else loadaddress;
      lattr := gattr; lop := op;
      if (lop = inop) and (gattr.typtr <> nil) then begin
        { a cardinal is tested for membership as an integer }
        if gattr.typtr = crdptr then begin cvtint; lattr := gattr end;
        if not comptypes(gattr.typtr,intptr) and
          (gattr.typtr^.form <= subrange) then
            gen0t(58(*ord*),gattr.typtr)
      end;
      insymbol; simpleexpression(fsys, threaten);
      { vectors take only +, - and * }
      if vecmode and (veccnt <> vc) then error(134);
      rschrcst := ischrcst(gattr);
      if rschrcst then rc := chr(gattr.cval.ival);
      if gattr.typtr <> nil then
        if not structt(gattr.typtr) then load
        else loadaddress;
      if (lattr.typtr <> nil) and (gattr.typtr <> nil) then begin
        fndopr2(lop, lattr, fcp);
        if fcp <> nil then callop2(fcp, lattr) else begin
          if lop = inop then
            if gattr.typtr^.form = power then
              if comptypes(lattr.typtr,gattr.typtr^.elset) then
                gen1(11(*inn*),gattr.typtr^.size)
              else begin error(129); gattr.typtr := nil end
            else begin error(130); gattr.typtr := nil end
          else if lngt(lattr.typtr) or lngt(gattr.typtr) then
            lngcmp(lattr, lop)
          else
            begin
              intcrdopr(lattr, lop); { reconcile integer and cardinal }
              { convert either integer to real }
              if lattr.typtr <> gattr.typtr then
                if lattr.typtr = intptr then
                  begin gen0(9(*flo*));
                    lattr.typtr := realptr
                  end
                else
                  if gattr.typtr = intptr then
                    begin gen0(10(*flt*));
                      gattr.typtr := realptr
                    end;
              if comptypes(lattr.typtr,gattr.typtr) or
                 (lschrcst and (gattr.typtr^.form = arrayc)) or
                 ((lattr.typtr^.form = arrayc) and rschrcst) then
                begin lsize := lattr.typtr^.size;
                  typind := ' ';
                  case lattr.typtr^.form of
                    scalar:
                      if lschrcst and (gattr.typtr^.form = arrayc) then
                        begin
                          { load char ptr under }
                          gen2(51(*ldc*),1,1);
                          gensca(lc);
                          gen2(124(*mpc*),0,0);
                          typind := 'v';
                          revcmp := true
                        end
                      else if realt(lattr.typtr) then
                        typind := rltypind(lattr.typtr)
                      else
                        if lattr.typtr = boolptr then typind := 'b'
                        else
                          if lattr.typtr = charptr then typind := 'c'
                          { cardinals are equal as integers are, but have
                            their own order }
                          else if (lattr.typtr = crdptr) and
                                  not (lop in [neop,eqop]) then typind := 'u'
                          else typind := 'i';
                    pointer:
                      begin
                        if lop in [ltop,leop,gtop,geop] then error(131);
                        typind := 'a'
                      end;
                    power:
                      begin if lop in [ltop,gtop] then error(132);
                        typind := 's';
                        setcl := lattr.typtr^.size; setcr := gattr.typtr^.size
                      end;
                    arrays, arrayc:
                      begin
                        if not stringt(lattr.typtr) then error(134);
                        if rschrcst and (lattr.typtr^.form = arrayc) then begin 
                          gen1(71(*dmp*),intsize); { discard char }
                          { rationalize character }
                          gen2(51(*ldc*),1,1);
                          gensca(rc);
                          gen2(124(*mpc*),0,0);
                          typind := 'v'
                        end else begin
                          lsizspc := lsize; alignu(parmptr,lsizspc);
                          if (lattr.typtr^.form = arrayc) or
                             (gattr.typtr^.form = arrayc) then typind := 'v'
                          else typind := 'm';
                          containerop(lattr); { rationalize binary container }
                        end
                      end;
                    records:
                      begin
                        error(134);
                        typind := 'm'
                      end;
                    files:
                      begin error(133); typind := 'f' end
                  end;
                  if typind <> ' ' then if revcmp then begin 
                    case lop of
                      { reverse flipped operands }
                      ltop: gen2(49(*grt*),ord(typind),lsize);
                      leop: gen2(48(*geq*),ord(typind),lsize);
                      gtop: gen2(53(*les*),ord(typind),lsize);
                      geop: gen2(52(*leq*),ord(typind),lsize);
                      neop: gen2(55(*neq*),ord(typind),lsize);
                      eqop: gen2(47(*equ*),ord(typind),lsize)
                    end;
                    gen1(72(*swp*),intsize); { swap for previous const }
                    gen1(71(*dmp*),ptrsize) { dump it }
                  end else case lop of
                    ltop: gen2(53(*les*),ord(typind),lsize);
                    leop: gen2(52(*leq*),ord(typind),lsize);
                    gtop: gen2(49(*grt*),ord(typind),lsize);
                    geop: gen2(48(*geq*),ord(typind),lsize);
                    neop: gen2(55(*neq*),ord(typind),lsize);
                    eqop: gen2(47(*equ*),ord(typind),lsize)
                  end
                end
              else error(129)
            end;
          gattr.typtr := boolptr; gattr.kind := expr
        end
      end
    end (*sy = relop*)
  end (*expression*) ;

  procedure body(fsys: setofsys; fprocp: ctp); forward;

  procedure declare(fsys: setofsys);
    var lsy: symbol;
        { the property in declaration: the read function and the one it
          completes or overrides, its name and type, and how it was
          declared }
        prprd, prpprv: ctp; prpids: idstr; prptyp: stp;
        prpfwn, prpextn: boolean; prpxtn: extkindt;

    { resolve all pointer references in the forward list }
    procedure resolvep;
    var ids: idstr; lcp1, lcp2: ctp; mm, fe: boolean;
    begin
      ids := id;
      fe := true;
      while fwptr <> nil do begin
        lcp1 := fwptr;
        fwptr := lcp1^.next;
        strassfv(id, lcp1^.name);
        searchidnenm([types], lcp2, mm);
        if lcp2 <> nil then begin
          lcp1^.idtype^.eltype := lcp2^.idtype;
          lcp2^.refer := true;
        end else begin
          if fe then begin error(117); writeln(output) end;
          write('*** undefined type-id forward reference: ');
          writev(output, lcp1^.name, prtlln); writeln;
          fe := false
        end;
        putnam(lcp1)
      end;
      id := ids
    end;

    procedure typ(fsys: setofsys; var fsp: stp; var fsize: addrrange);
      var lsp,lsp1,lsp2: stp; oldtop: disprange; lcp: ctp;
          lsize,displ: addrrange; lmin,lmax, span: integer;
          test: boolean; ispacked: boolean; lvalu: valu;

      procedure simpletype(fsys:setofsys; var fsp:stp; var fsize:addrrange);
        var lsp,lsp1: stp; lcp,lcp1: ctp; ttop: disprange;
            lcnt: integer; lvalu: valu; t: integer;

        { Find the base type of subrange lsp, whose range type is the type
          of its lower bound, given the type of its upper bound. The types
          must be the same, but for integer and cardinal, which mix: the
          subrange is of cardinal if it reaches above maxint, and otherwise
          of integer, whatever the types of the constants that gave the
          bounds. }
        procedure subbase(lsp, lsp1: stp);
        begin
          with lsp^ do
            if ((rangetype = intptr) or (rangetype = crdptr)) and
               ((lsp1 = intptr) or (lsp1 = crdptr)) then begin
              if (lsp1 = crdptr) and crdbig(max.ival) then begin
                { reaches above maxint, and so cannot start below 0 }
                if (rangetype = intptr) and (min.ival < 0) then
                  begin error(107); min.ival := 0 end;
                rangetype := crdptr
              end else begin
                { within the integers, a lower bound above them is also
                  above the upper bound }
                if (rangetype = crdptr) and crdbig(min.ival) then
                  begin error(102); min.ival := max.ival end;
                rangetype := intptr
              end
            end else if rangetype <> lsp1 then error(107)
        end;

      begin fsize := 1;
        if not (sy in simptypebegsys) then
          begin error(1); skip(fsys + simptypebegsys) end;
        if sy in simptypebegsys then
          begin
            if sy = lparent then
              begin ttop := top;   (*decl. consts local to innermost block*)
                while display[top].occur <> blck do top := top - 1;
                new(lsp,scalar,declared); pshstc(lsp);
                with lsp^ do
                  begin form := scalar; size := intsize; scalkind := declared;
                    packing := false
                  end;
                lcp1 := nil; lcnt := 0;
                repeat insymbol;
                  if sy = ident then
                    begin new(lcp,konst); ininam(lcp);
                      with lcp^ do
                        begin klass := konst; strassvf(name, id); idtype := lsp;
                          next := lcp1; values.intval := true;
                          values.ival := lcnt;
                        end;
                      enterid(lcp);
                      lcnt := lcnt + 1;
                      lcp1 := lcp; insymbol
                    end
                  else error(2);
                  if not (sy in fsys + [comma,rparent]) then
                    begin error(6); skip(fsys + [comma,rparent]) end
                until sy <> comma;
                lsp^.fconst := lcp1; top := ttop;
                if sy = rparent then insymbol else error(4);
                { resize for byte if needed }
                if isbyte(lsp) then lsp^.size := 1;
                fsize := lsp^.size
              end
            else
              begin
                if sy = ident then
                  begin searchid([types,konst],lcp);
                    insymbol;
                    if lcp^.klass = konst then
                      begin new(lsp,subrange); pshstc(lsp);
                        with lsp^, lcp^ do
                          begin form := subrange; rangetype := idtype;
                            if stringt(rangetype) then
                              begin error(148); rangetype := nil end;
                            if realt(rangetype) then
                              begin error(109); rangetype := nil end;
                            if not values.intval then
                              begin min.intval := true; min.ival := 1 end
                            else min := values;
                            size := intsize; packing := false
                          end;
                        if sy = range then insymbol else error(30);
                        constexpr(fsys,lsp1,lvalu);
                        if not lvalu.intval then
                          begin lsp^.max.intval := true; lsp^.max.ival := 1 end
                        else lsp^.max := lvalu;
                        subbase(lsp, lsp1);
                        if isbyte(lsp) then lsp^.size := 1
                      end
                    else
                      begin lsp := lcp^.idtype;
                        if lsp <> nil then fsize := lsp^.size
                      end
                  end (*sy = ident*)
                else
                  begin new(lsp,subrange); pshstc(lsp);
                    lsp^.form := subrange; lsp^.packing := false;
                    constexpr(fsys + [range],lsp1,lvalu);
                    if stringt(lsp1) then
                      begin error(148); lsp1 := nil end;
                    if realt(lsp1) then begin error(109); lsp1 := nil end;
                    with lsp^ do begin
                      rangetype:=lsp1;
                      if lvalu.intval then min:=lvalu else
                        begin min.intval := true; min.ival := 1 end;
                      size:=intsize
                    end;
                    if sy = range then insymbol else error(30);
                    constexpr(fsys,lsp1,lvalu);
                    if lvalu.intval then lsp^.max := lvalu
                    else begin lsp^.max.intval := true; lsp^.max.ival := 1 end;
                    subbase(lsp, lsp1);
                    if isbyte(lsp) then lsp^.size := 1;
                    fsize := lsp^.size
                  end;
                if lsp <> nil then
                  with lsp^ do
                    if form = subrange then begin
                      if rangetype <> nil then
                        if realt(rangetype) then
                          begin error(109); rangetype := intptr end;
                      if ((rangetype = crdptr) and
                          not crdleq(min.ival, max.ival)) or
                         ((rangetype <> crdptr) and
                          (min.ival > max.ival)) then
                        begin error(102);
                          { swap to fix and suppress further errors }
                          t := min.ival; min.ival := max.ival; max.ival := t
                        end
                    end
              end;
            fsp := lsp;
            if not (sy in fsys) then
              begin error(6); skip(fsys) end
          end
            else fsp := nil
      end (*simpletype*) ;

      procedure fieldlist(fsys: setofsys; var frecvar: stp; vartyp: stp;
                          varlab: ctp; lvl: integer; var fstlab: ctp);
        var lcp,lcp1,lcp2,nxt,nxt1: ctp; lsp,lsp1,lsp2,lsp3,lsp4: stp;
            minsize,maxsize,lsize: addrrange; lvalu,rvalu: valu;
            test: boolean; mm: boolean; varlnm, varcn, varcmx: varinx;
            varcof: boolean; tagp,tagl: ttp; mint, maxt: integer; ferr: boolean;
        procedure ordertag(var tp: ttp);
          var lp, p, p2, p3: ttp;
        begin
          if tp <> nil then begin
            lp := tp; tp := tp^.next; lp^.next := nil;
            while tp <> nil do begin
              p := tp;  tp := tp^.next; p^.next := nil; p2 := lp; p3 := nil;
              while (p^.ival > p2^.ival) and (p2^.next <> nil) do
                begin p3 := p2; p2 := p2^.next end;
              if p^.ival > p2^.ival then p2^.next := p
              else if p3 = nil then begin p^.next := lp; lp := p end
              else begin p^.next := p3^.next; p3^.next := p end
            end
          end;
          tp := lp
        end;
      begin nxt1 := nil; lsp := nil; fstlab := nil;
        if not (sy in (fsys+[ident,casesy])) then
          begin error(19); skip(fsys + [ident,casesy]) end;
        while sy = ident do
          begin nxt := nxt1;
            repeat
              if sy = ident then
                begin new(lcp,field); ininam(lcp);
                  if fstlab = nil then fstlab := lcp;
                  with lcp^ do
                    begin klass := field; strassvf(name, id); idtype := nil;
                      next := nxt; fldaddr := 0; varnt := vartyp;
                      varlb := varlab; tagfield := false; taglvl := lvl;
                      varsaddr := 0; varssize := 0; vartl := -1
                    end;
                  nxt := lcp;
                  enterid(lcp);
                  insymbol
                end
              else error(2);
              if not (sy in [comma,colon]) then
                begin error(6); skip(fsys + [comma,colon,semicolon,casesy])
                end;
              test := sy <> comma;
              if not test  then insymbol
            until test;
            if sy = colon then insymbol else error(5);
            typ(fsys + [casesy,semicolon],lsp,lsize);
            if lsp <> nil then
              if lsp^.form = arrayc then error(272);
            while nxt <> nxt1 do
              with nxt^ do
                begin alignu(lsp,displ);
                  idtype := lsp; fldaddr := displ;
                  nxt := next; displ := displ + lsize
                end;
            nxt1 := lcp;
            while sy = semicolon do
              begin insymbol;
                if not (sy in fsys + [ident,casesy,semicolon]) then
                  begin error(19); skip(fsys + [ident,casesy]) end
              end
          end (*while*);
        nxt := nil;
        while nxt1 <> nil do
          with nxt1^ do
            begin lcp := next; next := nxt; nxt := nxt1; nxt1 := lcp end;
        if sy = casesy then
          begin new(lsp,tagfld); pshstc(lsp);
            with lsp^ do
              begin form := tagfld; tagfieldp := nil; fstvar := nil;
                    packing := false; new(vart);
                    for varcn := 0 to varmax do vart^[varcn] := 0
              end;
            varlnm := 1; varcof := false; varcmx := 0;
            frecvar := lsp;
            insymbol;
            if sy = ident then
              begin
                { find possible type first }
                searchidnenm([types],lcp1,mm);
                { now set up as field id }
                new(lcp,field); ininam(lcp);
                with lcp^ do
                  begin klass:=field; strassvf(name, id); idtype := nil;
                    next := nil; fldaddr := displ; varnt := vartyp;
                    varlb := varlab; tagfield := true; taglvl := lvl;
                    varsaddr := 0; varssize := 0; vartl := -1
                  end;
                lsp^.tagfieldp := lcp;
                insymbol;
                if sy = colon then begin
                  enterid(lcp); insymbol;
                  if sy = ident then begin searchid([types],lcp1); insymbol end
                  else begin error(2); skip(fsys + [ofsy,lparent]); lcp1 := nil end
                end else begin
                   if lcp1 = nil then begin error(104); lcp1 := usclrptr end;
                   { If type only (undiscriminated variant), kill the id. }
                   if mm then error(103);
                   putstrs(lcp^.name); { release name string }
                   lcp^.name := nil { set no tagfield }
                end;
                if lcp1 <> nil then begin
                  lsp1 := lcp1^.idtype;
                  if lsp1 <> nil then
                    begin alignu(lsp1,displ);
                      lcp^.fldaddr := displ;
                      { only allocate field if named or if undiscriminated
                        tagfield checks are on }
                      if (lcp^.name <> nil) or chkudtf then
                        displ := displ+lsp1^.size;
                      if (lsp1^.form <= subrange) or stringt(lsp1) then
                        begin if realt(lsp1) then error(159)
                          else if stringt(lsp1) then error(159);
                          lcp^.idtype := lsp1
                        end
                      else error(110);
                    end
                  end
              end
            else begin error(2); skip(fsys + [ofsy,lparent]) end;
            lsp^.size := displ;
            if sy = ofsy then insymbol else error(8);
            lsp1 := nil; minsize := displ; maxsize := displ;
            tagl := nil;
            mint := -maxint; maxt := maxint;
            if lsp^.tagfieldp <> nil then
              if lsp^.tagfieldp^.idtype <> nil then begin
              if crdt(lsp^.tagfieldp^.idtype) then error(239)
              else begin
                getbounds(lsp^.tagfieldp^.idtype, mint, maxt);
                if maxt-mint+1 > varmax then error(239)
              end
            end;
            repeat lsp2 := nil;
              if not (sy in fsys + [semicolon]) then
              begin
                repeat constexpr(fsys + [comma,colon,lparent,range],lsp3,lvalu);
                  rvalu := lvalu; lsp4 := lsp3; if sy = range then begin chkstd;
                    insymbol; constexpr(fsys + [comma,colon,lparent],lsp4,rvalu)
                  end;
                  if lsp^.tagfieldp <> nil then begin
                    if not comptypes(lsp^.tagfieldp^.idtype,lsp3)then error(111);
                    if not comptypes(lsp^.tagfieldp^.idtype,lsp4)then error(111);
                  end;
                  { fix up for error processing }
                  if not lvalu.intval then
                    begin lvalu.intval := true; lvalu.ival := 1 end;
                  if not rvalu.intval then
                    begin rvalu.intval := true; rvalu.ival := 1 end;
                  if lvalu.ival > rvalu.ival then error(225);
                  repeat { case range }
                    gettag(tagp); tagp^.ival := lvalu.ival; tagp^.next := tagl;
                    tagl := tagp;
                    new(lsp3,variant); pshstc(lsp3);
                    with lsp3^ do
                      begin form := variant; varln := varlnm;
                            nxtvar := lsp1; subvar := lsp2; varval := lvalu;
                            caslst := lsp2; packing := false
                      end;
                    if (lvalu.ival >= 0) and (lvalu.ival <= varmax) then
                      lsp^.vart^[lvalu.ival] := varlnm; { set case to logical }
                    lsp4 := lsp1;
                    while lsp4 <> nil do
                      with lsp4^ do
                        begin
                          if varval.ival = lvalu.ival then error(178);
                          lsp4 := nxtvar
                        end;
                    lsp1 := lsp3; lsp2 := lsp3;
                    lvalu.ival := lvalu.ival+1 { next range value }
                  until lvalu.ival > rvalu.ival; { range is complete }
                  if lvalu.ival-1 > varcmx then varcmx := lvalu.ival-1;
                  if lvalu.ival > varmax then
                    { errors supressed for multiple overflows in list }
                    begin if not varcof then error(239); varcof := true end;
                  test := sy <> comma;
                  if not test then insymbol
                until test;
                if sy = colon then insymbol else error(5);
                if sy = lparent then insymbol else error(9);
                alignu(nilptr, displ); { max align all variants }
                if lcp <> nil then lcp^.varsaddr := displ;
                fieldlist(fsys + [rparent,semicolon],lsp2,lsp3,lcp, lvl+1,lcp2);
                if displ > maxsize then maxsize := displ;
                if lcp <> nil then lcp^.varssize := maxsize-lcp^.varsaddr;
                while lsp3 <> nil do
                  begin lsp4 := lsp3^.subvar; lsp3^.subvar := lsp2;
                    lsp3^.varfld := lcp2;
                    lsp3^.size := displ;
                    lsp3 := lsp4
                  end;
                if sy = rparent then
                  begin insymbol;
                    if not (sy in fsys + [semicolon]) then
                      begin error(6); skip(fsys + [semicolon]) end
                  end
                else error(4);
              end;
              varlnm := varlnm+1;
              test := sy <> semicolon;
              if not test then
                begin displ := minsize;
                      insymbol
                end
            until test;
            displ := maxsize;
            lsp^.fstvar := lsp1;
            lsp^.varts := 0;
            if lcp <> nil then begin
              if varcmx >= 0 then lsp^.varts := varcmx+1;
              { output LVN table. note each file gets a copy of this, near or 
                far. }
              write(prr, 'v',' ':7);
              genlabel(lcp^.vartl); prtlabelu(lcp^.vartl);
              write(prr, ' ', lsp^.varts:1);
              for varcn := 0 to lsp^.varts-1 do
                write(prr, ' ', lsp^.vart^[varcn]:1);
              writeln(prr)
            end;
            if lsp^.tagfieldp <> nil then begin
              ordertag(tagl);
              tagp := tagl; ferr := false;
              while (tagp <> nil) and (mint <= maxt) and not ferr do begin
                if tagp^.ival <> mint then begin error(200); ferr := true end
                else begin mint := mint+1; tagp := tagp^.next end
              end;
              if (mint <= maxt) and not ferr then error(200)
            end;
            while tagl <> nil do
              begin tagp := tagl; tagl := tagl^.next; puttag(tagp) end
          end
        else frecvar := nil
      end (*fieldlist*) ;

    begin (*typ*)
      lsp := nil;
      if not (sy in typebegsys) then
         begin error(10); skip(fsys + typebegsys) end;
      if sy in typebegsys then
        begin
          if sy in simptypebegsys then simpletype(fsys,fsp,fsize)
          else
    (*^*)     if sy = arrow then
              begin new(lsp,pointer); pshstc(lsp); fsp := lsp;
                with lsp^ do
                  begin form:=pointer; eltype := nil; size := ptrsize;
                        packing := false end;
                insymbol;
                if sy = ident then
                  begin { forward reference everything }
                    new(lcp,types); ininam(lcp);
                    with lcp^ do
                      begin klass := types; strassvf(name,id); idtype := lsp;
                        next := fwptr;
                      end;
                    fwptr := lcp;
                    insymbol;
                  end
                else error(2);
              end
            else
              begin
                ispacked := false; { set not packed by default }
                if sy = packedsy then
                  begin insymbol; ispacked := true; { packed }
                    if not (sy in typedels) then
                      begin
                        error(10); skip(fsys + typedels)
                      end
                  end;
    (*array*)     if sy = arraysy then
                  begin insymbol;
                    if (sy <> lbrack) and iso7185 then error(11);
                    if (sy = ofsy) and not iso7185 then begin
                      lsp1 := nil;
                      { process container array }
                      new(lsp,arrayc); pshstc(lsp);
                      with lsp^ do
                          begin form:=arrayc; abstype := lsp1;
                                packing := ispacked end;
                      lsp1 := lsp
                    end else if (sy <> lbrack) and not iso7185 then begin
                      { process Pascaline array }
                      lsp1 := nil;
                      repeat new(lsp,arrays); pshstc(lsp);
                        with lsp^ do
                          begin form:=arrays; aeltype := lsp1; inxtype := nil;
                                tmpl := -1; packing := ispacked end;
                        lsp1 := lsp;
                        constexpr(fsys+[comma,ofsy],lsp2,lvalu);
                        if lsp2 <> nil then if lsp2 <> intptr then error(15);
                        if not lvalu.intval then
                          begin lvalu.intval := true; lvalu.ival := 1 end;
                        if lvalu.ival <= 0 then
                          begin error(238); lvalu.ival := 1 end;
                        lsp1^.size := 0;
                        { build subrange type based on 1..n }
                        new(lsp2,subrange); pshstc(lsp2);
                          with lsp2^ do
                            begin form := subrange; rangetype := intptr;
                                  min.intval := true; min.ival := 1; 
                                  max.intval := true; max := lvalu end;
                        lsp^.inxtype := lsp2;
                        test := sy <> comma;
                        if not test then insymbol
                      until test
                    end else begin if sy = lbrack then insymbol;
                      { process ISO 7185 array }
                      lsp1 := nil;
                      repeat new(lsp,arrays); pshstc(lsp);
                        with lsp^ do
                          begin form:=arrays; aeltype := lsp1; inxtype := nil;
                                tmpl := -1; packing := ispacked end;
                        lsp1 := lsp;
                        simpletype(fsys + [comma,rbrack,ofsy],lsp2,lsize);
                        lsp1^.size := lsize;
                        if lsp2 <> nil then
                          if lsp2^.form <= subrange then
                            begin
                              if realt(lsp2) then
                                begin error(109); lsp2 := nil end
                              else
                                { a cardinal or a subrange of it reaches
                                  above maxint, as large as integer }
                                if (lsp2 = intptr) or crdt(lsp2) then
                                  begin error(149); lsp2 := nil end;
                              lsp^.inxtype := lsp2
                            end
                          else begin error(113); lsp2 := nil end;
                        test := sy <> comma;
                        if not test then insymbol
                      until test;
                      if sy = rbrack then insymbol else error(12)
                    end;
                    if sy = ofsy then insymbol else error(8);
                    typ(fsys,lsp,lsize);
                    repeat
                      with lsp1^ do begin
                        if lsp1^.form = arrays then begin
                          if lsp <> nil then 
                            if lsp^.form = arrayc then error(272);
                          lsp2 := aeltype; aeltype := lsp;
                          if inxtype <> nil then begin
                            getbounds(inxtype,lmin,lmax);
                            span := lmax-lmin+1;
                            if span < 1 then error(509);
                            if lsize > pmmaxint div span then
                              begin error(237); lsize := 1 end
                            else lsize := lsize*span;
                            size := lsize
                          end;
                          arrtmp(lsp1) { output fixed template }
                        end else
                          { note containers are only one deep, and have no size }
                          begin lsp2 := abstype; abstype := lsp; size := 0 end
                      end;
                      lsp := lsp1; lsp1 := lsp2
                    until lsp1 = nil
                  end
                else
    (*record*)      if sy = recordsy then
                    begin insymbol;
                      oldtop := top;
                      if top < displimit then
                        begin top := top + 1; inidsp(display[top]);
                              display[top].occur := rec
                        end
                      else error(250);
                      displ := 0;
                      fieldlist(fsys-[semicolon]+[endsy],lsp1,nil,nil,1,lcp);
                      new(lsp,records);
                      with lsp^ do
                        begin form := records; fstfld := display[top].fname;
                          display[top].fname := nil;
                          recvar := lsp1; size := displ;
                          packing := ispacked;
                          recyc := display[top].fstruct;
                          display[top].fstruct := nil
                        end;
                      putdsps(oldtop); top := oldtop;
                      { register the record late because of the purge above }
                      pshstc(lsp);
                      if sy = endsy then insymbol else error(13)
                    end
                  else
    (*set*)        if sy = setsy then
                      begin insymbol;
                        if sy = ofsy then insymbol else error(8);
                        simpletype(fsys,lsp1,lsize);
                        if lsp1 <> nil then
                          if lsp1^.form > subrange then
                            begin error(115); lsp1 := nil end
                          else
                            if realt(lsp1) then
                              begin error(114); lsp1 := nil end
                            else if (lsp1 = intptr) or crdt(lsp1) then
                              begin error(169); lsp1 := nil end
                            else
                              begin getbounds(lsp1,lmin,lmax);
                                { a set is of any size, from member 0 }
                                if lmin < setlow then
                                  begin error(169); lmax := sethigh end
                              end;
                        new(lsp,power); pshstc(lsp);
                        with lsp^ do
                          begin form:=power; elset:=lsp1; size:=setsize;
                                if lsp1 <> nil then size := setlen(lmax);
                                packing := ispacked; matchpack := true end;
                      end
                    else
    (*file*)        if sy = filesy then
                          begin insymbol;
                            if sy = ofsy then insymbol else error(8);
                            typ(fsys,lsp1,lsize);
                            if filecomponent(lsp1) then error(190);
                            new(lsp,files); pshstc(lsp);
                            with lsp^ do
                              begin form := files; filtype := lsp1;
                                 size := filesize+lsize; packing := ispacked
                              end
                          end
                    else fsp := nil;
                fsp := lsp
              end;
          if not (sy in fsys) then
            begin error(6); skip(fsys) end
        end
      else fsp := nil;
      if fsp = nil then fsize := 1 else fsize := fsp^.size
    end (*typ*) ;

    procedure labeldeclaration;
      var llp: lbp;
          test: boolean;
    begin
      repeat
        if (sy = intconst) or (sy = ident) then begin
          if sy = ident then chkstd;
          searchlabel(llp, top, sy = ident); { search preexisting label }
          if llp <> nil then error(166) { multideclared label }
          else newlabel(llp, sy = ident);
          insymbol
        end else if iso7185 then error(15) else error(22);
        if not ( sy in fsys + [comma, semicolon] ) then
          begin error(6); skip(fsys+[comma,semicolon]) end;
        test := sy <> comma;
        if not test then insymbol
      until test;
      if sy = semicolon then insymbol else error(14)
    end (* labeldeclaration *) ;

    procedure constdeclaration;
      var lcp: ctp; lsp: stp; lvalu: valu;
    begin
      if sy <> ident then
        begin error(2); skip(fsys + [ident]) end;
      while sy = ident do
        begin new(lcp,konst); ininam(lcp);
          with lcp^ do
            begin klass:=konst; strassvf(name, id); idtype := nil; next := nil;
              refer := false
            end;
          insymbol;
          if (sy = relop) and (op = eqop) then insymbol else error(16);
          constexpr(fsys + [semicolon],lsp,lvalu);
          enterid(lcp);
          lcp^.idtype := lsp; lcp^.values := lvalu;
          if sy = semicolon then
            begin insymbol;
              if not (sy in fsys + [ident]) then
                begin error(6); skip(fsys + [ident]) end
            end
          else error(14)
        end
    end (*constdeclaration*) ;

    procedure typedeclaration;
      var lcp: ctp; lsp: stp; lsize: addrrange;
    begin
      if sy <> ident then
        begin error(2); skip(fsys + [ident]) end;
      while sy = ident do
        begin new(lcp,types); ininam(lcp);
          with lcp^ do
            begin klass := types; strassvf(name, id); idtype := nil;
              refer := false
            end;
          insymbol;
          if (sy = relop) and (op = eqop) then insymbol else error(16);
          typ(fsys + [semicolon],lsp,lsize);
          enterid(lcp);
          lcp^.idtype := lsp;
          if sy = semicolon then
            begin insymbol;
              if not (sy in fsys + [ident]) then
                begin error(6); skip(fsys + [ident]) end
            end
          else error(14)
        end;
      resolvep
    end (*typedeclaration*) ;

    procedure wrtsym(lcp: ctp; typ: char);
    begin
      if prcode then begin
        with lcp^ do begin
          write(prr, 's',' ':7);
          writev(prr, name, lenpv(name)); write(prr, ' ', typ);
          if klass in [proc, func] then begin
            write(prr, ' ', pfaddr:1, ' ');
            write(prr, 'q('); prtpartyp(lcp); write(prr, ')');
            if klass = func then begin
              write(prr, ':'); wrttyp(prr, idtype)
            end
          end else if klass = vars then begin
            write(prr, ' ', vaddr:1, ' ');
            wrttyp(prr, idtype)
          end else if klass = fixedt then begin
            { fixed address is determined at gentime }
            write(prr, ' 0 ');
            wrttyp(prr, idtype)
          end else error(517);
          writeln(prr)
        end
      end
    end;

    procedure vardeclaration;
      var lcp,nxt: ctp; lsp: stp; lsize: addrrange;
          test: boolean; maxpar, curpar: integer; cc: integer;
    begin nxt := nil;
      repeat { id:type group }
        maxpar := 0;
        repeat {ids }
          lcp := nil;
          if sy = ident then
            begin new(lcp,vars); ininam(lcp); curpar := 0;
              with lcp^ do
               begin klass := vars; strassvf(name, id); next := nxt;
                  idtype := nil; vkind := actual; vlev := level;
                  refer := false; isloc := false; threat := false; forcnt := 0;
                  part := ptval; hdr := false; vext := incact; 
                  vmod := incstk; inilab := -1; ininxt := nil; dblptr := false;
                end;
              enterid(lcp);
              nxt := lcp;
              insymbol;
            end
          else error(2);
          if (sy = lparent) and not iso7185 then begin
            { parameterized type specification }
            if (nxt <> nil) and (lcp <>nil) then begin { gen code strip label }
              lcp^.ininxt := display[top].inilst; display[top].inilst := lcp;
              genlabel(lcp^.inilab); prtlabel(lcp^.inilab); 
              if prcode then writeln(prr);
              genlabel(lcp^.skplab)
            end;
            insymbol;
            repeat
              expression(fsys+[comma,rparent], false); load; curpar := curpar+1;
              if gattr.typtr <> nil then
                    if basetype(gattr.typtr) <> intptr then error(243);
              if not (sy in [comma,rparent]) then
                begin error(27);
                      skip(fsys+[comma,rparent,colon,semicolon]+typedels) end;
              test := sy <> comma;
              if not test then insymbol
            until test;
            if lcp <> nil then genujpxjpcal(57(*ujp*),lcp^.skplab);
            if sy = rparent then insymbol else error(4)
          end;
          if (maxpar <> 0) and (curpar <> maxpar) then error(269);
          if curpar > maxpar then maxpar := curpar;
          if not (sy in fsys + [comma,colon] + typedels) then
            begin error(6); skip(fsys+[comma,colon,semicolon]+typedels) end;
          test := sy <> comma;
          if not test then insymbol
        until test;
        { At this point, initializers, if they exist, are on stack in groups
          according to the id they belong to, and maxpar indicates how many per
          id. This must be so because we don't know the type or location of the
          assocated variable yet. }
        if sy = colon then insymbol else error(5);
        typ(fsys + [semicolon] + typedels,lsp,lsize);
        cc := containers(lsp); { find # containers }
        if cc > 0 then
          { change variable from size of base to pointer+template for containers }
          lsize := ptrsize+cc*intsize;
        resolvep; { resolve pointer defs before symbol generate }
        if lsp <> nil then
          if (lsp^.form = arrayc) and (maxpar = 0) then error(270)
          else if maxpar <> containers(lsp) then error(271);
        while nxt <> nil do
          with nxt^ do
            begin
              idtype := lsp;
              { globals are alloc/increment, locals are decrement/alloc }
              if level <= 1 then
                begin alignu(lsp,gc); vaddr := gc; gc := gc + lsize end
              else
                begin lc := lc - lsize; alignd(lsp,lc); vaddr := lc end;
              { mark symbol }
              if prcode then
                if level <= 1 then wrtsym(nxt, 'g') else wrtsym(nxt, 'l');
              if maxpar > 0 then begin
                prtlabel(nxt^.skplab); if prcode then writeln(prr);
                { load variable address }
                if level <= 1 then gen1(37(*lao*),vaddr)
                else gen2(50(*lda*),level-(level-vlev),vaddr);
                if level <= 1 then
                  { issue vector init ptr instruction }
                  gen2(97(*vip*),maxpar,containerbase(lsp))
                else
                  { issue vector init stack instruction }
                  gen2(96(*vis*),maxpar,containerbase(lsp));
                gen0(90(*ret*)); { issue code strip return }
                { remove initializers, var addr }
                mesl(maxpar*intsize+adrsize)
              end;
              nxt := next
            end;
        if sy = semicolon then
          begin insymbol;
            if not (sy in fsys + [ident]) then
              begin error(6); skip(fsys + [ident]) end
          end
        else error(14)
      until (sy <> ident) and not (sy in typedels);
      resolvep
    end (*vardeclaration*) ;

    procedure fixeddeclaration;
      var lcp: ctp; lsp: stp; lsize: addrrange;
          v: integer; d: boolean; dummy: stp; contf: boolean;
    procedure fixeditem(fsys: setofsys; lsp: stp; size: integer; var v: integer; var d: boolean);
      var fvalu: valu; lsp1: stp; lcp: ctp; i, j, min, max: integer;
          test: boolean;
    begin v := 0; d := false;
      if lsp <> nil then begin
        case lsp^.form of
          scalar: if lsp^.scalkind = declared then begin
                    { enumerated type }
                    if sy = ident then begin
                      searchid([konst],lcp);
                      if not comptypes(lsp, lcp^.idtype) then error(245);
                      if lcp^.values.intval then begin
                        if prcode then begin
                          if lsp = boolptr then
                            writeln(prr, 'c b ', lcp^.values.ival:1)
                          else if size = 1 then
                            writeln(prr, 'c x ', lcp^.values.ival:1)
                          else writeln(prr, 'c i ', lcp^.values.ival:1);
                        end;
                        v := lcp^.values.ival; d := true
                      end else error(513);
                      insymbol
                    end else error(2)
                  end else begin
                    { get value to satisfy entry }
                    constexpr(fsys,lsp1,fvalu);
                    if lsp1 <> nil then
                      if realt(lsp) and (lsp1 = intptr) then begin
                        { integer to real, convert }
                        if not fvalu.intval then error(515)
                        else if prcode then begin
                          if lsp = srealptr then
                            writeln(prr, 'c h ', fvalu.ival:1)
                          else writeln(prr, 'c r ', fvalu.ival:1)
                        end
                      end else if comptypes(lsp, lsp1) or rlmix(lsp, lsp1) or
                                  intcrd(lsp, lsp1) then begin
                        { integer and cardinal are given to each other if
                          the value is in both }
                        if intcrd(lsp, lsp1) and fvalu.intval then
                          if crdbig(fvalu.ival) then error(246);
                        { constants possible are i: integer, r: real,
                          p: (power) set, s: string (including set), c: char,
                          b: boolean, x: byte integer }
                        if lsp = charptr then begin
                          if fvalu.intval then begin
                            if prcode then write(prr, 'c c ', fvalu.ival:1);
                            v := fvalu.ival; d := true
                          end
                        end else if fvalu.intval then begin
                          if prcode then begin
                            if size = 1 then
                              write(prr, 'c x ', fvalu.ival:1)
                            else
                              begin write(prr, 'c i '); wrtpar(fvalu.ival) end
                          end;
                          v := fvalu.ival; d := true
                        end else if (fvalu.valp^.cclass = reel) and prcode then
                          begin
                            { 'h' is an sreal }
                            if lsp = srealptr then
                              write(prr, 'c h ', fvalu.valp^.rval:23)
                            else write(prr, 'c r ', fvalu.valp^.rval:23)
                          end;
                        if prcode then writeln(prr)
                      end else error(245)
                  end;
          subrange: begin fixeditem(fsys,lsp^.rangetype,lsp^.size,v,d);
                      if d then begin
                        if crdt(lsp) then begin
                          if not crdleq(lsp^.min.ival, v) or
                             not crdleq(v, lsp^.max.ival) then error(246)
                        end else if (v < lsp^.min.ival) or
                                    (v > lsp^.max.ival) then error(246)
                      end
                    end;
          power: begin { get value to satisfy entry }
                   constexpr(fsys,lsp1,fvalu);
                   if comptypes(lsp, lsp1) then begin
                     { the members must fit the set }
                     if cstlen(fvalu.valp) > lsp^.size then error(303);
                     if prcode then begin
                       write(prr, 'c p ');
                       wrtcset(fvalu.valp, lsp^.size, j);
                       writeln(prr)
                     end
                   end else error(245)
                 end;
          arrays: begin getbounds(lsp^.inxtype, min, max);
                    if (sy = stringconst) and stringt(lsp) then begin
                      constexpr(fsys,lsp1,fvalu);
                      if comptypes(lsp, lsp1) then begin
                        { string constant matches array }
                        if fvalu.valp^.slgth <> max then error(245);
                        if prcode then begin
                          write(prr, 'c ');
                          write(prr, 's ''');
                          writev(prr, fvalu.valp^.sval, fvalu.valp^.slgth);
                          writeln(prr, '''')
                        end
                      end else error(245)
                    end else begin
                      { iterate array elements }
                      i := min; if sy = arraysy then insymbol else error(28);
                      repeat
                        if prcode then writeln(prr, 'r'); {reset alignment }
                        fixeditem(fsys+[comma,endsy],lsp^.aeltype, lsp^.aeltype^.size, v, d);
                        i := i+1;
                        if not (sy in [comma,endsy]) then
                          begin error(29); skip(fsys+[comma,endsy]+typedels) end;
                        test := sy <> comma;
                        if not test then insymbol
                      until test;
                      if i-1 <> max then error(247);
                      if sy = endsy then insymbol else error(13)
                    end
                  end;
          records: begin lcp := lsp^.fstfld;
                     if lsp^.recvar <> nil then error(248);
                     if sy = recordsy then insymbol else error(28);
                     i := 1; max := 1;
                     repeat
                       if lcp = nil then
                         { ran out of data items, dummy parse a constant }
                         constexpr(fsys+[comma,endsy],dummy,fvalu)
                       else fixeditem(fsys+[comma,endsy],lcp^.idtype,
                                      lcp^.idtype^.size, v, d);
                       max := max+1;
                       if lcp <> nil then begin lcp := lcp^.next; i := i+1 end;
                       if not (sy in [comma,endsy]) then
                         begin error(29); skip(fsys+[comma,endsy]+typedels) end;
                       test := sy <> comma;
                       if not test then insymbol
                     until test;
                     if i <> max then error(247);
                     if sy = endsy then insymbol else error(13)
                   end;
          pointer, longs, arrayc, files, tagfld, variant,exceptf: error(244);
        end
      end
    end;
    { Fixed container: the geometry (6.18) is set from the initializer. Collect
      the element values into a list, then build the concrete array [1..n] of T
      and emit. Handles array-of-simple and array-of-(packed array of char),
      sizing both dimensions in the latter. }
    procedure fixedcontainer(lcp: ctp);
      var head, tail, p: fixlp; cnt, elemsize, innerlen: integer;
          lsp1, elemtyp, inxsp, innersp: stp; lvalu: valu; test: boolean;
      procedure emitval(typ: stp; fv: valu);
      begin
        if prcode then begin
          if fv.intval then begin
            if typ = charptr then write(prr, 'c c ', fv.ival:1)
            else if typ = boolptr then write(prr, 'c b ', fv.ival:1)
            else if typ <> nil then begin
              { nil guarded separately: Pascal does not short-circuit 'and' }
              if typ^.size = 1 then write(prr, 'c x ', fv.ival:1)
              else write(prr, 'c i ', fv.ival:1)
            end
            else write(prr, 'c i ', fv.ival:1)
          end else if fv.valp <> nil then begin
            if fv.valp^.cclass = reel then write(prr, 'c r ', fv.valp^.rval:23)
            else if fv.valp^.cclass = strg then begin
              write(prr, 'c s '''); writev(prr, fv.valp^.sval, fv.valp^.slgth);
              write(prr, '''')
            end
          end;
          writeln(prr)
        end
      end;
    begin
      head := nil; tail := nil; cnt := 0; innerlen := -1;
      elemtyp := lcp^.idtype^.abstype;
      if (sy = relop) and (op = eqop) then insymbol else error(16);
      if sy = arraysy then insymbol else error(28);
      { collect element values }
      repeat
        constexpr(fsys+[comma,endsy], lsp1, lvalu);
        new(p); p^.next := nil; p^.fval := lvalu; p^.ftyp := lsp1;
        if head = nil then head := p else tail^.next := p; tail := p;
        cnt := cnt+1;
        if not lvalu.intval then if lvalu.valp <> nil then
          if lvalu.valp^.cclass = strg then
            if innerlen < 0 then innerlen := lvalu.valp^.slgth
            else if innerlen <> lvalu.valp^.slgth then error(245);
        test := sy <> comma;
        if not test then insymbol
      until test;
      if sy = endsy then insymbol else error(13);
      { if the element is itself a container (packed array of char), resolve
        its length from the strings }
      if elemtyp <> nil then if elemtyp^.form = arrayc then begin
        if innerlen < 0 then innerlen := 0;
        new(innersp,arrays); pshstc(innersp);
        with innersp^ do
          begin form := arrays; aeltype := elemtyp^.abstype; tmpl := -1;
            packing := elemtyp^.packing; size := innerlen end;
        new(inxsp,subrange); pshstc(inxsp);
        with inxsp^ do
          begin form := subrange; rangetype := intptr; size := intsize;
            packing := false; min.intval := true; min.ival := 1;
            max.intval := true; max.ival := innerlen end;
        innersp^.inxtype := inxsp; arrtmp(innersp);
        elemtyp := innersp
      end;
      if elemtyp <> nil then elemsize := elemtyp^.size else elemsize := intsize;
      { build the outer array [1..cnt] of elemtyp }
      new(inxsp,subrange); pshstc(inxsp);
      with inxsp^ do
        begin form := subrange; rangetype := intptr; size := intsize;
          packing := false; min.intval := true; min.ival := 1;
          max.intval := true; max.ival := cnt end;
      new(lsp1,arrays); pshstc(lsp1);
      with lsp1^ do
        begin form := arrays; aeltype := elemtyp; inxtype := inxsp; tmpl := -1;
          packing := lcp^.idtype^.packing; size := cnt*elemsize end;
      arrtmp(lsp1);
      lcp^.idtype := lsp1;
      { mark symbol with the resolved type, then emit the fixed data }
      if prcode then
        if level <= 1 then wrtsym(lcp, 'f') else wrtsym(lcp, 'c');
      if prcode then write(prr, 'n ');
      if level > 1 then genlabel(lcp^.floc);
      prtfxlabel(lcp);
      if prcode then writeln(prr, ' ', lsp1^.size:1);
      p := head;
      while p <> nil do
        begin
          if prcode then writeln(prr, 'r');
          emitval(elemtyp, p^.fval);
          p := p^.next
        end;
      if prcode then writeln(prr, 'x');
      while head <> nil do begin p := head; head := head^.next; dispose(p) end
    end;
    begin
      repeat { id:type group }
        lcp := nil;
        if sy = ident then
          begin new(lcp,fixedt); ininam(lcp);
            with lcp^ do
             begin klass := fixedt; strassvf(name, id);
               idtype := nil; floc := -1; fext := incact; fmod := incstk
             end;
            enterid(lcp);
            insymbol;
          end
        else error(2);
        if not (sy in fsys + [colon] + typedels) then
          begin error(6); skip(fsys+[comma,colon,semicolon]+typedels) end;
        if sy = colon then insymbol else error(5);
        typ(fsys + [semicolon,relop] + typedels,lsp,lsize);
        if lcp <> nil then lcp^.idtype := lsp;
        { container? guard the nil type separately -- Pascal does not
          short-circuit 'and', so the form test must not run when lsp is nil }
        contf := false;
        if lcp <> nil then if lsp <> nil then contf := lsp^.form = arrayc;
        if contf then
          { container: determine geometry from the initializer }
          fixedcontainer(lcp)
        else begin
        { mark symbol }
        if prcode then
          if level <= 1 then wrtsym(lcp, 'f') else wrtsym(lcp, 'c');
        if (sy = relop) and (op = eqop) then begin
          insymbol;
          { start fixed constants }
          if prcode then write(prr, 'n ');
          if level > 1 then genlabel(lcp^.floc);
          prtfxlabel(lcp);
          if prcode then writeln(prr, ' ', lsize:1);
          fixeditem(fsys+[semicolon], lsp, lsp^.size, v, d);
          if prcode then writeln(prr, 'x')
        end else error(16)
        end;
        if sy = semicolon then
          begin insymbol;
            if not (sy in fsys + [ident]) then
              begin error(6); skip(fsys + [ident]) end
          end
        else error(14)
      until (sy <> ident) and not (sy in typedels)
    end (*fixeddeclaration*) ;

    { A property is declared as a pair, by prp: 1 is the read function, and 2
      is the write procedure, which has no heading of its own. }
    procedure procdeclaration(fsy: symbol; prp: integer; fpa: fpattr);
      var oldlev: 0..maxlevel; lcp,lcp1,lcp2,lcp3: ctp; lsp: stp;
          forw,forwn,extn,opr,isvirt, form, sprcode, ccv: boolean;
          oldtop: disprange; llc: stkoff; lbname: integer; plst: boolean;
          fpat: fpattr; ops: restr; opt: operatort; ids: idstr;

      procedure pushlvl(lcp: ctp);
      begin
        if level < maxlevel then level := level + 1 else error(251);
        if top < displimit then
          begin top := top + 1;
            with display[top] do
              begin inidsp(display[top]);
                { use the defining point status of the parent block }
                define := display[top-1].define;
                occur := blck; bname := lcp
              end
          end
        else error(250);
      end;

      procedure parameterlist(fsy: setofsys; var fpar: ctp; var plst: boolean;
                              opr: boolean; opt: operatort);
        var lcp,lcp1,lcp2,lcp3: ctp; lsp: stp; lkind: idkind;
          llc,lsize: addrrange; count: integer; pt: partyp;
          oldlev: 0..maxlevel; oldtop: disprange;
          lcs: addrrange; test: boolean; dummy: boolean; first: boolean;
      procedure joinlists;
      var lcp, lcp3: ctp;
      begin
        { we missed the type for this id list, meaning the types are nil. Add
          the new list as is for error recovery }
        if lcp2 <> nil then begin
          lcp3 := lcp2; { save sublist head }
          { find sublist end }
          lcp := nil;
          while lcp2 <> nil do begin lcp := lcp2; lcp2 := lcp2^.next end;
          { join lists }
          lcp^.next := lcp1;
          lcp1 := lcp3
        end
      end;
      begin { parameterlist }
        plst := false; first := true;
        lcp1 := nil;
        if not (sy in fsy + [lparent]) then
          begin error(7); skip(fsys + fsy + [lparent]) end;
        if sy = lparent then
          begin plst := true;
            insymbol;
            if not (sy in [ident,varsy,procsy,funcsy,viewsy,outsy]) then
              begin error(7); skip(fsys + [ident,rparent]) end;
            while sy in [ident,varsy,procsy,funcsy,viewsy,outsy] do
              begin
                if sy = procsy then
                  begin
                    insymbol; lcp := nil; if opr then error(285);
                    if sy = ident then
                      begin new(lcp,proc,declared,formal); ininam(lcp);
                        lc := lc-ptrsize*2; { mp and addr }
                        alignd(parmptr,lc);
                        with lcp^ do
                          begin klass:=proc; pfdeckind:=declared; pfkind:=formal;
                            strassvf(name, id); idtype := nil;
                            next := lcp1;
                            pflev := level (*beware of parameter procedures*);
                            pflist := nil;
                            pfaddr := lc; pext := false;
                            pmod := nil; keep := true; pfattr := fpanone;
                            grpnxt := nil; grppar := lcp; pfvid := nil
                          end;
                        enterid(lcp);
                        lcp1 := lcp;
                        insymbol
                      end
                    else error(2);
                    oldlev := level; oldtop := top; pushlvl(lcp);
                    lcs := lc; parameterlist([semicolon,rparent],lcp2,dummy, false, noop);
                    lc := lcs; 
                    if lcp <> nil then 
                      begin lcp^.pflist := lcp2; lcp^.pfnum := parnum(lcp) end;
                    if not (sy in fsys+[semicolon,rparent]) then
                      begin error(7);skip(fsys+[semicolon,rparent]) end;
                    level := oldlev; putdsps(oldtop); top := oldtop
                  end
                else
                  begin
                    if sy = funcsy then
                      begin lcp2 := nil; if opr then error(285);
                        insymbol;
                        if sy = ident then
                          begin new(lcp,func,declared,formal); ininam(lcp);
                            lc := lc-ptrsize*2; { mp and addr }
                            alignd(parmptr,lc);
                            with lcp^ do
                              begin klass:=func; pfdeckind:=declared;
                                pfkind:=formal; strassvf(name, id);
                                idtype := nil; next := lcp1;
                                pflev := level (*beware param funcs*);
                                pflist := nil;
                                pfaddr:=lc; pext := false;
                                pmod := nil; keep := true; pfattr := fpanone;
                                grpnxt := nil; grppar := lcp; pfvid := nil
                              end;
                            enterid(lcp);
                            lcp1 := lcp;
                            insymbol;
                          end
                        else error(2);
                        oldlev := level; oldtop := top; pushlvl(lcp);
                        lcs := lc;
                        parameterlist([colon,semicolon,rparent],lcp2,dummy, false, noop);
                        lc := lcs; 
                        if lcp <> nil then 
                          begin lcp^.pflist := lcp2; lcp^.pfnum := parnum(lcp) end;
                        if not (sy in fsys+[colon]) then
                          begin error(7);skip(fsys+[comma,semicolon,rparent]) end;
                        if sy = colon then
                          begin insymbol;
                            if sy = ident then
                              begin searchid([types],lcp2);
                                lsp := lcp2^.idtype;
                                lcp^.idtype := lsp;
                                if lsp <> nil then
                                 if not(lsp^.form in[scalar,subrange,pointer])
                                    then begin error(120); lsp := nil end;
                                insymbol
                              end
                            else error(2);
                            if not (sy in fsys + [semicolon,rparent]) then
                              begin error(7);skip(fsys+[semicolon,rparent])end
                          end
                        else error(5);
                        level := oldlev; putdsps(oldtop); top := oldtop
                      end
                    else
                      begin
                        pt := ptval;
                        if sy = varsy then pt := ptvar
                        else if sy = viewsy then pt := ptview
                        else if sy = outsy then pt := ptout;
                        if opr then begin
                          if first and (opt = bcmop) then begin
                            if pt <> ptout then error(288)
                          end else if opr and (pt <> ptval) and (pt <> ptview) then
                            error(286)
                        end;
                        if (sy = varsy) or (sy = outsy) then
                          begin lkind := formal; insymbol end
                        else begin lkind := actual;
                          if sy = viewsy then insymbol
                        end;
                        lcp2 := nil;
                        count := 0;
                        repeat
                          if sy = ident then
                            begin new(lcp,vars); ininam(lcp);
                              with lcp^ do
                                begin klass:=vars; strassvf(name,id);
                                  idtype:=nil; vkind := lkind; next := lcp2;
                                  vlev := level; keep := true; refer := false;
                                  isloc := false; threat := false; forcnt := 0; 
                                  part := pt; hdr := false; vext := false; 
                                  vmod := nil; vaddr := 0; inilab := -1; 
                                  ininxt := nil; dblptr := true
                                end;
                              enterid(lcp);
                              lcp2 := lcp; count := count+1;
                              insymbol;
                            end
                          else error(2);
                          if not (sy in [comma,colon] + fsys) then
                            begin error(7);skip(fsys+[comma,semicolon,rparent])
                            end;
                          test := sy <> comma;
                          if not test then insymbol
                        until test;
                        if sy = colon then
                          begin insymbol;
                            if sy = ident then
                              begin searchid([types],lcp);
                                lsp := lcp^.idtype;
                                lsize := ptrsize;
                                if lsp <> nil then begin
                                  if lsp^.form = arrayc then lsize := ptrsize*2;
                                  if lkind=actual then begin
                                    if not structt(lsp) then lsize := lsp^.size
                                    else if lsp^.form=files then error(121);
                                    { type containing file not allowed either }
                                    if filecomponent(lsp) then error(121)
                                  end
                                end;
                                alignu(parmptr,lsize);
                                lcp3 := lcp2;
                                lc := lc-count*lsize;
                                alignd(parmptr,lc);
                                llc := lc;
                                while lcp2 <> nil do
                                  begin lcp := lcp2;
                                    with lcp2^ do
                                      begin idtype := lsp;
                                        vaddr := llc;
                                        llc := llc+lsize;
                                        { if the type is structured, and is
                                          a view parameter, promote to formal }
                                        if lsp <> nil then
                                          if structt(lsp) and
                                             (part = ptview) then
                                            vkind := formal
                                      end;
                                    lcp2 := lcp2^.next
                                  end;
                                lcp^.next := lcp1; lcp1 := lcp3;
                                insymbol
                              end
                            else begin error(2); joinlists end;
                            if not (sy in fsys + [semicolon,rparent]) then
                              begin error(7);skip(fsys+[semicolon,rparent])end
                          end
                        else begin error(5); joinlists end
                      end;
                  end;
                first := false;
                if sy = semicolon then
                  begin insymbol;
                    if not (sy in fsys + [ident,varsy,procsy,funcsy,viewsy,outsy]) then
                      begin error(7); skip(fsys + [ident,rparent]) end
                  end
              end (*while*) ;
            if sy = rparent then
              begin insymbol;
                if not (sy in fsy + fsys) then
                  begin error(6); skip(fsy + fsys) end
              end
            else error(4);
            lcp3 := nil;
            (*reverse pointers and reserve local cells for copies of multiple
             values*)
            if amd64_sysv then
              lc := -level*ptrsize - (6*ptrsize+7*realsize) { reserve int+float+result reg save slots }
            else if windows then
              lc := -level*ptrsize - 9*ptrsize { reserve int+float+result reg save slots }
            else if arm64_sysv then
              lc := -level*ptrsize - 17*ptrsize { reserve int+float+result reg save slots }
            else lc := -level*ptrsize; { set locals top }
            while lcp1 <> nil do
              with lcp1^ do
                begin lcp2 := next; next := lcp3;
                  if klass = vars then
                    if idtype <> nil then
                      { if value variable, and structured, we make a copy to
                        play with. However, structured is treated as var if
                        it is view, since that is protected }
                      if (vkind=actual) and structt(idtype) and
                         (idtype^.form <> arrayc) then
                        begin
                          lc := lc-idtype^.size;
                          alignd(parmptr,lc);
                          vaddr := lc;
                          isloc := true { flag is a local now }
                        end;
                  lcp3 := lcp1; lcp1 := lcp2
                end;
            fpar := lcp3
          end else begin fpar := nil;
            if amd64_sysv then
              lc := -level*ptrsize - (6*ptrsize+7*realsize)
            else if windows then
              lc := -level*ptrsize - 9*ptrsize
            else if arm64_sysv then
              lc := -level*ptrsize - 17*ptrsize
            else lc := -level*ptrsize
          end
    end (*parameterlist*) ;

    { for overloading, same as strict cmpparlst(), but includes read = integer
      and string = char }
    function compparamovl(pla, plb: ctp): boolean;
      var f: boolean; t1, t2: stp;
    begin f := true;
      while (pla <> nil) and (plb <> nil) do begin
        if not cmppar(pla,plb) then begin
          { incompatible, but check special cases }
          t1 := basetype(pla^.idtype);
          t2 := basetype(plb^.idtype);
          if not ((intt(t1) and realt(t2)) or
                 (realt(t1) and intt(t2)) or
                 (chart(t1) and chart(t2))) then f := false
        end;
        pla := pla^.next; plb := plb^.next
      end;
      if (pla <> nil) or (plb <> nil) then f := false;
      compparamovl := f
    end;

    { check parameter lists converge with different modes }
    function conpar(pla, plb: ctp): boolean;
      var f: boolean;
    { find bidirectionally assignment compatible }
    function comp(t1, t2: stp): boolean;
    begin comp := false;
      if comptypes(t1, t2) then comp := true
      else if (intt(t1) and realt(t2)) or (realt(t1) and intt(t2)) or
              rlmix(t1, t2) or (chart(t1) and chart(t2)) then comp := true
    end;
    begin f := false;
      while (pla <> nil) and (plb <> nil) do begin
        if comp(pla^.idtype,plb^.idtype) then
          if pla^.part <> plb^.part then begin f := true; pla := nil end
          else begin pla := pla^.next; plb := plb^.next end
        else pla := nil
      end;
      conpar := f
    end;

    { check overload proc/funcs against each other, first list is group }
    procedure chkovlpar(lcp, lp, hp: ctp);
      var e: boolean;
    begin
      e := false;
      while lcp <> nil do begin
        if (lcp <> hp) and (lcp^.klass = hp^.klass) then begin
          if compparamovl(lp, lcp^.pflist) then begin
            if not e then if fsy = operatorsy then error(283)
                          else error(249);
            e := true
          end;
          if conpar(lp, lcp^.pflist) then begin
            if not e then if fsy = operatorsy then error(284)
                          else error(276);
            e := true
          end;
        end;
        lcp := lcp^.grpnxt
      end
    end;

    { find congruent overload group }
    function fndovlgrp(lcp, lp, hp: ctp): ctp;
      var lcp1: ctp;
    begin
      lcp1 := nil;
      lcp := lcp^.grppar; { index top of overload group }
      while lcp <> nil do begin
        if cmpparlst(lcp^.pflist, lp) and (lcp <> hp) and 
           (lcp^.klass = hp^.klass) then begin
          lcp1 := lcp; lcp := nil { found congruent group }
        end else lcp := lcp^.grpnxt
      end;
      fndovlgrp := lcp1
    end;

    { find space occupied by parameter list }
    function parmspc(plst: ctp): addrrange;
    var locpar: addrrange;
    begin
      locpar := 0;
      while plst <> nil do begin
        if (plst^.idtype <> nil) and (plst^.klass = vars) then begin
          if (plst^.part = ptval) or (plst^.part = ptview) then begin
            if not structt(plst^.idtype) then
              locpar := locpar+plst^.idtype^.size
            else if plst^.idtype^.form = arrayc then
              locpar := locpar+ptrsize*2
            else locpar := locpar+ptrsize
          end else begin
            if plst^.idtype^.form = arrayc then locpar := locpar+ptrsize*2
            else locpar := locpar+ptrsize
          end
        end else if (plst^.klass = proc) or (plst^.klass = func) then 
          locpar := locpar+ptrsize*2;
        alignu(parmptr,locpar);   
        plst := plst^.next
      end;
      parmspc := locpar
    end;

    { offset addresses in parameter list }
    procedure parmoff(plst: ctp; off: addrrange);
    begin
      while plst <> nil do begin
        if plst^.klass = vars then begin
          if not plst^.isloc then plst^.vaddr := plst^.vaddr+off
        end else if (plst^.klass = proc) or (plst^.klass = func) then
          plst^.pfaddr := plst^.pfaddr+off;
        plst := plst^.next
      end
    end;

    { reassign parameter addresses for SYS V AMD64 ABI.
      First 6: index saved register slots below display.
      Params 7+: allocate left-to-right from base (reversed vs normal). }
    procedure parmoffsysv(plst: ctp; lev: levrange);
    var p: ctp; ipc: integer; fpc: integer;
        off: addrrange; sz: addrrange; inreg: boolean;
        n: integer;

    function isflt(p: ctp): boolean;
    begin isflt := false;
      if p^.klass = vars then
        if p^.vkind = actual then { only value params; VAR passes address }
          if p^.idtype <> nil then
            if realt(p^.idtype) then isflt := true
    end;

    begin
      { assign params to register save slots or stack.
        Integer params use separate counter (ipc) from float params (fpc),
        matching pgen's asspar which uses parreg[] vs parregf[].
        MST saves regs in reverse push order (r9..rdi), so reg 1 (rdi) is
        at the lowest address. Slot s (1-based) maps to:
          rbp - lev*8 - (7-s)*8
        Using ipc (0-based, before increment), first slot = ipc+1, so:
          offset = -(lev*8 + (6-ipc)*8)
        Container arrays and proc/func params consume 2 register slots.
        Function result slot: rbp - lev*8 - 7*8 (rax save)
        Float saves (up to 6): rbp - lev*8 - 7*8 - fpc*8
        Overflow params: ascending from marksize+ptrsize+adrsize = 40
        In terms of the machine parameters (the 32 bit model has 4 byte
        words and 8 byte reals): the result slot is a real wide, so the
        float saves start at lev*ptrsize+6*ptrsize+realsize and are
        realsize apart; the whole pad is 6*ptrsize+7*realsize.
        Float params are independent (separate xmm pad area). }
      p := plst; ipc := 0; fpc := 0;
      off := marksize+ptrsize+adrsize; { = 40, for stacked overflow params }
      while p <> nil do begin
        inreg := false;
        { floats use separate pad }
        if isflt(p) then begin
          if fpc < 6 then begin
            fpc := fpc+1; inreg := true;
            if p^.klass = vars then
              if not p^.isloc then
                p^.vaddr := -(lev*ptrsize + 6*ptrsize+realsize + fpc*realsize)
          end
        end else begin
          { determine number of register slots needed }
          n := 1;
          if p^.klass = vars then begin
            if p^.idtype <> nil then
              if p^.idtype^.form = arrayc then n := 2
          end else if (p^.klass = proc) or (p^.klass = func) then n := 2;
          if ipc + n <= 6 then begin
            inreg := true;
            { offset of first slot in reversed layout }
            if p^.klass = vars then begin
              if not p^.isloc then
                p^.vaddr := -(lev*ptrsize + (6 - ipc)*ptrsize)
            end else if (p^.klass = proc) or (p^.klass = func) then
              p^.pfaddr := -(lev*ptrsize + (6 - ipc)*ptrsize)
          end else if (n > 1) and (ipc < 6) then
            if amdpar then writeln(output,
              '*** Warning: gap in AMD64 registered parameters');
          ipc := ipc + n { always advance to match pgen asspar }
        end;
        if not inreg then begin
          { overflow: assign stacked address }
          if (p^.klass = vars) and (p^.idtype <> nil) then begin
            if not p^.isloc then begin
              if (p^.part = ptval) or (p^.part = ptview) then begin
                if p^.idtype^.form <= power then sz := p^.idtype^.size
                else if p^.idtype^.form = arrayc then sz := ptrsize*2
                else sz := ptrsize
              end else begin
                if p^.idtype^.form = arrayc then sz := ptrsize*2
                else sz := ptrsize
              end;
              alignu(parmptr, off);
              p^.vaddr := off;
              off := off+sz
            end else begin
              { isloc: structured value param stored locally, but its
                address occupies ptrsize on the overflow stack }
              alignu(parmptr, off);
              off := off+ptrsize
            end
          end else if (p^.klass = proc) or (p^.klass = func) then begin
            alignu(parmptr, off);
            p^.pfaddr := off;
            off := off+ptrsize*2
          end
        end;
        p := p^.next
      end
    end;

    { reassign parameter addresses for the AAPCS64 (ARM64) ABI.
      First 8 integer and first 8 floating point value parameters index the
      saved register slots below the display:
        integer slot s (1-based): x29 - lev*8 - (9-s)*8
        function result slot:     x29 - lev*8 - 9*8 (x0 save)
        float slot s (1-based):   x29 - lev*8 - 9*8 - s*8
      (MST saves x0 at the lowest integer slot address.)
      Overflow params allocate left-to-right from marksize+ptrsize+adrsize
      = 40 (reversed vs normal). Container arrays and proc/func params
      consume 2 integer register slots. }
    procedure parmoffarm(plst: ctp; lev: levrange);
    var p: ctp; ipc: integer; fpc: integer;
        off: addrrange; sz: addrrange; inreg: boolean;
        n: integer;

    function isflt(p: ctp): boolean;
    begin isflt := false;
      if p^.klass = vars then
        if p^.vkind = actual then { only value params; VAR passes address }
          if p^.idtype <> nil then
            if realt(p^.idtype) then isflt := true
    end;

    begin
      p := plst; ipc := 0; fpc := 0;
      off := marksize+ptrsize+adrsize; { = 40, for stacked overflow params }
      while p <> nil do begin
        inreg := false;
        { floats use separate pad }
        if isflt(p) then begin
          if fpc < 8 then begin
            fpc := fpc+1; inreg := true;
            if p^.klass = vars then
              if not p^.isloc then
                p^.vaddr := -(lev*ptrsize + 9*ptrsize + fpc*ptrsize)
          end
        end else begin
          { determine number of register slots needed }
          n := 1;
          if p^.klass = vars then begin
            if p^.idtype <> nil then
              if p^.idtype^.form = arrayc then n := 2
          end else if (p^.klass = proc) or (p^.klass = func) then n := 2;
          if ipc + n <= 8 then begin
            inreg := true;
            { offset of first slot in reversed layout }
            if p^.klass = vars then begin
              if not p^.isloc then
                p^.vaddr := -(lev*ptrsize + (8 - ipc)*ptrsize)
            end else if (p^.klass = proc) or (p^.klass = func) then
              p^.pfaddr := -(lev*ptrsize + (8 - ipc)*ptrsize)
          end else if (n > 1) and (ipc < 8) then
            if amdpar then writeln(output,
              '*** Warning: gap in ARM64 registered parameters');
          ipc := ipc + n { always advance to match pgen asspar }
        end;
        if not inreg then begin
          { overflow: assign stacked address }
          if (p^.klass = vars) and (p^.idtype <> nil) then begin
            if not p^.isloc then begin
              if (p^.part = ptval) or (p^.part = ptview) then begin
                if p^.idtype^.form <= power then sz := p^.idtype^.size
                else if p^.idtype^.form = arrayc then sz := ptrsize*2
                else sz := ptrsize
              end else begin
                if p^.idtype^.form = arrayc then sz := ptrsize*2
                else sz := ptrsize
              end;
              alignu(parmptr, off);
              p^.vaddr := off;
              off := off+sz
            end else begin
              { isloc: structured value param stored locally, but its
                address occupies ptrsize on the overflow stack }
              alignu(parmptr, off);
              off := off+ptrsize
            end
          end else if (p^.klass = proc) or (p^.klass = func) then begin
            alignu(parmptr, off);
            p^.pfaddr := off;
            off := off+ptrsize*2
          end
        end;
        p := p^.next
      end
    end;

    { reassign parameter addresses for the Windows x64 ABI.
      A single positional slot counter is used. Slots 1-4 index the saved
      register pad below the display: integer/pointer slot s maps to
        rbp - lev*8 - (5-s)*8
      (MST pushes r9,r8,rdx,rcx so slot 1 is at the lowest address), the
      function result (rax save) to rbp - lev*8 - 5*8, and a float in
      slot s (saved from xmm(s-1)) to rbp - lev*8 - 5*8 - s*8.
      Slots 5+ overflow to the stack above the caller allocated 32 byte
      shadow space, ascending from marksize+ptrsize+adrsize+32 = 72.
      Container arrays and proc/func params consume 2 register slots. }
    procedure parmoffwin(plst: ctp; lev: levrange);
    var p: ctp; pc: integer;
        off: addrrange; sz: addrrange; inreg: boolean;
        n: integer;

    function isflt(p: ctp): boolean;
    begin isflt := false;
      if p^.klass = vars then
        if p^.vkind = actual then { only value params; VAR passes address }
          if p^.idtype <> nil then
            if realt(p^.idtype) then isflt := true
    end;

    begin
      p := plst; pc := 0;
      off := marksize+ptrsize+adrsize+4*ptrsize; { past shadow space }
      while p <> nil do begin
        inreg := false;
        { determine number of register slots needed }
        n := 1;
        if p^.klass = vars then begin
          if p^.idtype <> nil then
            if p^.idtype^.form = arrayc then n := 2
        end else if (p^.klass = proc) or (p^.klass = func) then n := 2;
        if pc + n <= 4 then begin
          inreg := true;
          if p^.klass = vars then begin
            if not p^.isloc then begin
              if isflt(p) then
                p^.vaddr := -(lev*ptrsize + 5*ptrsize + (pc+1)*ptrsize)
              else
                p^.vaddr := -(lev*ptrsize + (4 - pc)*ptrsize)
            end
          end else if (p^.klass = proc) or (p^.klass = func) then
            p^.pfaddr := -(lev*ptrsize + (4 - pc)*ptrsize)
        end else if (n > 1) and (pc < 4) then
          if amdpar then writeln(output,
            '*** Warning: gap in AMD64 registered parameters');
        pc := pc + n; { always advance to match pgen }
        if not inreg then begin
          { overflow: assign stacked address }
          if (p^.klass = vars) and (p^.idtype <> nil) then begin
            if not p^.isloc then begin
              if (p^.part = ptval) or (p^.part = ptview) then begin
                if p^.idtype^.form <= power then sz := p^.idtype^.size
                else if p^.idtype^.form = arrayc then sz := ptrsize*2
                else sz := ptrsize
              end else begin
                if p^.idtype^.form = arrayc then sz := ptrsize*2
                else sz := ptrsize
              end;
              alignu(parmptr, off);
              p^.vaddr := off;
              off := off+sz
            end else begin
              { isloc: structured value param stored locally, but its
                address occupies ptrsize on the overflow stack }
              alignu(parmptr, off);
              off := off+ptrsize
            end
          end else if (p^.klass = proc) or (p^.klass = func) then begin
            alignu(parmptr, off);
            p^.pfaddr := off;
            off := off+ptrsize*2
          end
        end;
        p := p^.next
      end
    end;

    { merge names in parameter list with current display }
    { make the parameter list of the write procedure of a property: the value
      written, by the name of the property }
    procedure prpparlst(var fpar: ctp);
      var lcp: ctp; lsp: stp; lsize: addrrange;
    begin
      lsp := prptyp;
      new(lcp,vars); ininam(lcp);
      with lcp^ do
        begin klass:=vars; strassvf(name,prpids);
          idtype := lsp; vkind := actual; next := nil;
          vlev := level; keep := true; refer := false;
          isloc := false; threat := false; forcnt := 0;
          part := ptval; hdr := false; vext := false;
          vmod := nil; vaddr := 0; inilab := -1;
          ininxt := nil; dblptr := true
        end;
      enterid(lcp);
      lsize := ptrsize;
      if lsp <> nil then if not structt(lsp) then lsize := lsp^.size;
      alignu(parmptr,lsize);
      lc := lc-lsize; alignd(parmptr,lc);
      lcp^.vaddr := lc;
      if amd64_sysv then
        lc := -level*ptrsize - (6*ptrsize+7*realsize)
      else if windows then
        lc := -level*ptrsize - 9*ptrsize
      else if arm64_sysv then
        lc := -level*ptrsize - 17*ptrsize
      else lc := -level*ptrsize;
      { a structured value is copied to a local }
      if lsp <> nil then
        if structt(lsp) and (lsp^.form <> arrayc) then
          begin
            lc := lc-lsp^.size;
            alignd(parmptr,lc);
            lcp^.vaddr := lc;
            lcp^.isloc := true
          end;
      fpar := lcp
    end;

    procedure parmrg(plst: ctp);
    begin
      while plst <> nil do begin
        enterid(plst);
        plst := plst^.next
      end
    end;

    begin (*procdeclaration*)
      { parse and skip any attribute }
      fpat := fpanone;
      opt := bcmop; { avoid undefined error }
      if prp <> 0 then fpat := fpa
      else if fsy in [overloadsy,staticsy,virtualsy,overridesy] then begin
        chkstd;
        case fsy of { attribute }
          overloadsy: fpat := fpaoverload;
          staticsy: fpat := fpastatic;
          virtualsy: begin fpat := fpavirtual; if top > 1 then error(228) end;
          overridesy: begin fpat := fpaoverride; if top > 1 then error(229) end;
        end;
        if (sy <> procsy) and (sy <> funcsy) and (sy <> operatorsy) and
           (sy <> propertysy) then
          if iso7185 then error(209) else error(279)
        else fsy := sy; insymbol
      end;
      if fsy = propertysy then begin
        { a property: the read function, then the write procedure }
        chkstd;
        if fpat = fpaoverload then begin error(307); fpat := fpanone end;
        prprd := nil; prpprv := nil;
        procdeclaration(funcsy, 1, fpat);
        if prprd <> nil then procdeclaration(procsy, 2, fpat)
      end else begin
      { set parameter address start to zero, offset later }
      llc := lc; lc := 0; opr := false; lcp1 := nil;
      { check for cout noise word }
      ccv := false;
      if (sy = ident) and (prp = 0) then
        if strequri('cout     ', id) then
          begin ccv := true; insymbol end;
      ids := id; if prp = 2 then ids := prpids;
      { lcp = current proc/func, lcp1 = previous proc/func, lcp2 = parm list }
      if (sy = ident) or (fsy = operatorsy) or (prp = 2) then begin
        if fsy = operatorsy then begin { process operator definition }
          opr := true;
          if not (sy in [mulop,addop,relop,notsy,becomes]) then
            begin error(281); lcp1 := nil;
              skip(fsys+[mulop,addop,relop,notsy,arrow,lparent,semicolon])
            end
          else begin
            if sy = notsy then op := notop
            else if sy = becomes then op := bcmop;
            lcp1 := display[top].oprprc[op] { pick up an operator leader }
          end;
          if fpat <> fpanone then error(280);
          opt := op { save operator for later }
        end else if prp = 2 then begin
          { the write procedure of the previous definition }
          if prpprv <> nil then lcp1 := prpprv^.pfpro
        end else begin
          searchsection(display[top].fname,lcp1); { find previous definition }
          if lcp1 <> nil then 
            if not (lcp1^.klass in [proc, func]) then begin
            error(101); lcp1 := nil
          end;
          { a property completes or overrides only a property }
          if lcp1 <> nil then
            if isprp(lcp1) <> (prp = 1) then begin error(101); lcp1 := nil end;
          if prp = 1 then begin prpprv := lcp1; prpids := ids end
        end;
        { create proc/func entry }
        if (fsy = procsy) or ((fsy = operatorsy) and (opt = bcmop)) then
          new(lcp,proc,declared,actual)
        else { func/opr } new(lcp,func,declared,actual);
        ininam(lcp);
        with lcp^ do begin
          if (fsy = procsy) or
             ((fsy = operatorsy) and (opt = bcmop)) then
            klass := proc else klass := func;
          if fsy = operatorsy then begin
            { Synth a label based on the operator. This is done for
              downstream diagnostics. }
            case op of { operator }
              mul:   ops := '*        '; rdiv:  ops := '/        ';
              andop: ops := 'and      '; idiv:  ops := 'div      ';
              imod:  ops := 'mod      '; plus:  ops := '+        ';
              minus: ops := '-        '; orop:  ops := 'or       ';
              ltop:  ops := '<        '; leop:  ops := '<=       ';
              geop:  ops := '>        '; gtop:  ops := '>=       ';
              neop:  ops := '<>       '; eqop:  ops := '=        ';
              inop:  ops := 'in       '; xorop: ops := 'xor      ';
              notop: ops := 'not      '; bcmop: ops := ':=       ';
              smul:  ops := '/*       '; splus: ops := '/+       ';
              sminus: ops := '/-       ';
            end;
            strassvr(name, ops)
          end else strassvf(name, ids);
          idtype := nil; next := nil;
          pfdeckind := declared; pfkind := actual;
          forwdecl := false; sysrot := false; extern := extnone; cconv := false;
          pflev := level;
          genlabel(lbname);
          pfname := lbname; pflist := nil; asgn := false;
          pext := incact; pmod := incstk; refer := false;
          pfattr := fpat; cconv := ccv; grpnxt := nil; grppar := lcp;
          pfprp := prp; pfpro := nil;
          if lcp1 <> nil then grppar := lcp1^.grppar;
          if pfattr in [fpavirtual, fpaoverride] then begin { alloc vector }
            if pfattr = fpavirtual then begin
              { check previously created the vector }
              isvirt := false;
              if lcp1 <> nil then isvirt := lcp1^.pfattr = fpavirtual;
              if not isvirt then begin
                { have to create a label for far references to virtual }
                new(lcp3,vars); ininam(lcp3);
                with lcp3^ do begin klass := vars;
                  strassvf(name, ids);
                  if prp = 2 then strcatvr(name, '__virtvcw')
                  else strcatvr(name, '__virtvec');
                  idtype := nilptr; vkind := actual; next := nil;
                  vlev := 0; vaddr := gc; isloc := false; threat := false;
                  forcnt := 0; part := ptval; hdr := false; 
                  vext := incact; vmod := incstk; inilab := -1; 
                  ininxt := nil; dblptr := false
                end;
                enterid(lcp3); lcp^.pfvid := lcp3;
                wrtsym(lcp3, 'g')
              end
            end;
            pfvaddr := gc; gc := gc+adrsize
          end;
          if opr then begin
            if display[top].oprprc[op] = nil then display[top].oprprc[op] := lcp
          end else if (lcp1 = nil) and (prp <> 2) then enterid(lcp)
        end;
        if prp <> 2 then insymbol
      end else begin
        error(2);
        if (fsy = procsy) or ((fsy = operatorsy) and (opt = bcmop)) then
          lcp := uprcptr else lcp := ufctptr
      end;
      { procedure/functions have an odd defining status. The parameter list does
        not have defining points, but the rest of the routine definition does. }
      oldlev := level; oldtop := top; pushlvl(lcp); 
      display[top].define := false;
      { push another level to isolate the parameter list for forward declarations }
      pushlvl(nil); level := level-1;
      if prp = 2 then begin prpparlst(lcp2); plst := true end
      else if (fsy = procsy) or ((fsy = operatorsy) and (opt = bcmop)) then
        parameterlist([semicolon],lcp2,plst, fsy = operatorsy, opt)
      else parameterlist([semicolon,colon],lcp2,plst, fsy = operatorsy, opt);
      if (prp = 1) and plst then error(308);
      putdsps(top-1); top := top-1; { dump display }
      if (fsy = funcsy) or ((fsy = operatorsy) and not (opt = bcmop)) then
        { function }
        if sy = colon then
          begin insymbol;
            if sy = ident then
              begin 
                searchid([types],lcp3);
                lcp^.idtype := lcp3^.idtype;
                lsp := lcp^.idtype;
                if lcp^.idtype <> nil then
                  if iso7185 then begin
                    if not (lsp^.form in [scalar,subrange,pointer]) then
                      begin error(120); lcp^.idtype := nil end
                  end else begin
                    if not (lsp^.form in [scalar,subrange,pointer,power,
                                          longs,arrays,records]) then
                      begin error(274); lcp^.idtype := nil end
                  end;
                insymbol
              end
            else begin error(2); skip(fsys + [semicolon]) end
          end;
      if prp = 1 then begin
        { a property is not a file, nor does it contain one }
        if lcp^.idtype <> nil then
          if filecomponent(lcp^.idtype) then error(121);
        prptyp := lcp^.idtype
      end;
      if prp <> 2 then if sy = semicolon then insymbol else error(14);
      forwn := false; extn := false;
      if prp = 2 then begin
        { the write procedure is declared as the read function was }
        forwn := prpfwn; extn := prpextn;
        if lcp <> uprcptr then
          begin lcp^.forwdecl := forwn; lcp^.extern := prpxtn end
      end else
      if ((sy = ident) and strequri('forward  ', id)) or (sy = forwardsy) or
       (sy = externalsy) or (sy = cexternalsy) or
       (sy = mexternalsy) then begin
        if sy = externalsy then
          begin chkstd; lcp^.extern := extpascal; extn := true end
        else if sy = cexternalsy then
          begin chkstd; lcp^.extern := extc; extn := true end
        else if sy = mexternalsy then
          begin chkstd; lcp^.extern := extmodule; extn := true end
        else begin lcp^.forwdecl := true; forwn := true end;
        insymbol;
        if sy = semicolon then insymbol else error(14);
        if not (sy in fsys) then
          begin error(6); skip(fsys) end
      end;
      if prp = 1 then
        begin prpfwn := forwn; prpextn := extn; prpxtn := lcp^.extern end;
      { now the proc/func is completely defined }
      forw := false; { set not forwarded }
      form := false; { set no matching entry }
      if lcp1 <> nil then begin { previous func/proc exists, reconcile }
        if (lcp^.pfattr = fpaoverride) and not (lcp1^.pfattr = fpavirtual) then
          error(231);
        if (lcp^.pfattr = fpaoverride) and not chkext(lcp1) then error(230);
        if lcp^.pfattr = fpaoverload then begin { check for existing overload forward }
          lcp3 := fndovlgrp(lcp1, lcp2, lcp); 
          if lcp3 <> nil then begin 
            if not lcp3^.forwdecl then error(298);
            lcp1 := lcp3; form := true
          end
        end; 
        if lcp^.pfattr = fpaoverride then
          if lcp1^.grpnxt <> nil then lcp1 := lcp1^.grpnxt;
        forw := lcp1^.forwdecl; { set forwarded status }
        if forw and iso7185 and (lcp2 <> nil) then error(119);
        if (lcp^.pfattr <> fpaoverload) and (lcp^.pfattr <> fpaoverride) and
           (fsy <> operatorsy) and not forw then error(101);
        if (lcp^.pfattr = fpaoverload) and (lcp1^.pfattr = fpavirtual) then
          error(232);
        if lcp^.forwdecl and (lcp^.pfattr <> fpaoverload) and forw then 
          error(161);
        if (lcp^.pfattr = fpaoverload) and lcp1^.pext then error(294);
        if lcp^.extern <> lcp1^.extern then error(295);
        if ((lcp^.pfattr = fpaoverload) or (fsy = operatorsy)) and 
           not lcp1^.forwdecl then { compare against overload group }
          chkovlpar(lcp^.grppar, lcp2, lcp);
        if lcp1^.forwdecl and iso7185 and (lcp^.idtype <> nil) then error(122);
        if lcp1^.forwdecl and not lcp^.forwdecl then 
          if not comptypes(lcp^.idtype, lcp1^.idtype) then error(216);
        if ((lcp^.pfattr = fpaoverload) or opr) and not 
           (lcp1^.forwdecl and form) then begin
          { just insert to group list for this proc/func }
          lcp^.grpnxt := lcp1^.grpnxt; lcp1^.grpnxt := lcp; lcp^.grppar := lcp1
        end;
        if (lcp^.pfattr = fpaoverride) and not lcp1^.forwdecl then begin
          { just insert to group list for this proc/func }
          lcp^.grpnxt := lcp1^.grpnxt; lcp1^.grpnxt := lcp; lcp^.grppar := lcp1
        end 
      end else begin { no previous func/proc }
        if lcp^.pfattr = fpaoverload then error(297)
        else if lcp^.pfattr = fpaoverride then error(231);
        if (lcp^.klass = func) and (lcp^.idtype = nil) then error(123)
      end;
      { account for locals space in parameters }
      lcp3 := lcp^.pflist;
      while lcp3 <> nil do begin
        with lcp3^ do
          if klass = vars then
            if idtype <> nil then
                if vaddr < lc then lc := vaddr;
        lcp3 := lcp3^.next
      end;
      if not forw or ((lcp^.pfattr = fpaoverload) and not form) then begin
        parmrg(lcp2); { merge back the current parameter list }
        lcp^.pflist := lcp2; lcp^.pfnum := parnum(lcp); 
        lcp^.locpar := parmspc(lcp^.pflist);
        parmoff(lcp^.pflist, marksize+ptrsize+adrsize+lcp^.locpar);
        if amd64_sysv then
          parmoffsysv(lcp^.pflist, level)
        else if windows then
          parmoffwin(lcp^.pflist, level)
        else if arm64_sysv then
          parmoffarm(lcp^.pflist, level);
        lcp^.locstr := lc; { save locals counter }
        { emit external descriptor to intermediate }
        if extn and prrval then begin
          sprcode := prcode; prcode := true;
          write(prr, 'z ');
          case lcp^.extern of
            extpascal: write(prr, '0 ');
            extc:      write(prr, '1 ');
            extmodule: write(prr, '2 ')
          end;
          if lcp^.cconv then write(prr, '1 ') else write(prr, '0 ');
          if incact then writevp(prr, incstk^.mn)
          else writevp(prr, nammod);
          write(prr, '.');
          writevp(prr, lcp^.name);
          write(prr, '@');
          if lcp^.klass = proc then write(prr, 'p') else write(prr, 'f');
          if lcp^.pflist <> nil then begin
            write(prr, '_');
            prtpartyp(lcp)
          end;
          writeln(prr);
          prcode := sprcode
        end
      end else begin
        parmrg(lcp1^.pflist); { merge back the forwarded parameter list }
        if plst and not (lcp^.pfattr = fpaoverload) then 
          if not cmpparlst(lcp1^.pflist, lcp2) then error(216);
        putparlst(lcp2); { redeclare, dispose of copy }
        lc := lcp1^.locstr { reset locals counter }
      end;
      if (forw and (lcp^.pfattr <> fpaoverload)) or form then begin
        { forward, toss current entry and keep original }
        putnam(lcp); lcp := lcp1; lcp1 := nil; lcp^.forwdecl := false
      end;
      { join the pair of a property }
      if prp = 1 then begin
        if lcp <> ufctptr then prprd := lcp
      end else if prp = 2 then
        if lcp <> uprcptr then
          begin prprd^.pfpro := lcp; lcp^.pfpro := prprd end;
      if not forwn and not extn then { process actual block}
        begin 
          display[top].bname := lcp;
          { output block begin marker }
          if prcode then begin
            if lcp^.klass = proc then write(prr, 'b r ') else write(prr, 'b f ');
            writev(prr, lcp^.name, lenpv(lcp^.name)); 
            write(prr, '@'); { this keeps the user from aliasing it }
            if lcp^.klass = proc then write(prr, 'p') else write(prr, 'f');
            if lcp^.pflist <> nil then begin
              write(prr, '_');
              prtpartyp(lcp)
            end;
            writeln(prr);
          end;
          { output parameter symbols }
          lcp3 := lcp^.pflist;
          while lcp3 <> nil do begin wrtsym(lcp3, 'p'); lcp3 := lcp3^.next end;
          { now we change to a block with defining points }
          display[top].define := true;
          lcp3 := nil;
          if prp = 1 then begin
            { In the read block of a property, its name is a variable, that
              is the result at the end of the block. }
            new(lcp3,vars); ininam(lcp3);
            with lcp3^ do
              begin klass := vars; strassvf(name, prpids);
                idtype := lcp^.idtype; vkind := actual; next := nil;
                vlev := level; keep := false; refer := true;
                isloc := false; threat := false; forcnt := 0;
                part := ptval; hdr := false; vext := false;
                vmod := nil; vaddr := 0; inilab := -1;
                ininxt := nil; dblptr := false;
                if idtype <> nil then begin
                  lc := lc-idtype^.size; alignd(idtype,lc); vaddr := lc
                end
              end;
            enterid(lcp3)
          end;
          declare(fsys);
          lcp^.locspc := lcp^.locstr-lc;
          lcs := lcp^.locspc;
          prpres := lcp3;
          body(fsys + [semicolon],lcp);
          prpres := nil;
          if sy = semicolon then
            begin if prtables then printtables(false); insymbol;
              if iso7185 then begin { handle according to standard }
                if not (sy in [beginsy]+pfbegsys) then
                  begin error(6); skip(fsys) end
              end else begin
                if not (sy in
                        [labelsy,constsy,typesy,varsy,beginsy]+pfbegsys) then
                  begin error(6); skip(fsys) end
              end
            end
          else begin error(14); skip([semicolon]) end;
          { output block end marker }
          if prcode then
            if lcp^.klass = proc then writeln(prr, 'e r')
            else writeln(prr, 'e f');
          if lcp^.klass = func then
            if lcp <> ufctptr then
              if not lcp^.asgn and not incact then 
                error(193) { no function result assign }
        end;
      level := oldlev; putdsps(oldtop); top := oldtop; lc := llc;
      puttmps { free all local temps }
      end
    end (*procdeclaration*) ;

  begin (*declare*)
    dp := true;
    repeat
      repeat
        if sy = privatesy then begin insymbol;
          if level > 2 then error(266);
          if incact and (level <= 2) then
            incstk^.priv := true { flag private encountered }
        end;
        if not inpriv then begin { if private, get us out quickly }
          if sy = labelsy then
            begin insymbol; labeldeclaration end;
          if sy = constsy then
            begin insymbol; constdeclaration end;
          if sy = typesy then
            begin insymbol; typedeclaration end;
          if sy = fixedsy then
            begin insymbol; fixeddeclaration end;
          if sy = varsy then
            begin insymbol; vardeclaration end;
          while sy in pfbegsys do
            begin lsy := sy; insymbol; procdeclaration(lsy, 0, fpanone) end
        end
      until inpriv or iso7185 or (sy = beginsy) or eofinp or
            not (sy in [privatesy,labelsy,constsy,typesy,fixedsy,varsy]+
                       pfbegsys);
      if (sy <> beginsy) and not inpriv then
        begin error(18); skip(fsys) end
    until (sy in statbegsys) or eofinp or inpriv;
    dp := false
  end (*declare*) ;

  procedure body(fsys: setofsys; fprocp: ctp);
    var
        segsize, gblsize, stackbot: integer;
        llc1: stkoff; lcp: ctp;
        llp: lbp;
        fp: extfilep;
        test: boolean;
        printed: boolean;
        stalvl: integer; { statement nesting level }
        blkendln: integer; { #273: block "end" line for unreferenced warnings }
        ilp: ctp;
        rp: ripptr; { for rip label resolution }
        ipc, fpc, n: integer;
        amd64_sysvoff: addrrange; psz: addrrange;

    { add statement level }
    procedure addlvl;
    begin
      stalvl := stalvl+1
    end;

    { remove statement level }
    procedure sublvl;
    var llp: lbp;
    begin
       stalvl := stalvl-1;
       { traverse label list for current block and remove any label from
         active status whose statement block has closed }
       llp := display[top].flabel;
       while llp <> nil do with llp^ do begin
         if slevel > stalvl then bact := false;
         if refer and (minlvl > stalvl) then
           minlvl := stalvl;
         llp := nextlab { link next }
       end
    end;

    procedure genfjp(faddr: integer);
    begin load;
      if gattr.typtr <> nil then
        if gattr.typtr <> boolptr then error(144);
      if prcode then
        begin write(prr,' ':8,mn[33]:4,' '); prtlabel(faddr); writeln(prr) end;
      ic := ic + 1; mes(33)
    end (*genfjp*) ;

    { find active overload for name entry }
    function fndactovl(lcp: ctp): ctp;
    var fcp: ctp; i: disprange;
    begin fcp := nil;
      for i := top downto 2 do
        if display[i].occur = blck then
          if display[i].bname <> nil then 
            if display[i].bname^.grppar = lcp then fcp := display[i].bname;
      fndactovl := fcp
    end;

    procedure statement(fsys: setofsys);
      var lcp, lcp2: ctp; llp: lbp; inherit: boolean;
          prpret: boolean; { is the return of the result of a property }

      procedure assignment(fcp: ctp; skp: boolean);
        var lattr, lattr2: attr; tagasc, schrcst: boolean; fcp2: ctp; 
            len: addrrange;
            vec, adv, spl, vfix, mm: boolean; fcp3: ctp;
            adrtmp: stkoff; ltop, lend: array [1..2] of integer;
            lmin, lmax, vd, d: integer; sp: stp;
            stg: stp; { saves the set destined for }
      begin 
        tagasc := false; selector(fsys + [becomes],fcp,skp);
        if (sy = becomes) or skp then
          begin
            if gattr.kind = expr then error(287);
            { if function result, set assigned }
            if fcp^.klass = func then fcp^.asgn := true
            else if fcp^.klass = vars then with fcp^ do begin
               if vlev < level then threat := true;
               if forcnt > 0 then error(195);
               if part = ptview then error(290)
            end;
            tagasc := false;
            if gattr.kind = varbl then 
              tagasc := gattr.tagfield and (debug or chkvbk);
            lattr2 := gattr; { save access before load }
            { Find if this is an assignment to a vector or matrix as a whole,
              Pascaline 6.35. That is done as the equivalent loop, or pair
              of loops: each element is assigned the expression, in which
              each whole vector or matrix is its element of the same index.
              A plain copy, and the result of a function, are left to the
              assignment of arrays. }
            vec := false; adv := false; spl := false; vfix := false;
            adrtmp := 0; vd := 0;
            if not iso7185 and not skp and (sy = becomes) and
               (gattr.typtr <> nil) and not tagasc then
              if (gattr.kind = varbl) and (gattr.access <> inxd) and
                 (vecdim(gattr.typtr) > 0) then
                if not isasgnopr(gattr.typtr) then begin
              insymbol; adv := true; vec := true;
              if sy = ident then begin
                searchidnenm([types,konst,vars,fixedt,field,func,proc],fcp3,mm);
                if fcp3 = nil then vec := false
                else if arrayt(fcp3^.idtype) then
                  if (fcp3^.klass = func) or (ch = ';') then vec := false
              end
            end;
            if vec then begin
              vectyp := gattr.typtr; vd := vecdim(vectyp); vecdms := vd;
              { an address that was found is kept, and not found again for
                each element }
              spl := gattr.access = indrct;
              if spl then begin
                gettmp(adrtmp, ptrsize, true);
                gen2t(56(*str*),level,adrtmp,nilptr)
              end;
              vfix := vectyp^.form = arrays; vecfix := vfix;
              { find the lengths }
              sp := vectyp;
              for d := 1 to vd do begin
                gettmp(vecidx[d], intsize, true);
                if vfix then begin
                  getbounds(sp^.inxtype, lmin, lmax); veclen[d] := lmax;
                  sp := sp^.aeltype
                end else begin { container }
                  gettmp(veclnt[d], intsize, true);
                  gattr := lattr2;
                  if spl then gen2t(54(*lod*),level,adrtmp,nilptr);
                  loadaddress; gen2(51(*ldc*),1,d);
                  gen1(106(*max*),vd);
                  if (d = 2) and debug then begin
                    { a matrix is square. The check is made a part of the
                      length so that it is carried out. }
                    gen2t(54(*lod*),level,veclnt[1],intptr);
                    gen0(21(*sbi*)); gen2t(45(*chk*),0,0,intptr);
                    gen2t(54(*lod*),level,veclnt[1],intptr);
                    gen0(2(*adi*))
                  end;
                  gen2t(56(*str*),level,veclnt[d],intptr)
                end
              end;
              gattr := lattr2;
              { start the loops }
              for d := 1 to vd do begin
                gen2(51(*ldc*),1,1);
                gen2t(56(*str*),level,vecidx[d],intptr);
                genlabel(ltop[d]); prtlabel(ltop[d]);
                if prcode then writeln(prr);
                gen2t(54(*lod*),level,vecidx[d],intptr);
                if vfix then gen2(51(*ldc*),1,veclen[d])
                else gen2t(54(*lod*),level,veclnt[d],intptr);
                gen2(52(*leq*),ord('i'),1);
                genlabel(lend[d]);
                if prcode then begin
                  write(prr,' ':8,mn[33(*fjp*)]:4,' '); prtlabel(lend[d]);
                  writeln(prr)
                end;
                ic := ic + 1; mes(33(*fjp*))
              end;
              { the element assigned }
              if spl then gen2t(54(*lod*),level,adrtmp,nilptr);
              vecelem(false); veccnt := 0;
              lattr2 := gattr
            end;
            if gattr.typtr <> nil then
              if (gattr.access<>drct) or structt(gattr.typtr) or
                 tagasc or isasgnopr(gattr.typtr) then begin
                 { force addr for := overload }
                if gattr.kind <> expr then loadaddress
              end
              { imported/fixed base + field offset: the direct sro carries no
                offset, so store through a computed address instead. gattr is
                a direct variable here, so dplmt is the active variant. }
              else if (chkext(gattr.symptr) or chkfix(gattr.symptr)) and
                      (gattr.dplmt <> 0) then
                if gattr.kind <> expr then loadaddress;
            lattr := gattr;
            if prpret then selector(fsys, prpres, true)
            else begin
              if not adv then insymbol;
              { a set expression is destined for the set assigned }
              stg := settgt; settgt := nil;
              if lattr.typtr <> nil then
                if lattr.typtr^.form = power then settgt := lattr.typtr;
              vecmode := vec; expression(fsys, false); vecmode := false;
              settgt := stg
            end;
            schrcst := ischrcst(gattr);
            if (lattr.typtr <> nil) and (gattr.typtr <> nil) then
              { process expression rights as load }
              if not structt(gattr.typtr) or (gattr.kind = expr) then begin
                if (lattr.typtr^.form = arrayc) and schrcst then begin
                  { load as string pointer }
                  gen2(51(*ldc*),1,1);
                  gensca(chr(gattr.cval.ival));
                  gen2(124(*mpc*),0,0)
                end else load
              end else loadaddress;
            if (lattr.typtr <> nil) and (gattr.typtr <> nil) then begin
              fndopr2(bcmop, lattr, fcp2);
              if fcp2 <> nil then callop2(fcp2, lattr) else begin
                if realt(lattr.typtr)and(gattr.typtr=intptr)then
                  begin genrl(10(*flt*),lattr.typtr);
                    gattr.typtr := lattr.typtr
                  end;
                { convert between integer and cardinal, cardinal to real,
                  and between the real types }
                if intcrd(lattr.typtr,gattr.typtr) or
                   rlmix(lattr.typtr,gattr.typtr) or
                   (realt(lattr.typtr) and ((gattr.typtr = crdptr) or
                                            lngt(gattr.typtr))) then
                  cvtasg(lattr.typtr);
                if comptypes(lattr.typtr,gattr.typtr) or 
                   ((lattr.typtr^.form = arrayc) and schrcst) then begin
                  if filecomponent(gattr.typtr) then error(191);
                  with lattr2 do
                    if kind = varbl then begin
                      if access = indrct then
                        if debug and tagfield and ptrref then
                          { check tag assignment to pointer record }
                          genctaivtcvb(81(*cta*),idplmt,taglvl,vartl,
                                       lattr2.typtr);
                      if chkvbk and tagfield then
                        genctaivtcvb(95(*cvb*),vartagoff,varssize,vartl,
                                     lattr2.typtr);
                      if debug and tagfield then
                        genctaivtcvb(82(*ivt*),vartagoff,varssize,vartl,
                                     lattr2.typtr)
                    end;
                  { if tag checking, bypass normal store }
                  if tagasc then
                     gen0t(26(*sto*),lattr.typtr)
                  else case lattr.typtr^.form of
                    longs: gen1(40(*mov*),lattr.typtr^.size);
                    power: begin
                             if debug then checkbnds(lattr.typtr);
                             { a shorter set is extended to the variable }
                             setext(lattr.typtr);
                             gen1(40(*mov*),lattr.typtr^.size)
                           end;
                    scalar,
                    subrange: begin
                                if debug then checkbnds(lattr.typtr);
                                { onstack from expr }
                                if gattr.kind = expr then store(lattr)
                                { addressed }
                                else gen1(40(*mov*),lattr.typtr^.size)
                              end;
                    pointer: begin
                               if debug then begin
                                 if taggedrec(lattr.typtr^.eltype) then
                                   gen2t(80(*ckl*),0,maxaddr,nilptr)
                                 else gen2t(45(*chk*),0,maxaddr,nilptr);
                               end;
                               store(lattr)
                             end;
                    arrays, arrayc: begin
                      containerop(lattr); { rationalize binary container op }
                      if (lattr.typtr^.form = arrayc) or
                         (gattr.typtr^.form = arrayc) then begin
                        { assign complex pointer }
                        if (containers(lattr.typtr) = 1) or 
                          (containers(gattr.typtr) = 1) then
                          gen1(101(*aps*),containerbase(gattr.typtr))
                        else gen2(102(*apc*),containers(lattr.typtr),
                                  containerbase(gattr.typtr));
                        if gattr.kind = expr then begin 
                          len := gattr.typtr^.size; alignu(parmptr,len); 
                          gen1(71(*dmp*),len+ptrsize*2)
                        end
                      end else begin { standard array assign }
                        { onstack from expr }
                        if gattr.kind = expr then store(lattr)
                        { addressed }
                        else gen1(40(*mov*),lattr.typtr^.size)
                      end
                    end;
                    records: begin
                      { onstack from expr }
                      if gattr.kind = expr then store(lattr)
                      { addressed }
                      else gen1(40(*mov*),lattr.typtr^.size);
                    end;
                    files: error(146)
                  end;
                end else error(129)
              end
            end;
            if vec then { next element }
              for d := vd downto 1 do begin
                gen2t(54(*lod*),level,vecidx[d],intptr);
                gen1t(34(*inc*),1,intptr);
                gen2t(56(*str*),level,vecidx[d],intptr);
                genujpxjpcal(57(*ujp*),ltop[d]); prtlabel(lend[d]);
                if prcode then writeln(prr)
              end
          end (*sy = becomes*)
        else error(51)
      end (*assignment*) ;

      procedure gotostatement;
        var llp: lbp; ttop,ttop1: disprange;
            wp: wtp;
      begin
        if (sy = intconst) or (sy = ident) then
          begin
            if sy = ident then chkstd;
            ttop := top;
            while display[ttop].occur <> blck do ttop := ttop - 1;
            ttop1 := ttop;
            repeat
              searchlabel(llp, ttop, sy = ident); { find label }
              if llp <> nil then with llp^ do begin
                refer := true;
                if defined then
                  if slevel > stalvl then { defining point level greater than
                                            present statement level }
                    error(185) { goto references deeper nested statement }
                  else if (slevel > 1) and not bact then
                    error(187); { Goto references label in different nested
                                  statement }
                { establish the minimum statement level a goto appeared at }
                if minlvl > stalvl then minlvl := stalvl;
                { remove any with statement levels to target }
                wp := wthstk;
                while wp <> nil do begin
                  if wp^.sl <> slevel then gen0(120(*wbe*));
                  wp := wp^.next
                end;
                if ttop = ttop1 then
                  genujpxjpcal(57(*ujp*),labname)
                else begin { interprocedural goto }
                  genipj(66(*ipj*),level-(level-vlevel),labname);
                  ipcref := true
                end
              end;
              ttop := ttop - 1
            until (llp <> nil) or (ttop = 0);
            if llp = nil then begin
              error(167); { undeclared label }
              newlabel(llp, sy = ident); { create dummy label in current context }
              llp^.refer := true
            end;
            insymbol
          end
        else if iso7185 then error(15) else error(22);
      end (*gotostatement*) ;

      procedure compoundstatement;
      var test: boolean;
      begin
        addlvl;
        repeat
          repeat statement(fsys + [semicolon,endsy])
          until not (sy in statbegsys);
          test := sy <> semicolon;
          if not test then insymbol
        until test;
        if sy = endsy then insymbol else error(13);
        sublvl
      end (*compoundstatemenet*) ;

      procedure ifstatement;
        var lcix1,lcix2: integer;
      begin expression(fsys + [thensy], false);
        genlabel(lcix1); genfjp(lcix1);
        if sy = thensy then insymbol else error(52);
        addlvl;
        statement(fsys + [elsesy]);
        sublvl;
        if sy = elsesy then
          begin genlabel(lcix2); genujpxjpcal(57(*ujp*),lcix2);
            prtlabel(lcix1); if prcode then writeln(prr);
            markline;
            insymbol;
            addlvl;
            statement(fsys);
            sublvl;
            prtlabel(lcix2); if prcode then writeln(prr);
            markline
          end
        else begin 
          prtlabel(lcix1); 
          if prcode then writeln(prr); 
          markline 
        end
      end (*ifstatement*) ;

      procedure casestatement;
        label 1;
        var lsp,lsp1,lsp2: stp; fstptr,lpt1,lpt2,lpt3: cip; lvals,lvale: valu;
            laddr, lcix, lcix1, lelse, lelse2, lmin, lmax: integer;
            test: boolean; i,occ: integer; crdsel: boolean;
            csladr: stkoff; { case selector temp }
      function casecount(cp: cip): integer;
      var c: integer;
      begin c := 0;
        while cp <> nil do
          begin c := c+cp^.cslabe-cp^.cslabs+1; cp := cp^.next end;
        casecount := c
      end;
      begin gettmp(csladr, intsize, false);
        expression(fsys + [ofsy,comma,colon], false); load; 
        genlabel(lcix); lelse := 0;
        { A cardinal selects as an integer. It is not checked to be one,
          since above maxint it is a negative integer, and no case matches
          that: the labels of a cardinal selector cannot be negative. }
        crdsel := gattr.typtr = crdptr;
        if crdsel then gattr.typtr := intptr;
        lsp := gattr.typtr;
        if lsp <> nil then
          if (lsp^.form <> scalar) or (realt(lsp)) then
            begin error(144); lsp := nil end
          else if not comptypes(lsp,intptr) then gen0t(58(*ord*),lsp);
        { store start to temp }
        gen2t(56(*str*),level,csladr,intptr);
        genujpxjpcal(57(*ujp*),lcix);
        if sy = ofsy then insymbol else error(8);
        fstptr := nil; genlabel(laddr);
        repeat
          lpt3 := nil; genlabel(lcix1);
          if not(sy in [semicolon,endsy,elsesy]) then
            begin
              repeat constexpr(fsys + [comma,colon,range],lsp1,lvals);
                if not lvals.intval then
                    begin lvals.intval := true; lvals.ival := 1 end;
                lvale := lvals;
                if sy = range then begin
                  chkstd; insymbol;
                  constexpr(fsys + [comma,colon],lsp2,lvale);
                  if not lvale.intval then
                    begin lvale.intval := true; lvale.ival := 1 end;
                  if lvale.ival < lvals.ival then error(225)
                end;
                { a cardinal label is taken as an integer, which it must
                  fit, and those of a cardinal selector must be cardinals }
                if lsp1 = crdptr then begin
                  if crdbig(lvals.ival) or crdbig(lvale.ival) then error(306);
                  lsp1 := intptr
                end;
                if crdsel and (lvals.ival < 0) then error(147);
                if lsp <> nil then
                  if comptypes(lsp,lsp1) then
                    begin lpt1 := fstptr; lpt2 := nil;
                      while lpt1 <> nil do
                        with lpt1^ do
                          begin
                            if (cslabs <= lvale.ival) and
                               (cslabe >= lvals.ival) then error(156);
                            if cslabs <= lvals.ival then goto 1;
                            lpt2 := lpt1; lpt1 := next
                          end;
          1:          getcas(lpt3);
                      with lpt3^ do
                        begin next := lpt1; cslabs := lvals.ival;
                          cslabe := lvale.ival; csstart := lcix1
                        end;
                      if lpt2 = nil then fstptr := lpt3
                      else lpt2^.next := lpt3
                    end
                  else error(147);
                test := sy <> comma;
                if not test then insymbol
              until test;
              if sy = colon then insymbol else error(5);
              prtlabel(lcix1);
              markline;
              repeat
                addlvl;
                statement(fsys + [semicolon]);
                sublvl
              until not (sy in statbegsys);
              if lpt3 <> nil then genujpxjpcal(57(*ujp*),laddr);
            end;
          test := sy <> semicolon;
          if not test then insymbol
        until test;
        if sy = elsesy then begin chkstd; insymbol; genlabel(lelse);
          genlabel(lelse2); prtlabel(lelse2); if prcode then writeln(prr);
          mesl(-intsize); { put selector on stack }
          gen1(71(*dmp*),intsize);
          prtlabel(lelse); if prcode then writeln(prr);
          markline;
          addlvl;
          statement(fsys + [semicolon]);
          sublvl;
          genujpxjpcal(57(*ujp*),laddr);
          if sy = semicolon then insymbol
        end;
        prtlabel(lcix); if prcode then writeln(prr);
        markline;
        if fstptr <> nil then
          begin lmax := fstptr^.cslabe;
            (*reverse pointers*)
            lpt1 := fstptr; fstptr := nil;
            repeat lpt2 := lpt1^.next; lpt1^.next := fstptr;
              fstptr := lpt1; lpt1 := lpt2
            until lpt1 = nil;
            lmin := fstptr^.cslabs;
            { find occupancy }
            occ := casecount(fstptr)*100 div (lmax-lmin+1);
            if lmax - lmin < cixmax then
              begin
                { put selector back on stack }
                gen2t(54(*lod*),level,csladr,intptr);
                if occ >= minocc then begin { build straight vector table }
                  if lelse > 0 then begin
                    gen2t(54(*lod*),level,csladr,intptr);
                    gen2(51(*ldc*),1,lmin);
                    gen2(53(*les*),ord('i'),0);
                    genujpxjpcal(73(*tjp*),lelse2);
                    gen2t(54(*lod*),level,csladr,intptr);
                    gen2(51(*ldc*),1,lmax);
                    gen2(49(*grt*),ord('i'),0);
                    genujpxjpcal(73(*tjp*),lelse2);
                  end else gen2t(45(*chk*),lmin,lmax,intptr);
                  gen2(51(*ldc*),1,lmin); gen0(21(*sbi*)); genlabel(lcix);
                  genujpxjpcal(44(*xjp*),lcix); prtlabel(lcix); 
                  if prcode then writeln(prr);
                  repeat
                    with fstptr^ do
                      begin
                        while cslabs > lmin do begin
                           if lelse > 0 then genujpxjpcal(57(*ujp*),lelse)
                           else gen0(60(*ujc error*));
                           lmin := lmin+1
                        end;
                        for i := cslabs to cslabe do
                          genujpxjpcal(57(*ujp*),csstart);
                        lpt1 := fstptr; fstptr := next; lmin := cslabe+1
                      end;
                      putcas(lpt1)
                  until fstptr = nil;
                end else begin
                  { devolve to comp/jmp seq }
                  repeat
                    with fstptr^ do begin
                      gencjp(87(*cjp*),cslabs,cslabe,csstart);
                      lpt1 := fstptr; fstptr := next; lmin := cslabe+1
                    end;
                    putcas(lpt1)
                  until fstptr = nil;
                  if lelse > 0 then genujpxjpcal(57(*ujp*),lelse2);
                  gen1(71(*dmp*),intsize);
                  gen0(60(*ujc error*))
                end;
                prtlabel(laddr); if prcode then writeln(prr);
                markline
              end
            else begin
              error(157);
              repeat
                with fstptr^ do
                  begin lpt1 := fstptr; fstptr := next end;
                putcas(lpt1);
              until fstptr = nil
            end
          end;
        if sy = endsy then insymbol else error(13);
        puttmp(csladr)
      end (*casestatement*) ;

      procedure repeatstatement;
        var laddr: integer;
      begin genlabel(laddr); prtlabel(laddr); 
        if prcode then writeln(prr); 
        markline;
        addlvl;
        repeat
          statement(fsys + [semicolon,untilsy]);
          if sy in statbegsys then error(14)
        until not(sy in statbegsys);
        while sy = semicolon do
          begin insymbol;
            repeat
              statement(fsys + [semicolon,untilsy]);
              if sy in statbegsys then error(14);
            until not (sy in statbegsys);
          end;
        if sy = untilsy then
          begin insymbol; expression(fsys, false); genfjp(laddr)
          end
        else error(53);
        sublvl
      end (*repeatstatement*) ;

      procedure whilestatement;
        var laddr, lcix: integer;
      begin genlabel(laddr); prtlabel(laddr); 
        if prcode then writeln(prr); 
        markline;
        expression(fsys + [dosy], false); genlabel(lcix); genfjp(lcix);
        if sy = dosy then insymbol else error(54);
        addlvl;
        statement(fsys);
        sublvl;
        genujpxjpcal(57(*ujp*),laddr); prtlabel(lcix); 
        if prcode then writeln(prr); 
        markline
      end (*whilestatement*) ;

      procedure forstatement;
        var lattr: attr;  lsy: symbol;
            lcix, laddr: integer;
            typind: char; (* added for typing [sam] *)
            typ: stp;
            stradr: stkoff; { start value temp }
            endadr: stkoff; { end value temp }
      begin lcp := nil;
        gettmp(stradr, intsize, false); gettmp(endadr, intsize, false);
        with lattr do
          begin symptr := nil; typtr := nil; kind := varbl;
            access := drct; vlevel := level; dplmt := 0; packing := false
          end;
        typind := 'i'; (* default to integer [sam] *)
        if sy = ident then
          begin searchid([vars],lcp);
            with lcp^, lattr do
              begin symptr := lcp; typtr := idtype; kind := varbl; 
                packing := false;
                if threat or (forcnt > 0) then error(195); forcnt := forcnt+1;
                if part = ptview then error(290);
                if vkind = actual then
                  begin access := drct; vlevel := vlev;
                    if vlev <> level then error(183);
                    { don't offset far }
                    if chkext(lcp) then dplmt := 0 else dplmt := vaddr
                  end
                else begin error(155); typtr := nil end
              end;
            (* determine type of control variable [sam] *)
            if lattr.typtr = boolptr then typind := 'b'
            else if lattr.typtr = charptr then typind := 'c'
            else if crdt(lattr.typtr) then typind := 'u';
            if lattr.typtr <> nil then
              if (lattr.typtr^.form > subrange)
                 or realt(lattr.typtr) then
                begin error(143); lattr.typtr := nil end;
            insymbol
          end
        else
          begin error(2); skip(fsys + [becomes,tosy,downtosy,dosy]) end;
        if sy = becomes then
          begin insymbol; expression(fsys + [tosy,downtosy,dosy], false);
            typ := basetype(gattr.typtr); { get base type }
            if typ <> nil then
                if typ^.form <> scalar then error(144)
                else
                  if comptypes(lattr.typtr,gattr.typtr) or
                     intcrd(lattr.typtr,gattr.typtr) then begin
                    load; cvtasg(lattr.typtr); alignd(intptr,lc);
                    { store start to temp }
                    gen2t(56(*str*),level,stradr,intptr);
                  end else error(145)
          end
        else
          begin error(51); skip(fsys + [tosy,downtosy,dosy]) end;
        if sy in [tosy,downtosy] then
          begin lsy := sy; insymbol; expression(fsys + [dosy], false);
            typ := basetype(gattr.typtr); { get base type }
            if typ <> nil then
            if typ^.form <> scalar then error(144)
              else
                if comptypes(lattr.typtr,gattr.typtr) or
                   intcrd(lattr.typtr,gattr.typtr) then
                  begin
                    load; cvtasg(lattr.typtr); alignd(intptr,lc);
                    if not comptypes(lattr.typtr,intptr) then
                      gen0t(58(*ord*),gattr.typtr);
                    gen2t(56(*str*),level,endadr,intptr);
                    { set initial value of index }
                    gen2t(54(*lod*),level,stradr,intptr);
                    if debug and (lattr.typtr <> nil) then
                      checkbnds(lattr.typtr);
                    store(lattr);
                    genlabel(laddr); prtlabel(laddr); 
                    if prcode then writeln(prr); 
                    markline;
                    gattr := lattr; load;
                    if not comptypes(gattr.typtr,intptr) then
                      gen0t(58(*ord*),gattr.typtr);
                    gen2t(54(*lod*),level,endadr,intptr);
                    if lsy = tosy then gen2(52(*leq*),ord(typind),1)
                    else gen2(48(*geq*),ord(typind),1);
                  end
                else error(145)
          end
        else begin error(55); skip(fsys + [dosy]) end;
        genlabel(lcix); genujpxjpcal(33(*fjp*),lcix);
        if sy = dosy then insymbol else error(54);
        addlvl;
        statement(fsys);
        sublvl;
        gattr := lattr; load;
        if not comptypes(gattr.typtr,intptr) then
          gen0t(58(*ord*),gattr.typtr);
        gen2t(54(*lod*),level,endadr,intptr);
        { cardinals are equal as integers are }
        if typind = 'u' then gen2(47(*equ*),ord('i'),1)
        else gen2(47(*equ*),ord(typind),1);
        genujpxjpcal(73(*tjp*),lcix);
        gattr := lattr; load;
        if gattr.typtr = crdptr then begin
          { there is no increment or decrement instruction for cardinal }
          gen2(51(*ldc*),1,1);
          if lsy=tosy then gen0(132(*adu*)) else gen0(133(*sbu*))
        end else if lsy=tosy then gen1t(34(*inc*),1,gattr.typtr)
        else  gen1t(31(*dec*),1,gattr.typtr);
        if debug and (lattr.typtr <> nil) then
          checkbnds(lattr.typtr);
        store(lattr);
        genujpxjpcal(57(*ujp*),laddr); prtlabel(lcix); 
        if prcode then writeln(prr); 
        markline;
        gattr := lattr; loadaddress; gen0(79(*inv*));
        if lcp <> nil then lcp^.forcnt := lcp^.forcnt-1;
        puttmp(stradr); puttmp(endadr)
      end (*forstatement*) ;

      procedure withstatement;
        var lcp: ctp; lcnt1: disprange;
            test: boolean;
            wbscnt: integer;
            wthadr: stkoff; { with variable value temp }
      begin lcnt1 := 0; wbscnt := 0;
        repeat
          if sy = ident then
            begin searchid([vars,field,fixedt],lcp); insymbol end
          else begin error(2); lcp := uvarptr end;
          selector(fsys + [comma,dosy],lcp,false);
          if gattr.kind = expr then error(287);
          if gattr.typtr <> nil then
            if gattr.typtr^.form = records then
              if top < displimit then
                begin top := top + 1; lcnt1 := lcnt1 + 1;
                  with display[top] do
                    begin inidsp(display[top]); fname := gattr.typtr^.fstfld;
                      packing := gattr.packing;
                      packcom := gattr.packcom;
                      ptrref := gattr.ptrref
                    end;
                  if gattr.access = drct then
                    with display[top] do
                      begin occur := crec; clev := gattr.vlevel;
                        cdspl := gattr.dplmt
                      end
                  else
                    begin loadaddress;
                      if debug and gattr.ptrref then
                        begin gen0(119(*wbs*)); wbscnt := wbscnt+1; pshwth(stalvl) end;
                      gettmp(wthadr, intsize, false);
                      gen2t(56(*str*),level,wthadr,nilptr);
                      with display[top] do
                        begin occur := vrec; vdspl := wthadr end
                    end
                end
              else error(250)
            else error(140);
          test := sy <> comma;
          if not test then insymbol
        until test;
        if sy = dosy then insymbol else error(54);
        addlvl;
        statement(fsys);
        sublvl;
          while wbscnt > 0 do begin gen0(120(*wbe*)); wbscnt := wbscnt-1; popwth end;
        { purge display levels }
        while lcnt1 > 0 do begin
           if display[top].occur = vrec then puttmp(display[top].vdspl);
           { don't recycle the record context }
           display[top].fname := nil;
           putdsp(display[top]); { purge }
           top := top-1; lcnt1 := lcnt1-1; { count off }
        end
      end (*withstatement*) ;

      { modt is the exception frame of a module: what is guarded is the rest
        of the module chain, and the handlers are at the start of the
        destructor. }
      procedure trystatement(modt: boolean);
      var test: boolean; lcp: ctp; lattr: attr;
          endlbl, noexplbl, bgnexplbl, onendlbl,onstalbl: integer;
          vecadr: stkoff;
      begin genlabel(endlbl); genlabel(noexplbl); genlabel(bgnexplbl);
        gettmp(vecadr, intsize, false);
        genujpxjpcal(84(*bge*),bgnexplbl);
        addlvl;
        if modt then genujpxjpcal(89(*cal*),modnxt)
        else begin
          repeat
            statement(fsys + [semicolon,onsy,exceptsy,elsesy]);
            if sy in statbegsys then error(14)
          until not(sy in statbegsys);
          while sy = semicolon do
            begin insymbol;
              repeat
                statement(fsys + [semicolon,onsy,exceptsy,elsesy]);
                if sy in statbegsys then error(14);
              until not (sy in statbegsys);
            end
        end;
        sublvl;
        genujpxjpcal(57(*ujp*),noexplbl);
        prtlabel(bgnexplbl); 
        if prcode then writeln(prr); 
        markline;
        gen2(129(*sev*),level,vecadr);
        if (sy <> onsy) and (sy <> exceptsy) then error(24);
        while sy = onsy do begin insymbol; genlabel(onstalbl);
          genlabel(onendlbl);
          repeat
            if sy = ident then begin
              searchid([vars],lcp);
              with lcp^, lattr do
                begin symptr := lcp; typtr := idtype; kind := varbl;
                  packing := false;
                  { An exception is only compared here. It can be named by
                    any number of handlers, and at any level: the rules of
                    a for index do not apply to it. }
                  if vkind = actual then
                    begin access := drct; vlevel := vlev;
                      { don't offset far }
                      if chkext(lcp) then dplmt := 0 else dplmt := vaddr
                    end
                  else begin error(155); typtr := nil end
                end;
              if lcp^.idtype <> nil then
                if lcp^.idtype^.form <> exceptf then error(226);
              insymbol;
              gen2t(54(*lod*),level,vecadr,intptr);
              gattr := lattr; loadaddress; { load compare vector }
              gen2(47(*equ*),ord('a'),0);
              genujpxjpcal(73(*tjp*),onstalbl);
            end else begin error(2); skip(fsys+[onsy,exceptsy,elsesy]) end;
            test := sy <> comma;
            if not test then insymbol
          until test;
          genujpxjpcal(57(*ujp*),onendlbl);
          if sy = exceptsy then insymbol else
            begin error(23); skip(fsys+[onsy,exceptsy,elsesy]) end;
          prtlabel(onstalbl); 
          if prcode then writeln(prr);
          markline;
          addlvl;
          statement(fsys+[exceptsy]);
          sublvl;
          genujpxjpcal(57(*ujp*),endlbl);
          prtlabel(onendlbl); 
          if prcode then writeln(prr);
          markline
        end;
        if sy = exceptsy then begin addlvl;
          insymbol; statement(fsys+[elsesy]); sublvl;
          genujpxjpcal(57(*ujp*),endlbl)
        end;
        gen0(86(*mse*));
        prtlabel(noexplbl); 
        if prcode then writeln(prr);
        markline;
        if sy = elsesy then begin addlvl;
          insymbol; statement(fsys); sublvl
        end;
        sublvl;
        prtlabel(endlbl); 
        if prcode then writeln(prr);
        markline;
        gen0(85(*ede*));
        puttmp(vecadr)
      end (*trystatement*) ;

    begin (*statement*)
      prpret := prpfin; prpfin := false;
      if prpret then assignment(fprocp, true)
      else if modtry then begin modtry := false; trystatement(true) end
      else begin
      if (sy = intconst) or (sy = ident) then begin (*label*)
          { and here is why Wirth didn't include symbolic labels in Pascal.
            We are ambiguous with assigns and calls, so must look ahead for
            the ':' }
        searchlabel(llp, level, sy = ident); { search label }
        insymbol; { look ahead }
        if sy = colon then begin { process as label }
           insymbol; { skip ':' }
           if llp <> nil then with llp^ do begin { found }
             if defined then error(165); { multidefined label }
             bact := true; { set in active block now }
             slevel := stalvl; { establish statement level }
             defined := true; { set defined }
             if ipcref and (stalvl > 1) then
               error(184) { intraprocedure goto does not reference outter block }
             else if minlvl < stalvl then
               { Label referenced by goto at lesser statement level or
                 differently nested statement }
               error(186);
             { output label to intermediate }
             prtlabel(labname); 
             if prcode then writeln(prr);
             markline
           end else begin { not found }
             error(167); { undeclared label }
             newlabel(llp, false) { create a dummy level }
           end
        end else pushback { back to ident }
      end;
      if not (sy in fsys + statbegsys + [ident,resultsy,inheritedsy]) then
        begin error(6); skip(fsys) end;
      inherit := false;
      if sy in statbegsys + [ident,resultsy,inheritedsy] then
        begin
          case sy of
            inheritedsy,
            ident:    begin
                        if sy = inheritedsy then
                          begin insymbol; inherit := true end;
                        searchid([vars,field,func,proc],lcp); insymbol;
                        if inherit then prpinh(lcp);
                        if hasproc(lcp) or hasfunc(lcp) then begin
                          if hasfunc(lcp) then begin
                            { could be proc or func, need disambiguate }
                            if (sy = becomes) and isprp(lcp) then begin
                              { write of a property: the value is the
                                parameter of its write procedure }
                              prpasg := true;
                              call(fsys,lcp^.pfpro,inherit,false)
                            end else if sy = becomes then begin
                              if inherit then error(233);
                              lcp2 := fndactovl(lcp); { see if overload }
                              { if not, error and back to original }
                              if lcp2 = nil then 
                                begin error(192); lcp2 := lcp end;
                              assignment(lcp2, false)
                            end else call(fsys,lcp,inherit,false)
                          end else call(fsys,lcp,inherit,false)
                        end else begin if inherit then error(233);
                          assignment(lcp, false)
                        end
                      end;
            beginsy:  begin insymbol; compoundstatement end;
            gotosy:   begin insymbol; gotostatement end;
            ifsy:     begin insymbol; ifstatement end;
            casesy:   begin insymbol; casestatement end;
            whilesy:  begin insymbol; whilestatement end;
            repeatsy: begin insymbol; repeatstatement end;
            forsy:    begin insymbol; forstatement end;
            withsy:   begin insymbol; withstatement end;
            trysy:    begin insymbol; trystatement(false) end;
            { process result as a pseudostatement }
            resultsy: begin
              if fprocp <> nil then
                if fprocp^.klass <> func then error(210)
                else begin
                  if fprocp^.asgn then error(212);
                  fprocp^.asgn := true
                end;
              assignment(fprocp, true);
              if not (sy = endsy) or (stalvl > 1) then error(211)
            end
          end;
          if not (sy in [semicolon,endsy,elsesy,untilsy,exceptsy,onsy]) then
            begin error(6); skip(fsys) end;
          clrtmp { free temps in this function/procedure }
        end
      end
    end (*statement*) ;

    { validate and start external header files }
    procedure externalheader;
    var valp: csp; saveid: idstr; llcp:ctp;
    begin
      saveid := id;
      while fextfilep <> nil do begin
        with fextfilep^ do begin
          id := filename;
          searchidne([vars],llcp);
          if llcp = nil then begin
            { a header file was never defined in a var statement }
            writeln(output);
            writeln('*** Error: Undeclared external file ''',
                           fextfilep^.filename:8, '''');
            toterr := toterr+1;
            llcp := uvarptr
          end;
          if llcp^.idtype<>nil then
            if (llcp^.idtype^.form<>files) and (llcp^.idtype <> intptr) and
               (llcp^.idtype <> realptr) and (llcp^.idtype <> lrealptr) then
              begin writeln(output);
                writeln('*** Error: Undeclared external file ''',
                               fextfilep^.filename:8, '''');
                toterr := toterr+1
              end
          else begin { process header file }
            llcp^.hdr := true; { appears in header }
            { check is a standard header file }
            if not (strequri('input    ', filename) or
                    strequri('output   ', filename) or
                    strequri('error    ', filename) or
                    strequri('list     ', filename) or
                    strequri('command  ', filename)) then begin
              gen1(37(*lao*),llcp^.vaddr); { load file/variable address }
              { put name in constants table }
              new(valp,strg); valp^.cclass := strg;
              valp^.slgth := lenpv(llcp^.name);
              valp^.sval := llcp^.name;
              if cstptrix >= cstoccmax then error(254)
              else begin cstptrix := cstptrix + 1;
                cstptr[cstptrix] := valp;
                gen1(38(*lca*),cstptrix)
              end;
              cstptrix := cstptrix - 1;
              { load length of name }
              gen2(51(*ldc*),1,valp^.slgth);
              if llcp^.idtype = intptr then { integer }
                gen1(30(*csp*),83(*rdie*))
              else if realt(llcp^.idtype) then { real }
                gen1(30(*csp*),84(*rdir*))
              else if llcp^.idtype = textptr then { text }
                gen1(30(*csp*),81(*aeft*))
              else { binary }
                gen1(30(*csp*),82(*aefb*));
              dispose(valp,strg)
            end
          end
        end;
        fp := fextfilep; fextfilep := fextfilep^.nextfile; putfil(fp)
      end;
      id := saveid
    end;

    procedure initvirt;
    procedure schvirt(lcp: ctp);
    var lcp1,lcp2: ctp;
    begin
      if lcp <> nil then begin
        if lcp^.klass in [proc,func] then begin
          if not chkext(lcp) then begin
            if (lcp^.pfattr = fpavirtual) then
              gensuv(lcp^.pfname,lcp^.pfvaddr,lcp)
            else if lcp^.pfattr = fpaoverride then begin
              lcp1 := lcp^.grppar; { link parent }
              if lcp1 <> nil then begin
                lcp2 := lcp1^.pfvid; { get vector symbol }
                if lcp2 <> nil then begin
                  { copy old vector to store }
                  gen1ts(39(*ldo*),lcp2^.vaddr,lcp2^.idtype,lcp2);
                  gen1t(43(*sro*),lcp^.pfvaddr,nilptr);
                  { place new vector }
                  gensuv(lcp^.pfname,lcp2^.vaddr,lcp2);
                end
              end
            end
          end;
          schvirt(lcp^.grpnxt);
          { the write procedure of a property }
          if isprp(lcp) then if lcp = lcp^.grppar then schvirt(lcp^.pfpro)
        end;
        schvirt(lcp^.llink); schvirt(lcp^.rlink)
      end
    end;
    begin
      schvirt(display[top].fname)
    end;

  begin (*body*)
    stalvl := 0; { clear statement nesting level }
    cstptrix := 0; topnew := 0; topmin := 0;
    riplst := nil; { clear rip label list }
    { if processing procedure/function, use that entry label, otherwise set
      at program }
    if fprocp <> nil then prtlabel(fprocp^.pfname) else prtlabel(entname); 
    if prcode then writeln(prr);
    markline;
    genlabel(segsize); genlabel(stackbot);
    genlabel(gblsize);
    genmst(level-1,segsize,stackbot);
    if fprocp <> nil then (*copy multiple values into local cells*)
      begin llc1 := marksize+ptrsize+adrsize+fprocp^.locpar; { index params }
        ipc := 0; fpc := 0;
        amd64_sysvoff := marksize+ptrsize+adrsize; { for sysv mode }
        if windows then { overflow params sit above the shadow space }
          amd64_sysvoff := marksize+ptrsize+adrsize+4*ptrsize;
        lcp := fprocp^.pflist;
        while lcp <> nil do
          with lcp^ do
            begin
              if klass = vars then
                if idtype <> nil then begin
                  { compute param frame size }
                  if structt(idtype) then begin
                    if idtype^.form = arrayc then psz := ptrsize*2
                    else psz := ptrsize
                  end else begin
                    if vkind = formal then psz := ptrsize
                    else psz := idtype^.size
                  end;
                  if amd64_sysv then begin
                    { SYS V: compute source address by int/float position }
                    if realt(idtype) then begin
                      { float parameter }
                      fpc := fpc+1;
                      if fpc <= 6 then
                        llc1 := -(level*ptrsize + 6*ptrsize+realsize + fpc*realsize)
                      else begin
                        alignu(parmptr, amd64_sysvoff);
                        llc1 := amd64_sysvoff;
                        amd64_sysvoff := amd64_sysvoff+psz
                      end
                    end else begin
                      { integer parameter }
                      if idtype^.form = arrayc then n := 2 else n := 1;
                      if ipc + n <= 6 then begin
                        llc1 := -(level*ptrsize + (6 - ipc)*ptrsize);
                        ipc := ipc + n
                      end else begin
                        ipc := ipc + n;
                        alignu(parmptr, amd64_sysvoff);
                        llc1 := amd64_sysvoff;
                        amd64_sysvoff := amd64_sysvoff+psz
                      end
                    end
                  end else if windows then begin
                    { Windows: compute source address by positional slot,
                      matching parmoffwin; ipc is the slot counter }
                    if idtype^.form = arrayc then n := 2 else n := 1;
                    if ipc + n <= 4 then begin
                      if (realt(idtype)) and (vkind = actual) then
                        llc1 := -(level*ptrsize + 5*ptrsize + (ipc+1)*ptrsize)
                      else
                        llc1 := -(level*ptrsize + (4 - ipc)*ptrsize);
                      ipc := ipc + n
                    end else begin
                      ipc := ipc + n;
                      alignu(parmptr, amd64_sysvoff);
                      llc1 := amd64_sysvoff;
                      amd64_sysvoff := amd64_sysvoff+psz
                    end
                  end else if arm64_sysv then begin
                    { AAPCS64: compute source address by int/float position,
                      matching parmoffarm }
                    if (realt(idtype)) and (vkind = actual) then begin
                      { float value parameter }
                      fpc := fpc+1;
                      if fpc <= 8 then
                        llc1 := -(level*ptrsize + 9*ptrsize + fpc*ptrsize)
                      else begin
                        alignu(parmptr, amd64_sysvoff);
                        llc1 := amd64_sysvoff;
                        amd64_sysvoff := amd64_sysvoff+psz
                      end
                    end else begin
                      { integer parameter }
                      if idtype^.form = arrayc then n := 2 else n := 1;
                      if ipc + n <= 8 then begin
                        llc1 := -(level*ptrsize + (8 - ipc)*ptrsize);
                        ipc := ipc + n
                      end else begin
                        ipc := ipc + n;
                        alignu(parmptr, amd64_sysvoff);
                        llc1 := amd64_sysvoff;
                        amd64_sysvoff := amd64_sysvoff+psz
                      end
                    end
                  end else begin
                    { normal: count down from top }
                    llc1 := llc1-psz;
                    alignd(parmptr,llc1)
                  end;
                  if structt(idtype) then begin
                    if vkind = actual then
                      if idtype^.form = arrayc then begin
                        { Container array. These are not preallocated, so we
                          have to create a copy on stack. }
                        gen2(50(*lda*),level,llc1); { index the pointer }
                        gen0(111(*ldp*)); { load complex pointer }
                        { copy complex to stack }
                        gen2(109(*ccs*),containers(idtype),containerbase(idtype));
                        gen2(50(*lda*),level,vaddr); { load dest addr }
                        gen1(72(*swp*),stackelsize*2); { swap that under cp }
                        gen0(110(*scp*)) { store complex pointer }
                      end else begin
                        gen2(50(*lda*),level,vaddr);
                        gen2t(54(*lod*),level,llc1,nilptr);
                        gen1(40(*mov*),idtype^.size);
                      end
                  end;
                  { An sreal value parameter arrives as a real, as it is on
                    the stack, and is made an sreal in place }
                  if (idtype = srealptr) and (vkind = actual) then begin
                    gen2t(54(*lod*),level,vaddr,realptr);
                    gen2t(56(*str*),level,vaddr,srealptr)
                  end;
                  if chkvbk and (vkind = formal) then begin
                    { establish var block }
                    gen2t(54(*lod*),level,llc1,nilptr);
                    gen1(93(*vbs*),idtype^.size)
                  end
                end
              else if (klass = proc) or (klass = func) then begin
                if amd64_sysv then begin
                  { proc/func params need 2 integer register slots }
                  if ipc + 2 <= 6 then begin
                    llc1 := -(level*ptrsize + (6 - ipc)*ptrsize);
                    ipc := ipc + 2
                  end else begin
                    ipc := ipc + 2;
                    alignu(parmptr, amd64_sysvoff);
                    llc1 := amd64_sysvoff;
                    amd64_sysvoff := amd64_sysvoff+ptrsize*2
                  end
                end else if windows then begin
                  { proc/func params need 2 register slots }
                  if ipc + 2 <= 4 then begin
                    llc1 := -(level*ptrsize + (4 - ipc)*ptrsize);
                    ipc := ipc + 2
                  end else begin
                    ipc := ipc + 2;
                    alignu(parmptr, amd64_sysvoff);
                    llc1 := amd64_sysvoff;
                    amd64_sysvoff := amd64_sysvoff+ptrsize*2
                  end
                end else if arm64_sysv then begin
                  { proc/func params need 2 integer register slots }
                  if ipc + 2 <= 8 then begin
                    llc1 := -(level*ptrsize + (8 - ipc)*ptrsize);
                    ipc := ipc + 2
                  end else begin
                    ipc := ipc + 2;
                    alignu(parmptr, amd64_sysvoff);
                    llc1 := amd64_sysvoff;
                    amd64_sysvoff := amd64_sysvoff+ptrsize*2
                  end
                end else begin
                  llc1 := llc1-ptrsize*2;
                  alignd(parmptr,llc1)
                end
              end;
              lcp := lcp^.next;
            end;
      end;
    addlvl;
    if (level = 1) and not incact then begin { perform module setup tasks }
      externalheader; { process external header files }
      initvirt { process virtual procedure/function sets }
    end;
    { call initializer code strips }
    ilp := display[top].inilst;
    while ilp <> nil do
      begin genujpxjpcal(89(*cal*),ilp^.inilab); ilp := ilp^.ininxt end;
    if sy = beginsy then insymbol else error(17);
    if moddes then begin
      { The destructor of a module. The rest of the module chain is called
        from here. If handlers are first in the block, then it is called in
        an exception frame that they complete. }
      moddes := false;
      if sy in [onsy,exceptsy] then begin
        modtry := true; statement(fsys + [semicolon,endsy])
      end else genujpxjpcal(89(*cal*),modnxt)
    end;
    repeat
      repeat statement(fsys + [semicolon,endsy])
      until not (sy in statbegsys);
      test := sy <> semicolon;
      if not test then insymbol
    until test;
    if (prpres <> nil) and (fprocp <> nil) then begin
      { return the result of the read of a property }
      prpfin := true; statement(fsys + [semicolon,endsy])
    end;
    { deinitialize containers }
    if level = 1 then begin
      ilp := display[top].inilst;
      while ilp <> nil do begin
        gen1t(39(*ldo*),ilp^.vaddr,nilptr);
        gen0(107(*vdp*));
        ilp := ilp^.ininxt end
    end;
    sublvl;
    { #273: capture the block's "end" line before insymbol advances past it }
    blkendln := incstk^.linecount;
    if sy = endsy then insymbol else error(13);
    llp := display[top].flabel; (*test for undefined and unreferenced labels*)
    while llp <> nil do
      with llp^ do
        begin
          if not defined or not refer then
            begin if not defined then error(168);
              if errfval then begin
                writeln(errf); write(errf, 'label ',labval:11);
                if not refer and not incact then write(errf, ' unreferenced');
                writeln(errf);
                write(errf, ' ':chcnt+16)
              end else begin
                writeln(output); write('label ',labval:11);
                if not refer and not incact then write(' unreferenced');
                writeln;
                write(' ':chcnt+16)
              end
            end;
          llp := nextlab
        end;
    printed := false;
    if (fprocp <> nil) or iso7185 then
      chkrefs(fprocp, display[top].fname, blkendln, printed);
    if toterr = 0 then
      if (topnew <> 0) and prcode then
        error(504); { stack should have wound to zero }
    { in an external module, we could have unbalanced, so zero it. }
    topnew := 0;
    if fprocp <> nil then
      begin
        { output var block ends for each var parameter }
        lcp := fprocp^.pflist;
        while lcp <> nil do
          with lcp^ do begin
            if klass = vars then
              if chkvbk and (vkind = formal) then gen0(94(*vbe*));
            lcp := next
          end;
        if amd64_sysv then
          amd64_sysvoff := parmspc7(fprocp^.pflist)
        else if windows then
          amd64_sysvoff := parmspcw(fprocp^.pflist)
        else if arm64_sysv then
          amd64_sysvoff := parmspca(fprocp^.pflist)
        else amd64_sysvoff := fprocp^.locpar;
        if fprocp^.idtype = nil then gen2(42(*ret*),ord('p'),amd64_sysvoff)
        else if fprocp^.idtype^.form in [records, arrays] then
          gen2t(42(*ret*),amd64_sysvoff,fprocp^.idtype^.size,basetype(fprocp^.idtype))
        else gen1t(42(*ret*),amd64_sysvoff,fprocp^.idtype);
        alignd(parmptr,lc);
        { SysV, Windows and AAPCS64 ABIs require 16-byte stack alignment at
          call sites }
        if amd64_sysv or windows or arm64_sysv then
          if (-level*ptrsize-lc) mod 16 <> 0 then lc := lc-8;
        if prcode then
          begin prtlabel(segsize); writeln(prr,'=',-level*ptrsize-lc:1);
            prtlabel(stackbot); writeln(prr,'=',-topmin:1);
            { resolve rip forward reference labels }
            rp := riplst;
            while rp <> nil do begin
              prtlabel(rp^.lab);
              writeln(prr,'=',rp^.off+(-level*ptrsize-lc):1);
              rp := rp^.next
            end
          end
      end
    else
      begin gen2(42(*ret*),ord('p'),0);
        alignd(parmptr,lc);
        { SysV, Windows and AAPCS64 ABIs require 16-byte stack alignment at
          call sites }
        if amd64_sysv or windows or arm64_sysv then
          if (-level*ptrsize-lc) mod 16 <> 0 then lc := lc-8;
        if prcode then
          begin
            prtlabel(segsize); writeln(prr,'=',-level*ptrsize-lc:1);
            prtlabel(stackbot); writeln(prr,'=',-topmin:1);
            { resolve rip forward reference labels }
            rp := riplst;
            while rp <> nil do begin
              prtlabel(rp^.lab);
              writeln(prr,'=',rp^.off+(-level*ptrsize-lc):1);
              rp := rp^.next
            end
          end;
        ic := 0;
        if prtables then
          begin writeln(output); printtables(true)
          end
      end;
  end (*body*) ;

  procedure openinput(isuse: boolean; var ff: boolean);
  var fp: filptr; x: 1..4; es: packed array [1..4] of char; ii: lininx;
      fi,fi2,fi3: 1..fillen; me: boolean;
      il: integer; { last character of the module path }
  { for any error, back out the include level }
  procedure err;
  begin
    incstk := incstk^.next;
    ff := false
  end;
  procedure nxtinc;
  var lchar: char;
  begin
    fi2 := 1;
    if ii <= il then with fp^ do begin
      lchar := ' ';
      { ';' separates path entries on all hosts: ':' collides with windows
        drive letters (C:\...) }
      while (ii <= il) and (incbuf[ii] <> ';') and
            (ii <= maxlin) and (fi2 <= fillen) do begin
        fn[fi2] := incbuf[ii]; lchar := fn[fi2]; ii := ii+1; fi2 := fi2+1
      end;
      if (ii <= il) and (incbuf[ii] = ';') and (ii < maxlin) then ii := ii+1;
      if (lchar <> '/') and (fi2 < fillen) and (ii > 1) then begin
        fn[fi2] := '/'; fi2 := fi2+1
      end
    end
  end;
  { insert uses to joins/main level }
  procedure insertuse(fp: filptr);
  var lp: filptr;
  begin
    lp := incstk;
    while lp^.use do lp := lp^.next;
    fp^.uselist := lp^.uselist; lp^.uselist := fp
  end;
  begin ff := true; es := extsrc; ii := 1;
    { The module path ends at its last character and not at the first
      space, since a path can have spaces in it. }
    il := maxlin;
    while (incbuf[il] = ' ') and (il > 1) do il := il-1;
    if incbuf[il] = ' ' then il := 0;
    { have not previously parsed this module }
    new(fp);
    with fp^ do begin
      next := incstk; incstk := fp; strassvf(mn, id); priv := false;
      si := 1; sl := 0; linecount := 0; lineout := 0;
      lo := false; fio := true; use := isuse; uselist := nil;
      me := false;
      repeat
        me := ii > il;
        for fi := 1 to fillen do fn[fi] := ' ';
        nxtinc; fi3 := 1;
        while (fi2 < fillen) and (id[fi3] <> ' ') do begin
          fn[fi2] := id[fi3]; fi2 := fi2+1; fi3 := fi3+1
        end;
        if fi2 > fillen-4-1 then begin err; error(265) end
        else begin
          for x := 1 to 4 do begin fn[fi2] := es[x]; fi2 := fi2+1 end;
          ff := exists(fn);
        end
      until ff or me;
      if not ff then begin err; error(264) end
      else begin assign(f, fn); reset(f); if isuse then insertuse(fp) end;
      if not ff then putstrs(fp^.mn)
    end;
    if not ff then dispose(fp)
  end;

  procedure closeinput;
  var fp: filptr;
  begin
    if not incact then error(505);
    if incstk^.fio then begin { not at level 0 }
      close(incstk^.f);
      { remove top include entry }
      fp := incstk; incstk := incstk^.next;
      fp^.next := inclst; { put on discard list }
      inclst := fp
    end
  end;

  procedure putinp(var fl: filptr);
  var fp: filptr;
  begin
    while fl <> nil do begin
      fp := fl; fl := fl^.next; putstrs(fp^.mn); dispose(fp)
    end
  end;

  procedure cancelfwd(fcp: ctp);
  begin
    if fcp <> nil then begin
      if fcp^.klass in [proc, func] then fcp^.forwdecl := false;
      cancelfwd(fcp^.llink); cancelfwd(fcp^.rlink)
    end
  end;

  procedure modulep(fsys:setofsys); forward;

  procedure usesjoins;
  var sys: symbol; prcodes: boolean; ff: boolean; eols: boolean;
      lists: boolean; nammods, modnams, thismod: strvsp; gcs: addrrange;
      curmods: modtyp; entnames: integer; sym: symbol; dup: boolean;
  function schnam: boolean;
  var fn: filnam; i, nc, ec: 1..fillen; fp: filptr;
  begin schnam := false; fp := incstk;
    while fp^.use do fp := fp^.next;
    fp := fp^.uselist;
    while fp <> nil do begin
      nc := 1; 
      for i := 1 to fillen do 
        if (fp^.fn[i] = '/') or (fp^.fn[i] = '\\') then nc := i+1;
      ec := fillen;
      for i := 1 to fillen do if fp^.fn[i] = '.' then ec := i;
      for i := 1 to fillen do begin
        fn[i] := ' ';
        if (nc < fillen) and (nc < ec) then 
          begin fn[i] := fp^.fn[nc]; nc := nc+1 end
      end;
      if fn = id then schnam := true;
      fp := fp^.uselist
    end
  end;
  { Search the active include stack for the used module. The include stack
    holds the files still being compiled: the chain of uses in process and
    the base file at the bottom. The used identifier naming one of them is a
    circular module reference. }
  function schcyc: boolean;
  var fn: filnam; i, nc, ec: 1..fillen; fp: filptr;
  begin schcyc := false; fp := incstk;
    while fp <> nil do begin
      nc := 1;
      for i := 1 to fillen do
        if (fp^.fn[i] = '/') or (fp^.fn[i] = '\\') then nc := i+1;
      ec := fillen;
      for i := 1 to fillen do if fp^.fn[i] = '.' then ec := i;
      for i := 1 to fillen do begin
        fn[i] := ' ';
        if (nc < fillen) and (nc < ec) then
          begin fn[i] := fp^.fn[nc]; nc := nc+1 end
      end;
      if fn = id then schcyc := true;
      fp := fp^.next
    end
  end;
  begin
    sym := sy; insymbol; { skip uses/joins }
    repeat { modules }
      thismod := nil;
      if sy <> ident then error(2) else begin
        dup := schnam;
        if not dup then if schcyc then begin
          { the used module is one of the files still being compiled: a
            circular module reference. The structure may still be valid, so
            warn rather than error, and skip the reopen -- the module is
            already in process }
          if errfval then
            writeln(errf, '*** Warning: circular module reference: ', id:kk)
          else
            writeln('*** Warning: circular module reference: ', id:kk);
          dup := true
        end;
        if not dup then begin
          eols := eol; prcodes := prcode; lists := list; gcs := gc;
          nammods := nammod; curmods := curmod; entnames := entname;
          openinput(sym = usessy, ff);
          if ff then begin
            prcode := false; list := false;
            readline; insymbol; 
            if sym = joinssy then 
              { throw display for joined module }
              begin top := top+1; inidsp(display[top]); 
                    display[top].occur := blck; display[top].bname := nil end;
            modnams := display[top].modnam;
            display[top].modnam := nil;
            modulep(blockbegsys+statbegsys-[casesy]);
            thismod := display[top].modnam; display[top].modnam := modnams;
            cancelfwd(display[top].fname); closeinput
          end;
          prcode := prcodes; list := lists; gc := gcs;
          nammod := nammods; curmod := curmods; entname := entnames
        end;
        insymbol; { skip id }
        if (sym = joinssy) and not dup then begin { post process joins level }
          if ff then { module file was found and a display level was thrown }
            if ptop >= displimit then error(267)
            else begin
              pile[ptop] := display[top]; { copy out definitions from display }
              pile[ptop].modnam := thismod; { put back module name }
              ptop := ptop+1; top := top-1
            end
        end else putstrs(thismod);
      end;
      sys := sy;
      if sy = comma then insymbol
    until sys <> comma;
    if sy = semicolon then insymbol else error(14)
  end;

  function searchext: boolean;
  var fp: extfilep; f: boolean;
  begin f := false; fp := fextfilep;
    while fp <> nil do
      begin if id = fp^.filename then f := true; fp := fp^.nextfile end;
    searchext := f
  end;

  procedure modulep(fsys:setofsys);
    var extfp,newfl:extfilep; segsize, stackbot: integer;
        nulllab: integer; extname,nxtname: integer;
  begin
    cstptrix := 0; topnew := 0; topmin := 0; nammod := nil; genlabel(entname);
    genlabel(extname); genlabel(nxtname);
    chkudtf := chkudtc; { finalize undefined tag checking flag }
    { set type of module parsing }
    curmod := mtprogram;
    if sy = modulesy then curmod := mtmodule;
    if (sy = progsy) or (sy = modulesy) then
      begin insymbol;
        if sy <> ident then error(2) else begin
          strassvf(nammod, id); { place module name }
          strassvf(display[top].modnam, id);
          if prcode then begin
            writeln(prr, '!');
            if curmod = mtprogram then
              begin write(prr, '! Program '); writevp(prr, nammod); 
                    if prcode then writeln(prr) end
            else
              begin write(prr, '! Module '); writevp(prr, nammod); 
                    if prcode then writeln(prr) end;
            writeln(prr, '!');
            if curmod = mtmodule then
              writeln(prr, 'b', ' ':7, 'm', ' ':7, id:kk) { mark module block start }
            else
              writeln(prr, 'b', ' ':7, 'p', ' ':7, id:kk) { mark program block start }
          end;
          insymbol;
          { mark stack, generate call to startup block }
          genlabel(nulllab); 
          gensfr(nulllab);
          if prcode then begin prtlabel(nulllab); writeln(prr,'=0') end;
          gencupcuf(46(*cup*),0,entname,nil);
          if curmod = mtmodule then begin
            { for module we call the exit module, which calls the next in
              the module stack, so that it can hold an exception frame over
              it }
            gensfr(nulllab); gencupcuf(46(*cup*),0,extname,nil)
          end;
          gen0(90(*ret*)) { return last module stack }
        end;
        if not (sy in [lparent,semicolon]) then error(14);
        if sy = lparent  then
          begin
            newfl := nil;
            repeat insymbol;
              if sy = ident then
                begin 
                  if not incact then begin
                    getfil(extfp); if searchext then error(240);
                    with extfp^ do
                      begin filename := id; nextfile := fextfilep end;
                    fextfilep := extfp
                  end;
                  { check 'input' or 'output' appears in header for defaults }
                  if strequri('input    ', id) then inputptr^.hdr := true
                  else if strequri('output   ', id) then outputptr^.hdr := true
                  else if strequri('error    ', id) then errorptr^.hdr := true
                  else if strequri('list     ', id) then listptr^.hdr := true
                  else if strequri('command  ', id) then commandptr^.hdr := true;
                  insymbol;
                  if not ( sy in [comma,rparent] ) then error(20)
                end
              else error(2)
            until sy <> comma;
            { reverse the header list into order }
            if not incact then begin
              newfl := nil;
              while fextfilep <> nil do 
                begin extfp := fextfilep; fextfilep := fextfilep^.nextfile; 
                      extfp^.nextfile := newfl; newfl := extfp end;
              fextfilep := newfl
            end;
            if sy <> rparent then error(4);
            insymbol;
            if sy <> semicolon then error(14)
          end;
        if sy = semicolon then insymbol
      end else error(3);
    { must process joins first so that the module (1) display level is clean.
      Otherwise this could create a situation where joins rely on other
      modules }
    if sy = joinssy then usesjoins; { process joins }
    if sy = usessy then usesjoins; { process uses }
    declare(fsys);
    if not inpriv then body(fsys,nil);
    { The temps of the block are of its frame. Free them, or the next block,
      which for a used module is of the module that uses it, would take
      them as allocated in its own frame. }
    puttmps;
    if curmod = mtmodule then begin
      if sy = semicolon then begin
        insymbol;
        if sy <> beginsy then error(17)
      end;
      if sy = beginsy then begin
        { gen exit block }
        entname := extname; moddes := true; modnxt := nxtname;
        body(fsys, nil); moddes := false;
        puttmps { free the temps of the block }
      end else begin { generate dummy terminator block }
        genlabel(segsize); genlabel(stackbot); prtlabel(extname); 
        if prcode then writeln(prr);
        genmst(level-1,segsize,stackbot);
        genujpxjpcal(89(*cal*),nxtname); { call next in module stack }
        gen2(42(*ret*),ord('p'),0);
        if prcode then begin
          prtlabel(segsize); writeln(prr,'=',0:1);
          prtlabel(stackbot); writeln(prr,'=',0:1)
        end
      end;
      if prcode then begin
        { set skip module stack }
        prtlabel(nxtname); 
        if prcode then writeln(prr);
        writeln(prr,'g ',gc:1);
        writeln(prr, 'e m') { mark module block end }
      end
    end else begin { program }
      if prcode then begin
        writeln(prr,'g', ' ':7,gc:1);
        writeln(prr, 'e', ' ':7, 'p') { mark program block end }
      end
    end;
    if (sy <> period) and not inpriv then begin error(21); skip([period]) end;
    if prcode then begin
      writeln(prr, 'f', ' ':7, toterr:1);
      { only terminate intermediate if we are a cap cell (program) }
      if curmod = mtprogram then writeln(prr,'q')
    end;
    if list then writeln;
    if errinx <> 0 then endofline;
    putstrs(nammod) { release module name }
  end (*modulep*) ;

  procedure stdnames;
  begin
    { 'mark' and 'release' were removed and replaced with placeholders }
    na[ 1] := 'false    '; na[ 2] := 'true     '; na[ 3] := 'input    ';
    na[ 4] := 'output   '; na[ 5] := 'get      '; na[ 6] := 'put      ';
    na[ 7] := 'reset    '; na[ 8] := 'rewrite  '; na[ 9] := 'read     ';
    na[10] := 'write    '; na[11] := 'pack     '; na[12] := 'unpack   ';
    na[13] := 'new      '; na[14] := 'assign   '; na[15] := 'readln   ';
    na[16] := 'writeln  '; na[17] := 'abs      '; na[18] := 'sqr      ';
    na[19] := 'trunc    '; na[20] := 'odd      '; na[21] := 'ord      ';
    na[22] := 'chr      '; na[23] := 'pred     '; na[24] := 'succ     ';
    na[25] := 'eof      '; na[26] := 'eoln     '; na[27] := 'sin      ';
    na[28] := 'cos      '; na[29] := 'exp      '; na[30] := 'sqrt     ';
    na[31] := 'ln       '; na[32] := 'arctan   '; na[33] := 'prd      ';
    na[34] := 'prr      '; na[35] := 'close    '; na[36] := 'maxint   ';
    na[37] := 'round    '; na[38] := 'page     '; na[39] := 'dispose  ';
    na[40] := 'length   '; na[41] := 'location '; na[42] := 'position ';
    na[43] := 'update   '; na[44] := 'append   '; na[45] := 'exists   ';
    na[46] := 'delete   '; na[47] := 'change   '; na[48] := 'error    ';
    na[49] := 'list     '; na[50] := 'command  '; na[51] := 'halt     ';
    na[52] := 'linteger '; na[53] := 'maxlint  '; na[54] := 'cardinal ';
    na[55] := 'maxcrd   '; na[56] := 'lcardinal'; na[57] := 'maxlcrd  ';
    na[58] := 'sreal    '; na[59] := 'lreal    '; na[60] := 'maxreal  ';
    na[61] := 'maxsreal '; na[62] := 'maxlreal '; na[63] := 'integer  ';
    na[64] := 'real     '; na[65] := 'char     '; na[66] := 'boolean  ';
    na[67] := 'text     '; na[68] := 'maxchr   '; na[69] := 'assert   ';
    na[70] := 'error    '; na[71] := 'list     '; na[72] := 'command  ';
    na[73] := 'exception'; na[74] := 'throw    '; na[75] := 'max      ';
    na[76] := 'string   '; na[77] := 'pstring  '; na[78] := 'byte     ';
    na[79] := 'vector   '; na[80] := 'matrix   '; na[81] := 'abyte    ';
    na[82] := 'schar    '; na[83] := 'refer    '; na[84] := 'seterr   ';
    na[85] := 'fbyte    '; na[86] := 'pbyte    '; na[87] := 'pabyte   ';

  end (*stdnames*) ;

  procedure enterstdtypes;
  begin                                                 (*type underlying:*)
                                                        (******************)

    new(intptr,scalar,standard); pshstc(intptr);               (*integer*)
    with intptr^ do
      begin form := scalar; size := intsize; scalkind := standard;
            packing := false end;
    new(crdptr,scalar,standard); pshstc(crdptr);               (*cardinal*)
    with crdptr^ do
      begin form := scalar; size := intsize; scalkind := standard;
            packing := false end;
    new(lintptr,longs); pshstc(lintptr);                       (*linteger*)
    with lintptr^ do
      begin form := longs; size := intsize*2; packing := false end;
    new(lcrdptr,longs); pshstc(lcrdptr);                       (*lcardinal*)
    with lcrdptr^ do
      begin form := longs; size := intsize*2; packing := false end;
    new(realptr,scalar,standard); pshstc(realptr);             (*real*)
    with realptr^ do
      begin form := scalar; size := realsize; scalkind := standard;
            packing := false end;
    new(srealptr,scalar,standard); pshstc(srealptr);           (*sreal*)
    with srealptr^ do
      begin form := scalar; size := srealsize; scalkind := standard;
            packing := false end;
    new(lrealptr,scalar,standard); pshstc(lrealptr);           (*lreal*)
    with lrealptr^ do
      begin form := scalar; size := realsize; scalkind := standard;
            packing := false end;
    new(charptr,scalar,standard); pshstc(charptr);             (*char*)
    with charptr^ do
      begin form := scalar; size := charsize; scalkind := standard;
            packing := false end;
    new(boolptr,scalar,declared); pshstc(boolptr);             (*boolean*)
    with boolptr^ do
      begin form := scalar; size := boolsize; scalkind := declared;
            packing := false end;
    new(nilptr,pointer); pshstc(nilptr);                       (*nil*)
    with nilptr^ do
      begin form := pointer; eltype := nil; size := ptrsize;
            packing := false end;
    (*for alignment of parameters*)
    new(parmptr,scalar,standard); pshstc(parmptr);
    with parmptr^ do
      begin form := scalar; size := parmsize; scalkind := standard;
            packing := false end ;
    new(textptr,files); pshstc(textptr);                       (*text*)
    with textptr^ do
      begin form := files; filtype := charptr; size := filesize+charsize;
            packing := false end;
    new(exceptptr,exceptf); pshstc(exceptptr);                 (*exception*)
    with exceptptr^ do
      begin form := exceptf; size := exceptsize; packing := false end;

    { common types }
    new(stringptr,arrayc); pshstc(stringptr);                  (*string*)
    with stringptr^ do
      begin form := arrayc; size := 0; packing := true; abstype := charptr end;
    new(pstringptr,pointer); pshstc(pstringptr);               (*string pointer*)
    with pstringptr^ do
      begin form := pointer; size := ptrsize; packing := false;
            eltype := stringptr end;
    new(byteptr,subrange); pshstc(byteptr);
    with byteptr^ do
      begin form := subrange; size := 1; packing := false; rangetype := intptr;
            min.intval := true; min.ival := 0; max.intval := true;
            max.ival := 255 end;
    new(abyteptr,arrayc); pshstc(abyteptr);                    (*byte array*)
    with abyteptr^ do
      begin form := arrayc; size := 0; packing := false; abstype := byteptr end;
    new(vectorptr,arrayc); pshstc(vectorptr);                  (*vector*)
    with vectorptr^ do
      begin form := arrayc; size := 0; packing := false; abstype := intptr end;
    new(matrixptr,arrayc); pshstc(matrixptr);                  (*matrix*)
    with matrixptr^ do
      begin form := arrayc; size := 0; packing := false;
            abstype := vectorptr end;
    new(scharptr,power); pshstc(scharptr);                    (*set of char*)
    with scharptr^ do
      begin form := power; size := setsize; packing := false; elset := charptr;
            matchpack := true end;
    new(fbyteptr,files); pshstc(fbyteptr);                    (*file of byte*)
    with fbyteptr^ do
      begin form := files; filtype := byteptr; size := filesize+1;
            packing := false end;
    new(pbyteptr,pointer); pshstc(pbyteptr);                  (*byte pointer*)
    with pbyteptr^ do
      begin form := pointer; size := ptrsize; packing := false;
            eltype := byteptr end;
    new(pabyteptr,pointer); pshstc(pabyteptr);              (*byte array pointer*)
    with pabyteptr^ do
      begin form := pointer; size := ptrsize; packing := false;
            eltype := abyteptr end;
  end (*enterstdtypes*) ;

  procedure entstdnames;
    var cp,cp1: ctp; i: integer;

  procedure entstdprocfunc(idc: idclass; sn: stdrng; kn: keyrng; idt: stp);
  begin
    if idc = proc then new(cp,proc,standard)
    else new(cp,func,standard);
    ininam(cp);
    with cp^ do
      begin klass := idc; pfdeckind := standard;
        strassvr(name, na[sn]); idtype := idt;
        pflist := nil; next := nil; key := kn;
        pfaddr := 0; pext := false;
        pmod := nil; pfattr := fpanone; grpnxt := nil; grppar := cp;
        pfvid := nil; pflist := nil
      end; enterid(cp)
  end;

  procedure entstdtyp(sn: stdrng; idt: stp);
  begin
    new(cp,types); ininam(cp);
    with cp^ do
      begin klass := types; strassvr(name, na[sn]); idtype := idt end;
    enterid(cp)
  end;

  procedure entstdintcst(sn: stdrng; idt: stp; i: integer);
  begin
    new(cp,konst); ininam(cp);
    with cp^ do
      begin klass := konst; strassvr(name, na[sn]); idtype := idt; next := nil;
        values.intval := true; values.ival := i end;
    enterid(cp)
  end;

  { enter a long constant, by the two words of its pattern }
  procedure entstdlngcst(sn: stdrng; idt: stp; lo, hi: integer);
  var lvp: csp;
  begin
    new(cp,konst); ininam(cp); new(lvp,lint); pshcst(lvp); lvp^.cclass := lint;
    lvp^.llo := lo; lvp^.lhi := hi;
    with cp^ do
      begin klass := konst; strassvr(name, na[sn]); idtype := idt; next := nil;
        values.intval := false; values.valp := lvp end;
    enterid(cp)
  end;

  procedure entstdrlcst(sn: stdrng; idt: stp; r: real);
  var lvp: csp;
  begin
    new(cp,konst); ininam(cp); new(lvp,reel); pshcst(lvp); lvp^.cclass := reel;
    lvp^.rval := r;
    with cp^ do
      begin klass := konst; strassvr(name, na[sn]); idtype := idt; next := nil;
        values.intval := false; values.valp := lvp end;
    enterid(cp)
  end;

  procedure entstdhdr(sn: stdrng);
  begin
    new(cp,vars); ininam(cp);
    with cp^ do
    begin klass := vars; strassvr(name, na[sn]); idtype := textptr;
      vkind := actual; next := nil; vlev := 1;
      vaddr := gc; gc := gc+filesize+charsize; { files are global now }
      isloc := false; threat := false; forcnt := 0; part := ptval; hdr := false;
      vext := false; vmod := nil; inilab := -1; ininxt := nil; dblptr := false
    end;
    enterid(cp)
  end;

  procedure entstdexp(en: expstr);
  begin
    new(cp,vars); ininam(cp);
    with cp^ do
    begin klass := vars; strassve(name, en); idtype := exceptptr;
      vkind := actual; next := nil; vlev := 1;
      vaddr := gc; gc := gc+exceptsize;
      isloc := false; threat := false; forcnt := 0; part := ptval; hdr := false;
      vext := false; vmod := nil; inilab := -1; ininxt := nil; dblptr := false
    end;
    enterid(cp)
  end;

  begin                                                       (*name:*)
                                                              (*******)

    entstdtyp(63, intptr);                                    (*integer*)
    entstdtyp(52, lintptr);                                   (*linteger*)
    entstdtyp(54, crdptr);                                    (*cardinal*)
    entstdtyp(56, lcrdptr);                                   (*lcardinal*)
    entstdtyp(64, realptr);                                   (*real*)
    entstdtyp(58, srealptr);                                  (*sreal*)
    entstdtyp(59, lrealptr);                                  (*lreal*)
    entstdtyp(65, charptr);                                   (*char*)
    entstdtyp(66, boolptr);                                   (*boolean*)
    usclrptr := cp; { save to satisfy broken tags }
    entstdtyp(67, textptr);                                   (*text*)
    entstdtyp(73, exceptptr);                                 (*exception*)
    entstdtyp(76, stringptr);                                 (*string*)
    entstdtyp(77, pstringptr);                                (*pointer to string*)
    entstdtyp(78, byteptr);                                   (*byte*)
    entstdtyp(79, vectorptr);                                 (*vector*)
    entstdtyp(80, matrixptr);                                 (*matrix*)
    entstdtyp(81, abyteptr);                                  (*array of bytes*)
    entstdtyp(82, scharptr);                                  (*set of char*)
    entstdtyp(85, fbyteptr);                                  (*file of byte*)
    entstdtyp(86, pbyteptr);                                  (*pointer to byte*)
    entstdtyp(87, pabyteptr);                            (*pointer to abyte*)

    cp1 := nil;
    for i := 1 to 2 do
      begin new(cp,konst); ininam(cp);                        (*false,true*)
        with cp^ do
          begin klass := konst; strassvr(name, na[i]); idtype := boolptr;
            next := cp1; values.intval := true; values.ival := i - 1;
          end;
        enterid(cp); cp1 := cp
      end;
    boolptr^.fconst := cp;

    entstdhdr(3); inputptr := cp;                             (*input*)
    entstdhdr(4); outputptr := cp;                            (*output*)
    entstdhdr(33); prdptr := cp;                              (*prd*)
    entstdhdr(34); prrptr := cp;                              (*prr*)
    entstdhdr(70); errorptr := cp;                            (*error*)
    entstdhdr(71); listptr := cp;                             (*list*)
    entstdhdr(72); commandptr := cp;                          (*command*)

    for i := 27 to 32 do
      begin
        new(cp,vars); ininam(cp);                                (*parameter of predeclared functions*)
        with cp^ do
          begin klass := vars; strassvr(name, '         '); idtype := realptr;
            vkind := actual; next := nil; vlev := 1; vaddr := 0;
            isloc := false; threat := false; forcnt := 0; part := ptval; 
            hdr := false; vext := false; vmod := nil; inilab := -1; 
            ininxt := nil; dblptr := false
          end;
        new(cp1,func,declared,actual); ininam(cp1);            (*sin,cos,exp*)
        with cp1^ do                                           (*sqrt,ln,arctan*)
          begin klass := func; strassvr(name, na[i]); idtype := realptr;
            pflist := cp; pfdeckind := declared;
            pfkind := actual; forwdecl := false; sysrot := true; extern := extnone;
            cconv := false; pfprp := 0; pfpro := nil; pflev := 0; pfname := i - 12;
            pfaddr := 0; pext := false; pmod := nil;
            pfattr := fpanone; grpnxt := nil; grppar := cp1; pfvid := nil
          end;
        enterid(cp1)
      end;

    entstdintcst(36, intptr, pmmaxint);                          (*maxint*)
    entstdlngcst(53, lintptr, -1, pmmaxint);                     (*maxlint*)
    entstdintcst(55, crdptr, crdmax);                            (*maxcrd*)
    entstdlngcst(57, lcrdptr, -1, -1);                           (*maxlcrd*)
    entstdintcst(68, charptr, ordmaxchar);                     (*maxlcrd*)
    entstdrlcst(60, realptr, 1.79769313486231e308);           (*maxreal*)
    entstdrlcst(61, srealptr, 3.40282346638528e38);           (*maxsreal*)
    entstdrlcst(62, lrealptr, 1.79769313486231e308);          (*maxlreal*)

    entstdprocfunc(proc, 5,  1,  nil);     { get }
    entstdprocfunc(proc, 6,  2,  nil);     { put }
    entstdprocfunc(proc, 7,  3,  nil);     { reset }
    entstdprocfunc(proc, 8,  4,  nil);     { rewrite }
    entstdprocfunc(proc, 9,  5,  nil);     { read }
    entstdprocfunc(proc, 10, 6,  nil);     { write }
    entstdprocfunc(proc, 11, 7,  nil);     { pack }
    entstdprocfunc(proc, 12, 8,  nil);     { unpack }
    entstdprocfunc(proc, 13, 9,  nil);     { new }
    entstdprocfunc(proc, 15, 11, nil);     { readln }
    entstdprocfunc(proc, 16, 12, nil);     { writeln }
    entstdprocfunc(func, 17, 1,  nil);     { abs }
    entstdprocfunc(func, 18, 2,  nil);     { sqr }
    entstdprocfunc(func, 19, 3,  nil);     { trunc }
    entstdprocfunc(func, 20, 4,  nil);     { odd }
    entstdprocfunc(func, 21, 5,  nil);     { ord }
    entstdprocfunc(func, 22, 6,  nil);     { chr }
    entstdprocfunc(func, 23, 7,  nil);     { pred }
    entstdprocfunc(func, 24, 8,  nil);     { succ }
    entstdprocfunc(func, 25, 9,  nil);     { eof }
    entstdprocfunc(func, 26, 10, nil);     { eoln }
    entstdprocfunc(func, 37, 16, nil);     { round }
    entstdprocfunc(proc, 38, 17, nil);     { page }
    entstdprocfunc(proc, 39, 18, nil);     { dispose }
    { Note: I was to lazy to overload the keys on these }
    entstdprocfunc(proc, 14, 19, nil);     { assign }
    entstdprocfunc(proc, 35, 20, nil);     { close }
    entstdprocfunc(func, 40, 21, intptr);  { length }
    entstdprocfunc(func, 41, 22, intptr);  { location }
    entstdprocfunc(proc, 42, 23, nil);     { position }
    entstdprocfunc(proc, 43, 24, nil);     { update }
    entstdprocfunc(proc, 44, 25, nil);     { append }
    entstdprocfunc(func, 45, 26, boolptr); { exists }
    entstdprocfunc(proc, 46, 27, nil);     { delete }
    entstdprocfunc(proc, 47, 28, nil);     { change }
    entstdprocfunc(proc, 51, 29, nil);     { halt }
    entstdprocfunc(proc, 69, 30, nil);     { assert }
    entstdprocfunc(proc, 74, 31, nil);     { throw }
    entstdprocfunc(func, 75, 32, intptr);  { max }
    entstdprocfunc(proc, 83, 32, nil);     { refer }
    entstdprocfunc(proc, 84, 33, nil);     { seterr }

    { standard exceptions }
    entstdexp('ValueOutOfRange                 ');
    entstdexp('ArrayLengthMatch                ');
    entstdexp('CaseValueNotFound               ');
    entstdexp('ZeroDivide                      ');
    entstdexp('InvalidOperand                  ');
    entstdexp('NilPointerDereference           ');
    entstdexp('RealOverflow                    ');
    entstdexp('RealUnderflow                   ');
    entstdexp('RealProcessingFault             ');
    entstdexp('TagValueNotActive               ');
    entstdexp('TooManyFiles                    ');
    entstdexp('FileIsOpen                      ');
    entstdexp('FileAlreadyNamed                ');
    entstdexp('FileNotOpen                     ');
    entstdexp('FileModeIncorrect               ');
    entstdexp('InvalidFieldSpecification       ');
    entstdexp('InvalidRealNumber               ');
    entstdexp('InvalidFractionSpecification    ');
    entstdexp('InvalidIntegerFormat            ');
    entstdexp('IntegerValueOverflow            ');
    entstdexp('InvalidRealFormat               ');
    entstdexp('EndOfFile                       ');
    entstdexp('InvalidFilePosition             ');
    entstdexp('FilenameTooLong                 ');
    entstdexp('FileOpenFail                    ');
    entstdexp('FileSIzeFail                    ');
    entstdexp('FileCloseFail                   ');
    entstdexp('FileReadFail                    ');
    entstdexp('FileWriteFail                   ');
    entstdexp('FilePositionFail                ');
    entstdexp('FileDeleteFail                  ');
    entstdexp('FileNameChangeFail              ');
    entstdexp('SpaceAllocateFail               ');
    entstdexp('SpaceReleaseFail                ');
    entstdexp('SpaceAllocateNegative           ');
    entstdexp('CannotPerformSpecial            ');
    entstdexp('CommandLineTooLong              ');
    entstdexp('ReadPastEOF                     ');
    entstdexp('FileTransferLengthZero          ');
    entstdexp('FileSizeTooLarge                ');
    entstdexp('FilenameEmpty                   ');
    entstdexp('CannotOpenStandard              ');
    entstdexp('TooManyTemporaryFiles           ');
    entstdexp('InputBufferOverflow             ');
    entstdexp('TooManyThreads                  ');
    entstdexp('CannotStartThread               ');
    entstdexp('InvalidThreadHandle             ');
    entstdexp('CannotStopThread                ');
    entstdexp('TooManyIntertaskLocks           ');
    entstdexp('InvalidLockHandle               ');
    entstdexp('LockSequenceFail                ');
    entstdexp('TooManySignals                  ');
    entstdexp('CannotCreateSignal              ');
    entstdexp('InvalidSignalHandle             ');
    entstdexp('CannotDeleteSignal              ');
    entstdexp('CannotSendSignal                ');
    entstdexp('WaitForSignalFail               ');
    entstdexp('FieldNotBlank                   ');
    entstdexp('ReadOnWriteOnlyFile             ');
    entstdexp('WriteOnReadOnlyFile             ');
    entstdexp('FileBufferVariableUndefined     ');
    entstdexp('NondecimalRadixOfNegative       ');
    entstdexp('InvalidArgumentToLn             ');
    entstdexp('InvalidArgumentToSqrt           ');
    entstdexp('CannotResetOrRewriteStandardFile');
    entstdexp('CannotResetWriteOnlyFile        ');
    entstdexp('CannotRewriteReadOnlyFile       ');
    entstdexp('SetElementOutOfRange            ');
    entstdexp('RealArgumentTooLarge            ');
    entstdexp('BooleanOperatorOfNegative       ');
    entstdexp('InvalidDivisorToMod             ');
    entstdexp('PackElementsOutOfBounds         ');
    entstdexp('UnpackElementsOutOfBounds       ');
    entstdexp('CannotResetClosedTempFile       ');
    entstdexp('ReadCharacterMismatch           ');
  end (*entstdnames*) ;

  procedure enterundecl;
  begin
    new(utypptr,types); ininam(utypptr);
    with utypptr^ do
      begin klass := types; strassvr(name, '         '); idtype := nil end;
    new(ucstptr,konst); ininam(ucstptr);
    with ucstptr^ do
      begin klass := konst; strassvr(name, '         '); idtype := nil;
        next := nil; values.intval := true; values.ival := 0
      end;
    new(uvarptr,vars); ininam(uvarptr);
    with uvarptr^ do
      begin klass := vars; strassvr(name, '         '); idtype := nil;
        vkind := actual; next := nil; vlev := 0; vaddr := 0;
        isloc := false; threat := false; forcnt := 0; part := ptval; 
        hdr := false; vext := false; vmod := nil; inilab := -1; ininxt := nil;
        dblptr := false
      end;
    new(ufldptr,field); ininam(ufldptr);
    with ufldptr^ do
      begin klass := field; strassvr(name, '         '); idtype := nil;
        next := nil; fldaddr := 0; varnt := nil; varlb := nil;
        tagfield := false; taglvl := 0; varsaddr := 0;
        varssize := 0; vartl := -1
      end;
    new(uprcptr,proc,declared,actual); ininam(uprcptr);
    with uprcptr^ do
      begin klass := proc; strassvr(name, '         '); idtype := nil;
        pfdeckind := declared; pfkind := actual;
        forwdecl := false; next := nil; sysrot := false; extern := extnone;
        cconv := false; pfprp := 0; pfpro := nil;
        pflev := 0; genlabel(pfname); pflist := nil;
        pmod := nil; grpnxt := nil; grppar := uprcptr;
        pfvid := nil
      end;
    new(ufctptr,func,declared,actual); ininam(ufctptr);
    with ufctptr^ do
      begin klass := func; strassvr(name, '         '); idtype := nil;
        pfdeckind := declared; pfkind := actual;
        next := nil; forwdecl := false; sysrot := false; extern := extnone;
        cconv := false; pfprp := 0; pfpro := nil;
        pflev := 0; genlabel(pfname); pflist := nil;
        pmod := nil; grpnxt := nil; grppar := ufctptr;
        pfvid := nil
      end
  end (*enterundecl*) ;

  { tear down storage allocations from enterundecl }
  procedure exitundecl;
  begin
    putnam(utypptr);
    putnam(ucstptr);
    putnam(uvarptr);
    putnam(ufldptr);
    putnam(uprcptr);
    putnam(ufctptr);
  end (*exitundecl*) ;

  { parse command line options }
  procedure paropt;
  var w(fillen): string; { word holder }
      err: boolean; { error flag }
      optfnd: boolean; { option found }
      ii: lininx; { index for incbuf }
      setpos, setneg: boolean; { set flag positive or negative }

  { set true/false flag }
  procedure setflg(view a, n: string; var f, s: boolean);
  var ts: packed array [1..40] of char;
  begin
    if compp(w, n) or compp(w, a) then begin
      f := true; s := true; optfnd := true;
      if setpos then f := true;
      if setneg then f := false
    end else begin
      copy(ts, 'n'); cat(ts, n);
      if compp(w, ts) then begin
        f := false; s := true; optfnd := true;
        if setpos then f := true;
        if setneg then f := false
      end else if len(a) >= 1 then begin
        copy(ts, 'n'); cat(ts, a);
        if compp(w, ts) then begin
          f := false; s := true; optfnd := true;
          if setpos then f := true;
          if setneg then f := false
        end
      end
    end
  end;

  begin
    parse.skpspc(cmdhan);
    { options lead with '-' on every platform, matching the parcmd convention
      used by the rest of the toolchain. The windows option character '/'
      would collide with unix style paths when the windows tools are driven
      under an exe emulator, and would reject the '-' options pc passes. }
    while parse.chkchr(cmdhan) = '-' do begin
      optfnd := false; setpos := false; setneg := false;
      parse.getchr(cmdhan); { skip option char }
      if parse.chkchr(cmdhan) = '-' then
        parse.getchr(cmdhan); { skip optional double dash }
      parse.parlab(cmdhan, w, err);
      if err then begin
        writeln('*** No valid option found'); goto 99
      end;
      { allow +/- at end of option for compatibility }
      if (parse.chkchr(cmdhan) = '+') or (parse.chkchr(cmdhan) = '-') then begin
        if parse.chkchr(cmdhan) = '+' then setpos := true else setneg := true;
        parse.getchr(cmdhan)
      end;
      setflg('a',  'debugflt',   option[1],  options[1]);
      setflg('b',  'prtlab',     option[2],  options[2]);
      setflg('c',  'lstcod',     option[3],  options[3]);
      setflg('d',  'chk',        option[4],  options[4]);
      setflg('e',  'machdeck',   option[5],  options[5]);
      setflg('f',  'debugsrc',   option[6],  options[6]);
      setflg('g',  'prtlabdef',  option[7],  options[7]);
      setflg('h',  'sourceset',  option[8],  options[8]);
      setflg('i',  'varblk',     option[9],  options[9]);
      setflg('ee', 'experror',   option[10], options[10]);
      setflg('',   'echoline',   option[11], options[11]);
      setflg('l',  'list',       option[12], options[12]);
      setflg('m',  'breakheap',  option[13], options[13]);
      setflg('n',  'recycle',    option[14], options[14]);
      setflg('o',  'chkoverflo', option[15], options[15]);
      setflg('p',  'chkreuse',   option[16], options[16]);
      setflg('q',  'chkundef',   option[17], options[17]);
      setflg('r',  'reference',  option[18], options[18]);
      setflg('s',  'iso7185',    option[19], options[19]);
      setflg('t',  'prttables',  option[20], options[20]);
      setflg('u',  'undestag',   option[21], options[21]);
      setflg('v',  'chkvar',     option[22], options[22]);
      setflg('w',  'debug',      option[23], options[23]);
      setflg('x',  'prtlex',     option[24], options[24]);
      setflg('y',  'prtdisplay', option[25], options[25]);
      setflg('z',  'lineinfo',   option[26], options[26]);
      { module path: -md=path or -modules=path or -mp=path }
      if compp(w, 'md') or compp(w, 'modules') or
         compp(w, 'modulepath') or compp(w, 'mp') then begin
        optfnd := true;
        parse.skpspc(cmdhan);
        if parse.chkchr(cmdhan) <> '=' then begin
          writeln('*** Missing "=" for module path'); goto 99
        end;
        parse.getchr(cmdhan); { skip '=' }
        { append to incbuf with ';' separator: ':' collides with windows
          drive letters (C:\...) }
        ii := maxlin;
        while (incbuf[ii] = ' ') and (ii > 1) do ii := ii-1;
        if incbuf[ii] <> ' ' then begin
          if ii < maxlin then ii := ii+1;
          if ii < maxlin-1 then begin incbuf[ii] := ';'; ii := ii+1 end
        end;
        if parse.chkchr(cmdhan) = '"' then begin
          { a path in quotes runs to the end quote, and can have spaces }
          parse.getchr(cmdhan);
          while (parse.chkchr(cmdhan) <> '"') and
                not parse.endlin(cmdhan) do begin
            if ii >= maxlin then begin
              writeln('*** Include path too long'); goto 99
            end;
            incbuf[ii] := parse.chkchr(cmdhan);
            parse.getchr(cmdhan);
            ii := ii+1
          end;
          if parse.chkchr(cmdhan) = '"' then parse.getchr(cmdhan)
        end else while (parse.chkchr(cmdhan) <> ' ') and
              not parse.endlin(cmdhan) do begin
          if ii >= maxlin then begin
            writeln('*** Include path too long'); goto 99
          end;
          incbuf[ii] := parse.chkchr(cmdhan);
          parse.getchr(cmdhan);
          ii := ii+1
        end
      end;
      { error file: -errfile=file or -ef=file }
      if compp(w, 'errfile') or compp(w, 'ef') then begin
        optfnd := true;
        parse.skpspc(cmdhan);
        if parse.chkchr(cmdhan) <> '=' then begin
          writeln('*** Missing "=" for error file'); goto 99
        end;
        parse.getchr(cmdhan); { skip '=' }
        if parse.chkchr(cmdhan) = '"' then
          parse.parstr(cmdhan, errfil, err)
        else
          parse.parfil(cmdhan, errfil, false, err);
        err := not err;
        if not err then begin
          writeln('*** Error: error filename not found'); goto 99
        end;
        errfval := true
      end;
      { listing to file: --list=<file> (or -l=<file>) redirects the full source
        listing (with inline error markers and the error summary) to a file. The
        list flag itself is already set true by setflg above. }
      if (compp(w, 'list') or compp(w, 'l')) and (parse.chkchr(cmdhan) = '=') then
      begin
        optfnd := true;
        parse.getchr(cmdhan); { skip '=' }
        if parse.chkchr(cmdhan) = '"' then
          parse.parstr(cmdhan, errfil, err)
        else
          parse.parfil(cmdhan, errfil, false, err);
        err := not err;
        if not err then begin
          writeln('*** Error: list filename not found'); goto 99
        end;
        errfval := true; lstfull := true
      end;
      setflg('mal', 'mrkasslin', option[28], options[28]);
      setflg('amd64_sysv', 'amd64_sysv', option[29], options[29]);
      setflg('amdpar', 'amdpar', option[30], options[30]);
      setflg('win64', 'win64', option[31], options[31]);
      setflg('arm64_sysv', 'arm64_sysv', option[32], options[32]);
      setflg('arm64_mac', 'arm64_mac', option[33], options[33]);
      if not optfnd then begin
        writeln('*** Unknown option ', w:*); goto 99
      end;
      parse.skpspc(cmdhan)
    end
  end;

  { place options in flags }
  procedure plcopt;
  var oi: 1..maxopt;
  begin
    for oi := 1 to maxopt do if options[oi] then
      case oi of
        2: doprtlab := option[oi];
        3: prcode := option[oi];
        4: debug := option[oi];
        9: chkvbk := option[oi];
        10: experr := option[oi];
        12: list := option[oi];
        18: chkref := option[oi];
        19: iso7185 := option[oi];

        20: prtables := option[oi];
        21: chkudtc := option[oi];
        22: chkvar := option[oi];
        24: dodmplex := option[oi];
        25: dodmpdsp := option[oi];
        26: dolineinfo := option[oi];
        29: amd64_sysv := option[oi];
        30: amdpar := option[oi];
        31: windows := option[oi];
        32: arm64_sysv := option[oi];
        { these are backend options }
        1:; 5:; 6:; 7:; 8:; 11:; 13:; 14:; 15:; 16:;
        17:; 23:; 27:; 28:; 33:;
      end
  end;

  procedure initscalars;
  var i: integer; oi: 1..maxopt; cm: cardinal;
  begin fwptr := nil; 
    for oi := 1 to maxopt do
      begin option[oi] := false; options[oi] := false end;
    { initialize option name tables }
    opts[1]  := 'a         '; opts[2]  := 'b         ';
    opts[3]  := 'c         '; opts[4]  := 'd         ';
    opts[5]  := 'e         '; opts[6]  := 'f         ';
    opts[7]  := 'g         '; opts[8]  := 'h         ';
    opts[9]  := 'i         '; opts[10] := 'ee        ';
    opts[11] := '          '; opts[12] := 'l         ';
    opts[13] := 'm         '; opts[14] := 'n         ';
    opts[15] := 'o         '; opts[16] := 'p         ';
    opts[17] := 'q         '; opts[18] := 'r         ';
    opts[19] := 's         '; opts[20] := 't         ';
    opts[21] := 'u         '; opts[22] := 'v         ';
    opts[23] := 'w         '; opts[24] := 'x         ';
    opts[25] := 'y         '; opts[26] := 'z         ';
    opts[27] := 'md        '; opts[28] := 'mal       ';
    opts[29] := 'amd64_sysv';
    opts[30] := 'amdpar    ';
    opts[31] := 'win64     ';
    opts[32] := 'arm64_sysv';
    opts[33] := 'arm64_mac ';
    optsl[1]  := 'debugflt  '; optsl[2]  := 'prtlab    ';
    optsl[3]  := 'lstcod    '; optsl[4]  := 'chk       ';
    optsl[5]  := 'machdeck  '; optsl[6]  := 'debugsrc  ';
    optsl[7]  := 'prtlabdef '; optsl[8]  := 'sourceset ';
    optsl[9]  := 'varblk    '; optsl[10] := 'experror  ';
    optsl[11] := 'echoline  '; optsl[12] := 'list      ';
    optsl[13] := 'breakheap '; optsl[14] := 'recycle   ';
    optsl[15] := 'chkoverflo'; optsl[16] := 'chkreuse  ';
    optsl[17] := 'chkundef  '; optsl[18] := 'reference ';
    optsl[19] := 'iso7185   '; optsl[20] := 'prttables ';
    optsl[21] := 'undestag  '; optsl[22] := 'chkvar    ';
    optsl[23] := 'debug     '; optsl[24] := 'prtlex    ';
    optsl[25] := 'prtdisplay'; optsl[26] := 'lineinfo  ';
    optsl[27] := 'modules   '; optsl[28] := 'mrkasslin ';
    optsl[29] := 'amd64_sysv';
    optsl[30] := 'amdpar    ';
    optsl[31] := 'win64     ';
    optsl[32] := 'arm64_sysv';
    optsl[33] := 'arm64_mac ';
    prtables := false; option[20] := false; list := false; option[12] := false;
    prcode := true; option[3] := true; debug := true; option[4] := true;
    chkvar := true; option[22] := true; chkref := true; option[18] := true;
    chkudtc := true; option[21] := true; option[19] := false; iso7185 := false;
    dodmplex := false; doprtryc := false; doprtlab := false; dodmpdsp := false;
    chkvbk := false; option[9] := false; experr := true; option[10] := true;
    amd64_sysv := false; option[29] := false;
    amdpar := false; option[30] := false;
    windows := false; option[31] := false;
    arm64_sysv := false; option[32] := false;
    dolineinfo := true; option[26] := true;
    dp := true; errinx := 0;
    intlabel := 0; kk := maxids; fextfilep := nil; wthstk := nil;
    { single display entry for top level }
    lc := -ptrsize; gc := 0;
    (* note in the above reservation of buffer store for 2 text files *)
    ic := 3;
    incstk := nil; inclst := nil; chcnt := 0;
    gattr.nneg := false;
    mxint10 := maxint div 10;
    maxpow10 := 1; while maxpow10 < mxint10 do maxpow10 := maxpow10*10;
    { Find the cardinal maximum of the target. Where its integer is smaller
      than ours, that is twice its maxint and one. Where it is the same size
      that would overflow, and it is all the bits of a cardinal set instead.
      It is calculated as we run, and not a constant, because a constant
      would take its value from the compiler that compiles this one, and that
      from the one before, back to a compiler whose cardinal stopped at
      maxint. }
    if pmmaxint < maxint then
      begin crdmax := pmmaxint; crdmax := crdmax*2+1 end
    else begin cm := 0; cm := not cm; crdmax := c2i(cm) end;
    tmplst := nil; { clear temps list }
    tmpfre := nil; { clear temps free list }
    riplst := nil; { clear rip label list }

    for i := 1 to maxftl do errtbl[i] := 0; { initialize error tracking }
    for i := 1 to maxftl do errltb[i] := nil;
    toterr := 0; { clear error count }
    vecmode := false; vectyp := nil; veccnt := 0; vecdms := 1;
    prpasg := false; prpres := nil; prpfin := false;
    moddes := false; modtry := false; modnxt := 0;
    settgt := nil; setcl := setsize; setcr := setsize;
    vecfix := true;
    vecidx[1] := 0; vecidx[2] := 0; veclen[1] := 0; veclen[2] := 0;
    veclnt[1] := 0; veclnt[2] := 0;
    { clear the recycling tracking counters }
    strcnt := 0; { strings }
    cspcnt := 0; { constants }
    stpcnt := 0; { structures }
    ctpcnt := 0; { identifiers }
    lbpcnt := 0; { label counts }
    filcnt := 0; { file tracking counts }
    cipcnt := 0; { case entry tracking counts }
    ttpcnt := 0; { tag tracking entry counts }
    wtpcnt := 0; { with tracking entry counts }

    { clear id counts }
    ctpsnm := 0;
    stpsnm := 0
  end (*initscalars*) ;

  procedure initsets;
  begin
    constbegsys := [lparent,notsy,intconst,realconst,stringconst,ident,lbrack];
    simptypebegsys := [lparent,addop,intconst,realconst,stringconst,ident];
    typebegsys:=[arrow,packedsy,arraysy,recordsy,setsy,filesy]+simptypebegsys;
    typedels := [arraysy,recordsy,setsy,filesy];
    pfbegsys := [procsy,funcsy,overloadsy,staticsy,virtualsy,overridesy,
                 operatorsy,propertysy];
    blockbegsys := [privatesy,labelsy,constsy,typesy,fixedsy,varsy,beginsy]+pfbegsys;
    selectsys := [arrow,period,lbrack];
    facbegsys := [intconst,realconst,stringconst,ident,lparent,lbrack,notsy,nilsy,
                  inheritedsy];
    statbegsys := [beginsy,gotosy,ifsy,whilesy,repeatsy,forsy,withsy,casesy,
                   trysy];
  end (*initsets*) ;

  procedure inittables;
    procedure reswords;
    begin
      rw[ 1] := 'if       '; rw[ 2] := 'do       '; rw[ 3] := 'of       ';
      rw[ 4] := 'to       '; rw[ 5] := 'in       '; rw[ 6] := 'or       ';
      rw[ 7] := 'end      '; rw[ 8] := 'for      '; rw[ 9] := 'var      ';
      rw[10] := 'div      '; rw[11] := 'mod      '; rw[12] := 'set      ';
      rw[13] := 'and      '; rw[14] := 'not      '; rw[15] := 'nil      ';
      rw[16] := 'then     '; rw[17] := 'else     '; rw[18] := 'with     ';
      rw[19] := 'goto     '; rw[20] := 'case     '; rw[21] := 'type     ';
      rw[22] := 'file     '; rw[23] := 'begin    '; rw[24] := 'until    ';
      rw[25] := 'while    '; rw[26] := 'array    '; rw[27] := 'const    ';
      rw[28] := 'label    '; rw[29] := 'repeat   '; rw[30] := 'record   ';
      rw[31] := 'downto   '; rw[32] := 'packed   '; rw[33] := 'program  ';
      rw[34] := 'function '; rw[35] := 'procedure'; rw[36] := 'forward  ';
      rw[37] := 'module   '; rw[38] := 'uses     '; rw[39] := 'private  ';
      rw[40] := 'external '; rw[41] := 'view     '; rw[42] := 'fixed    ';
      rw[43] := 'process  '; rw[44] := 'monitor  '; rw[45] := 'share    ';
      rw[46] := 'class    '; rw[47] := 'is       '; rw[48] := 'overload ';
      rw[49] := 'override '; rw[50] := 'reference'; rw[51] := 'joins    ';
      rw[52] := 'static   '; rw[53] := 'inherited'; rw[54] := 'self     ';
      rw[55] := 'virtual  '; rw[56] := 'try      '; rw[57] := 'except   ';
      rw[58] := 'extends  '; rw[59] := 'on       '; rw[60] := 'result   ';
      rw[61] := 'operator '; rw[62] := 'out      '; rw[63] := 'property ';
      rw[64] := 'channel  '; rw[65] := 'stream   '; rw[66] := 'xor      ';
      rw[67] := 'cexternal'; rw[68] := 'mexternal';
    end (*reswords*) ;

    procedure symbols;
    var i: integer;
    begin
      rsy[ 1] := ifsy;       rsy[ 2] := dosy;       rsy[ 3] := ofsy;
      rsy[ 4] := tosy;       rsy[ 5] := relop;      rsy[ 6] := addop;
      rsy[ 7] := endsy;      rsy[ 8] := forsy;      rsy[ 9] := varsy;
      rsy[10] := mulop;      rsy[11] := mulop;      rsy[12] := setsy;
      rsy[13] := mulop;      rsy[14] := notsy;      rsy[15] := nilsy;
      rsy[16] := thensy;     rsy[17] := elsesy;     rsy[18] := withsy;
      rsy[19] := gotosy;     rsy[20] := casesy;     rsy[21] := typesy;
      rsy[22] := filesy;     rsy[23] := beginsy;    rsy[24] := untilsy;
      rsy[25] := whilesy;    rsy[26] := arraysy;    rsy[27] := constsy;
      rsy[28] := labelsy;    rsy[29] := repeatsy;   rsy[30] := recordsy;
      rsy[31] := downtosy;   rsy[32] := packedsy;   rsy[33] := progsy;
      rsy[34] := funcsy;     rsy[35] := procsy;     rsy[36] := forwardsy;
      rsy[37] := modulesy;   rsy[38] := usessy;      rsy[39] := privatesy;
      rsy[40] := externalsy; rsy[41] := viewsy;      rsy[42] := fixedsy;
      rsy[43] := processsy;  rsy[44] := monitorsy;   rsy[45] := sharesy;
      rsy[46] := classsy;    rsy[47] := issy;        rsy[48] := overloadsy;
      rsy[49] := overridesy; rsy[50] := referencesy; rsy[51] := joinssy;
      rsy[52] := staticsy;   rsy[53] := inheritedsy; rsy[54] := selfsy;
      rsy[55] := virtualsy;  rsy[56] := trysy;       rsy[57] := exceptsy;
      rsy[58] := extendssy;  rsy[59] := onsy;        rsy[60] := resultsy;
      rsy[61] := operatorsy; rsy[62] := outsy;       rsy[63] := propertysy;
      rsy[64] := channelsy;  rsy[65] := streamsy;    rsy[66] := addop;
      rsy[67] := cexternalsy; rsy[68] := mexternalsy;

      for i := ordminchar to ordmaxchar do ssy[chr(i)] := othersy;
      ssy['+'] := addop ;   ssy['-'] := addop;    ssy['*'] := mulop;
      ssy['/'] := mulop ;   ssy['('] := lparent;  ssy[')'] := rparent;
      ssy['$'] := othersy ; ssy['='] := relop;    ssy[' '] := othersy;
      ssy[','] := comma ;   ssy['.'] := period;   ssy['''']:= othersy;
      ssy['['] := lbrack ;  ssy[']'] := rbrack;   ssy[':'] := colon;
      ssy['^'] := arrow ;   ssy['<'] := relop;    ssy['>'] := relop;
      ssy[';'] := semicolon; ssy['@'] := arrow;   ssy['#'] := numsy;
      ssy['}'] := othersy;
    end (*symbols*) ;

    procedure rators;
      var i: integer;
    begin
      for i := 1 to maxres (*nr of res words*) do rop[i] := noop;
      rop[5] := inop; rop[10] := idiv; rop[11] := imod;
      rop[6] := orop; rop[13] := andop; rop[66] := xorop;
      for i := ordminchar to ordmaxchar do sop[chr(i)] := noop;
      sop['+'] := plus; sop['-'] := minus; sop['*'] := mul; sop['/'] := rdiv;
      sop['='] := eqop; sop['<'] := ltop;  sop['>'] := gtop;
    end (*rators*) ;

    procedure procmnemonics;
    begin
      { There are two mnemonics that have no counterpart in the
        assembler/interpreter: wro, pak. I didn't find a generator for them, and
        suspect they are abandoned. The mnemmonics rst and sav are for
        "mark" and "release", which are no longer used. }
      sna[ 1] :='get '; sna[ 2] :='put '; sna[ 3] :='rdi '; sna[ 4] :='rdr ';
      sna[ 5] :='rdc '; sna[ 6] :='wri '; sna[ 7] :='wro '; sna[ 8] :='wrr ';
      sna[ 9] :='wrc '; sna[10] :='wrs '; sna[11] :='pak '; sna[12] :='new ';
      sna[13] :='rst '; sna[14] :='eln '; sna[15] :='sin '; sna[16] :='cos ';
      sna[17] :='exp '; sna[18] :='sqt '; sna[19] :='log '; sna[20] :='atn ';
      sna[21] :='rln '; sna[22] :='wln '; sna[23] :='sav ';
      { new procedure/function memonics for p5/p6 }
      sna[24]  :='pag '; sna[25]  :='rsf '; sna[26]  :='rwf '; sna[27]  :='wrb ';
      sna[28]  :='wrf '; sna[29]  :='dsp '; sna[30]  :='wbf '; sna[31]  :='wbi ';
      sna[32]  :='wbr '; sna[33]  :='wbc '; sna[34]  :='wbb '; sna[35]  :='rbf ';
      sna[36]  :='rsb '; sna[37]  :='rwb '; sna[38]  :='gbf '; sna[39]  :='pbf ';
      sna[40]  :='rib '; sna[41]  :='rcb '; sna[42]  :='nwl '; sna[43]  :='dsl ';
      sna[44]  :='eof '; sna[45]  :='efb '; sna[46]  :='fbv '; sna[47]  :='fvb ';
      sna[48]  :='wbx '; sna[49]  :='asst'; sna[50]  :='clst'; sna[51]  :='pos ';
      sna[52]  :='upd '; sna[53]  :='appt'; sna[54]  :='del '; sna[55]  :='chg ';
      sna[56]  :='len '; sna[57]  :='loc '; sna[58]  :='exs '; sna[59]  :='assb';
      sna[60]  :='clsb'; sna[61]  :='appb'; sna[62]  :='hlt '; sna[63]  :='ast ';
      sna[64]  :='asts'; sna[65]  :='wrih'; sna[66]  :='wrio'; sna[67]  :='wrib';
      sna[68]  :='wrsp'; sna[69]  :='wiz '; sna[70]  :='wizh'; sna[71]  :='wizo';
      sna[72]  :='wizb'; sna[73]  :='rds '; sna[74]  :='ribf'; sna[75]  :='rdif';
      sna[76]  :='rdrf'; sna[77]  :='rcbf'; sna[78]  :='rdcf'; sna[79]  :='rdsf';
      sna[80]  :='rdsp'; sna[81]  :='aeft'; sna[82]  :='aefb'; sna[83]  :='rdie';
      sna[84]  :='rdre'; sna[85]  :='thw '; sna[86]  :='rdsc'; sna[87]  :='rdx '; 
      sna[88]  :='rdxf'; sna[89]  :='rxb '; sna[90]  :='rxbf'; sna[91]  :='rdih';
      sna[92]  :='rdio'; sna[93]  :='rdib'; sna[94]  :='rifh'; sna[95]  :='rifo';
      sna[96]  :='rifb'; sna[97]  :='ribh'; sna[98]  :='ribo'; sna[99]  :='ribb';
      sna[100] :='rbfh'; sna[101] :='rbfo'; sna[102] :='rbfb'; sna[103] :='rdxh';
      sna[104] :='rdxo'; sna[105] :='rdxb'; sna[106] :='rxfh'; sna[107] :='rxfo';
      sna[108] :='rxfb'; sna[109] :='rxbh'; sna[110] :='rxbo'; sna[111] :='rxbb';
      sna[112] :='rbxh'; sna[113] :='rbxo'; sna[114] :='rbxb'; sna[115] :='sete';
      sna[116] :='wru '; sna[117] :='wuz '; sna[118] :='rdu '; sna[119] :='rduf';
      sna[120] :='wrl '; sna[121] :='wlz '; sna[122] :='wrk '; sna[123] :='wkz ';
      sna[124] :='rdl '; sna[125] :='rdlf'; sna[126] :='rdk '; sna[127] :='rdkf';
      sna[128] :='rsr '; sna[129] :='rsrf';

    end (*procmnemonics*) ;

    procedure instrmnemonics;
    begin { --- are unused codes }
      mn[  0] :='abi'; mn[  1] :='abr'; mn[  2] :='adi'; mn[  3] :='adr';
      mn[  4] :='and'; mn[  5] :='dif'; mn[  6] :='dvi'; mn[  7] :='dvr';
      mn[  8] :='ltc'; mn[  9] :='flo'; mn[ 10] :='flt'; mn[ 11] :='inn';
      mn[ 12] :='int'; mn[ 13] :='ior'; mn[ 14] :='mod'; mn[ 15] :='mpi';
      mn[ 16] :='mpr'; mn[ 17] :='ngi'; mn[ 18] :='ngr'; mn[ 19] :='not';
      mn[ 20] :='odd'; mn[ 21] :='sbi'; mn[ 22] :='sbr'; mn[ 23] :='sgs';
      mn[ 24] :='sqi'; mn[ 25] :='sqr'; mn[ 26] :='sto'; mn[ 27] :='trc';
      mn[ 28] :='uni'; mn[ 29] :='stp'; mn[ 30] :='csp'; mn[ 31] :='dec';
      mn[ 32] :='rip'; mn[ 33] :='fjp'; mn[ 34] :='inc'; mn[ 35] :='ind';
      mn[ 36] :='ixa'; mn[ 37] :='lao'; mn[ 38] :='lca'; mn[ 39] :='ldo';
      mn[ 40] :='mov'; mn[ 41] :='mst'; mn[ 42] :='ret'; mn[ 43] :='sro';
      mn[ 44] :='xjp'; mn[ 45] :='chk'; mn[ 46] :='cup'; mn[ 47] :='equ';
      mn[ 48] :='geq'; mn[ 49] :='grt'; mn[ 50] :='lda'; mn[ 51] :='ldc';
      mn[ 52] :='leq'; mn[ 53] :='les'; mn[ 54] :='lod'; mn[ 55] :='neq';
      mn[ 56] :='str'; mn[ 57] :='ujp'; mn[ 58] :='ord'; mn[ 59] :='chr';
      mn[ 60] :='ujc'; mn[ 61] :='rnd'; mn[ 62] :='pck'; mn[ 63] :='upk';
      mn[ 64] :='rgs'; mn[ 65] :='???'; mn[ 66] :='ipj'; mn[ 67] :='cip';
      mn[ 68] :='lpa'; mn[ 69] :='???'; mn[ 70] :='???'; mn[ 71] :='dmp';
      mn[ 72] :='swp'; mn[ 73] :='tjp'; mn[ 74] :='lip'; mn[ 75] :='ckv';
      mn[ 76] :='???'; mn[ 77] :='cke'; mn[ 78] :='cks'; mn[ 79] :='inv';
      mn[ 80] :='ckl'; mn[ 81] :='cta'; mn[ 82] :='ivt'; mn[ 83] :='xor';
      mn[ 84] :='bge'; mn[ 85] :='ede'; mn[ 86] :='mse'; mn[ 87] :='cjp';
      mn[ 88] :='lnp'; mn[ 89] :='cal'; mn[ 90] :='ret'; mn[ 91] :='cuv';
      mn[ 92] :='suv'; mn[ 93] :='vbs'; mn[ 94] :='vbe'; mn[ 95] :='cvb';
      mn[ 96] :='vis'; mn[ 97] :='vip'; mn[ 98] :='lcp'; mn[ 99] :='cps';
      mn[100] :='cpc'; mn[101] :='aps'; mn[102] :='apc'; mn[103] :='cxs';
      mn[104] :='cxc'; mn[105] :='lft'; mn[106] :='max'; mn[107] :='vdp';
      mn[108] :='spc'; mn[109] :='ccs'; mn[110] :='scp'; mn[111] :='ldp';
      mn[112] :='vin'; mn[113] :='vdd'; mn[114] :='lto'; mn[115] :='ctb';
      mn[116] :='cpp'; mn[117] :='cpr'; mn[118] :='lsa'; mn[119] :='wbs';
      mn[120] :='wbe'; mn[121] :='sfr'; mn[122] :='cuf'; mn[123] :='cif';
      mn[124] :='mpc'; mn[125] :='cvf'; mn[126] :='lsp'; mn[127] :='cpl';
      mn[128] :='sfs'; mn[129] :='sev'; mn[130] :='mdc'; mn[131] :='s2c';
      mn[132] :='adu'; mn[133] :='sbu'; mn[134] :='mpu'; mn[135] :='dvu';
      mn[136] :='mdu';
      mn[137] :='adl'; mn[138] :='sbl'; mn[139] :='mpl'; mn[140] :='dvl';
      mn[141] :='mdl'; mn[142] :='adk'; mn[143] :='sbk'; mn[144] :='mpk';
      mn[145] :='dvk'; mn[146] :='mdk'; mn[147] :='anl'; mn[148] :='orl';
      mn[149] :='xrl'; mn[150] :='ngl'; mn[151] :='abl'; mn[152] :='eql';
      mn[153] :='gtl'; mn[154] :='gtk'; mn[155] :='sxl'; mn[156] :='zxl';
      mn[157] :='lti'; mn[158] :='ltu'; mn[159] :='kti'; mn[160] :='ktu';
      mn[161] :='ltk'; mn[162] :='fll'; mn[163] :='flk'; mn[164] :='mkl';
      mn[165] :='wdr'; mn[166] :='wdo'; mn[167] :='nrr';
      mn[168] :='ads'; mn[169] :='sbs'; mn[170] :='mps';

    end (*instrmnemonics*) ;

    procedure chartypes;
    var i : integer;
    begin
      for i := ordminchar to ordmaxchar do chartp[chr(i)] := illegal;
      chartp['a'] := letter  ;
      chartp['b'] := letter  ; chartp['c'] := letter  ;
      chartp['d'] := letter  ; chartp['e'] := letter  ;
      chartp['f'] := letter  ; chartp['g'] := letter  ;
      chartp['h'] := letter  ; chartp['i'] := letter  ;
      chartp['j'] := letter  ; chartp['k'] := letter  ;
      chartp['l'] := letter  ; chartp['m'] := letter  ;
      chartp['n'] := letter  ; chartp['o'] := letter  ;
      chartp['p'] := letter  ; chartp['q'] := letter  ;
      chartp['r'] := letter  ; chartp['s'] := letter  ;
      chartp['t'] := letter  ; chartp['u'] := letter  ;
      chartp['v'] := letter  ; chartp['w'] := letter  ;
      chartp['x'] := letter  ; chartp['y'] := letter  ;
      chartp['z'] := letter  ;
      chartp['A'] := letter  ;
      chartp['B'] := letter  ; chartp['C'] := letter  ;
      chartp['D'] := letter  ; chartp['E'] := letter  ;
      chartp['F'] := letter  ; chartp['G'] := letter  ;
      chartp['H'] := letter  ; chartp['I'] := letter  ;
      chartp['J'] := letter  ; chartp['K'] := letter  ;
      chartp['L'] := letter  ; chartp['M'] := letter  ;
      chartp['N'] := letter  ; chartp['O'] := letter  ;
      chartp['P'] := letter  ; chartp['Q'] := letter  ;
      chartp['R'] := letter  ; chartp['S'] := letter  ;
      chartp['T'] := letter  ; chartp['U'] := letter  ;
      chartp['V'] := letter  ; chartp['W'] := letter  ;
      chartp['X'] := letter  ; chartp['Y'] := letter  ;
      chartp['Z'] := letter  ;
      chartp['_'] := letter  ;
      chartp['0'] := number  ;
      chartp['1'] := number  ; chartp['2'] := number  ;
      chartp['3'] := number  ; chartp['4'] := number  ;
      chartp['5'] := number  ; chartp['6'] := number  ;
      chartp['7'] := number  ; chartp['8'] := number  ;
      chartp['9'] := number  ; chartp['+'] := special ;
      chartp['-'] := special ; chartp['*'] := special ;
      chartp['/'] := special ; chartp['('] := chlparen;
      chartp[')'] := special ; chartp['$'] := special ;
      chartp['='] := special ; chartp[' '] := chspace ;
      chartp[','] := special ; chartp['.'] := chperiod;
      chartp['''']:= chstrquo; chartp['['] := special ;
      chartp[']'] := special ; chartp[':'] := chcolon ;
      chartp['^'] := special ; chartp[';'] := special ;
      chartp['<'] := chlt    ; chartp['>'] := chgt    ;
      chartp['{'] := chlcmt  ; chartp['}'] := special ;
      chartp['@'] := special ; chartp['!'] := chrem   ;
      chartp['$'] := chhex   ; chartp['&'] := choct   ;
      chartp['%'] := chbin   ; chartp['#'] := special ;

      for i := ordminchar to ordmaxchar do ordint[chr(i)] := 0;
      ordint['0'] := 0;  ordint['1'] := 1;  ordint['2'] := 2;
      ordint['3'] := 3;  ordint['4'] := 4;  ordint['5'] := 5;
      ordint['6'] := 6;  ordint['7'] := 7;  ordint['8'] := 8;
      ordint['9'] := 9;  ordint['a'] := 10; ordint['b'] := 11;
      ordint['c'] := 12; ordint['d'] := 13; ordint['e'] := 14;
      ordint['f'] := 15; ordint['A'] := 10; ordint['B'] := 11;
      ordint['C'] := 12; ordint['D'] := 13; ordint['E'] := 14;
      ordint['F'] := 15;
    end;

    procedure initdx;
    var i: integer;
    begin
      { [sam] if your sizes are not even multiples of
        stackelsize, you are going to need to compensate this.
        entries marked with * go to secondary table }
      cdx[  0] :=  0;                    cdx[  1] :=  0;
      cdx[  2] := +intsize;              cdx[  3] := +realsize;
      cdx[  4] := +intsize;              cdx[  5] := +ptrsize*2;
      cdx[  6] := +intsize;              cdx[  7] := +realsize;
      cdx[  8] :=  4{*};                 cdx[  9] := +intsize-realsize;
      cdx[ 10] := -realsize+intsize;     cdx[ 11] := +ptrsize;
      cdx[ 12] := +ptrsize*2;              cdx[ 13] := +intsize;
      cdx[ 14] := +intsize;              cdx[ 15] := +intsize;
      cdx[ 16] := +realsize;             cdx[ 17] :=  0;
      cdx[ 18] :=  0;                    cdx[ 19] :=  2{*};
      cdx[ 20] :=  0;                    cdx[ 21] := +intsize;
      cdx[ 22] := +realsize;             cdx[ 23] := +intsize;
      cdx[ 24] :=  0;                    cdx[ 25] :=  0;
      cdx[ 26] := 1{*};                  cdx[ 27] := +realsize-intsize;
      cdx[ 28] := +ptrsize*2;              cdx[ 29] :=  0;
      cdx[ 30] :=  0;                    cdx[ 31] :=  2{*};
      cdx[ 32] :=  0;                    cdx[ 33] := +intsize;
      cdx[ 34] :=  2{*};                 cdx[ 35] :=  3{*};
      cdx[ 36] := +intsize;              cdx[ 37] := -adrsize;
      cdx[ 38] := -adrsize;              cdx[ 39] :=  4{*};
      cdx[ 40] := +adrsize*2;            cdx[ 41] :=  0;
      cdx[ 42] :=  2{*};                 cdx[ 43] :=  5{*};
      cdx[ 44] := +intsize;              cdx[ 45] :=  2{*};
      cdx[ 46] :=  0;                    cdx[ 47] :=  6{*};
      cdx[ 48] :=  6{*};                 cdx[ 49] :=  6{*};
      cdx[ 50] := -adrsize;              cdx[ 51] :=  4{*};
      cdx[ 52] :=  6{*};                 cdx[ 53] :=  6{*};
      cdx[ 54] :=  4{*};                 cdx[ 55] :=  6{*};
      cdx[ 56] :=  5{*};                 cdx[ 57] :=  0;
      cdx[ 58] :=  2{*};                 cdx[ 59] :=  0;
      cdx[ 60] :=  0;                    cdx[ 61] :=  +realsize-intsize;
      cdx[ 62] := +adrsize*3;            cdx[ 63] := +adrsize*3;
      cdx[ 64] := +intsize*2;    cdx[ 65] :=  0;
      cdx[ 66] :=  0;                    cdx[ 67] := +ptrsize;
      cdx[ 68] := -adrsize*2;            cdx[ 69] :=  0;
      cdx[ 70] :=  0;                    cdx[ 71] := +ptrsize;
      cdx[ 72] :=  0;                    cdx[ 73] := +intsize;
      cdx[ 74] := -adrsize*2;            cdx[ 75] :=  2{*};
      cdx[ 76] :=  0;                    cdx[ 77] :=  +intsize*2;
      cdx[ 78] := -intsize;              cdx[ 79] :=  +adrsize;
      cdx[ 80] :=  2{*};                 cdx[ 81] :=  0;
      cdx[ 82] :=  0;                    cdx[ 83] := +intsize;
      cdx[ 84] :=  -(adrsize*3+intsize); cdx[ 85] := adrsize*3+intsize;
      cdx[ 86] := 0;                     cdx[ 87] := 0;
      cdx[ 88] := 0;                     cdx[ 89] := 0;
      cdx[ 90] := 0;                     cdx[ 91] := 0;
      cdx[ 92] := 0;                     cdx[ 93] := +intsize;
      cdx[ 94] := 0;                     cdx[ 95] := 0;
      cdx[ 96] := 0;                     cdx[ 97] := 0;
      cdx[ 98] := -adrsize;              cdx[ 99] := 0;
      cdx[100] := 0;                     cdx[101] := +ptrsize*4;
      cdx[102] := +ptrsize*4;            cdx[103] := +intsize+ptrsize;
      cdx[104] := +intsize;              cdx[105] := -adrsize;
      cdx[106] := +ptrsize*2;            cdx[107] := +ptrsize;
      cdx[108] := 0;                     cdx[109] := 0;
      cdx[110] := +ptrsize*3;            cdx[111] := -adrsize;
      cdx[112] := 0;                     cdx[113] := +ptrsize;
      cdx[114] := -adrsize;              cdx[115] := 0;
      cdx[116] := 0;                     cdx[117] := 0;
      cdx[118] := -adrsize;              cdx[119] := 0;
      cdx[120] := 0;                     cdx[121] := 0;
      cdx[122] := 0;                     cdx[123] := +ptrsize;
      cdx[124] := 0;                     cdx[125] := 0;
      cdx[126] := -adrsize;              cdx[127] := -intsize;
      cdx[128] := 0;                     cdx[129] := 0;
      cdx[130] := -adrsize;
      cdx[132] := +intsize;              cdx[133] := +intsize;
      cdx[134] := +intsize;              cdx[135] := +intsize;
      cdx[136] := +intsize;
      { the long instructions take the addresses of their operands, and
        where the result is a long, the address of where to place it, which
        is left as the result }
      for i := 137 to 149 do cdx[i] := +adrsize*2; { binary }
      cdx[150] := +adrsize;              cdx[151] := +adrsize;
      cdx[152] := +adrsize*2-intsize;    cdx[153] := +adrsize*2-intsize;
      cdx[154] := +adrsize*2-intsize;
      cdx[155] := +intsize;              cdx[156] := +intsize;
      cdx[157] := +adrsize-intsize;      cdx[158] := +adrsize-intsize;
      cdx[159] := +adrsize-intsize;      cdx[160] := +adrsize-intsize;
      cdx[161] := 0;
      cdx[162] := +adrsize-realsize;     cdx[163] := +adrsize-realsize;
      cdx[164] := +intsize*2;
      cdx[165] := 0;                     cdx[166] := 0;
      cdx[167] := 0;
      cdx[168] := +intsize;              cdx[169] := +intsize;
      cdx[170] := +intsize;

      { secondary table order is i, r, b, c, a, s, m }
      cdxs[1][1] := +(adrsize+intsize);  { stoi }
      cdxs[1][2] := +(adrsize+realsize); { stor }
      cdxs[1][3] := +(adrsize+intsize);  { stob }
      cdxs[1][4] := +(adrsize+intsize);  { stoc }
      cdxs[1][5] := +(adrsize+adrsize);  { stoa }
      cdxs[1][6] := +(adrsize+ptrsize);  { stos }
      cdxs[1][7] := 0;
      cdxs[1][8] := 0;

      cdxs[2][1] := 0; { deci/inci/ordi/chki/reti/noti }
      cdxs[2][2] := 0; { chkr/retr }
      cdxs[2][3] := 0; { decb/incb/ordb/chkb/retb/notb }
      cdxs[2][4] := 0; { decc/incc/ordc/chkc/retc }
      cdxs[2][5] := 0; { chka/reta/ckl }
      cdxs[2][6] := 0; { chks }
      cdxs[2][7] := 0;
      cdxs[2][8] := 0;

      cdxs[3][1] := +adrsize-intsize;  { indi }
      cdxs[3][2] := +adrsize-realsize; { indr }
      cdxs[3][3] := +adrsize-intsize;  { indb }
      cdxs[3][4] := +adrsize-intsize;  { indc }
      cdxs[3][5] := +adrsize-adrsize;  { inda }
      cdxs[3][6] := +adrsize-ptrsize;  { inds }
      cdxs[3][7] := 0;
      cdxs[3][8] := 0;

      cdxs[4][1] := -intsize;  { ldoi/ldc/lodi/ltc }
      cdxs[4][2] := -realsize; { ldor/ldc/lodr/ltc }
      cdxs[4][3] := -intsize;  { ldob/ldc/lodb/ltc }
      cdxs[4][4] := -intsize;  { ldoc/ldc/lodc/ltc }
      cdxs[4][5] := -adrsize;  { ldoa/ldc/loda/ltc }
      cdxs[4][6] := -ptrsize;  { ldos/ldc/lods/ltc }
      cdxs[4][7] := 0;
      cdxs[4][8] := 0;

      cdxs[5][1] := +intsize;  { sroi/stri }
      cdxs[5][2] := +realsize; { sror/strr }
      cdxs[5][3] := +intsize;  { srob/strb }
      cdxs[5][4] := +intsize;  { sroc/strc }
      cdxs[5][5] := +adrsize;  { sroa/stra }
      cdxs[5][6] := +ptrsize;  { sros/strs }
      cdxs[5][7] := 0;
      cdxs[5][8] := 0;

      { note that all of the comparisions share the same table }
      cdxs[6][1] := +(intsize+intsize)-intsize; { equi/neqi/geqi/grti/leqi/lesi }
      cdxs[6][2] := +(realsize+realsize)-intsize; { equr/neqr/geqr/grtr/leqr/lesr }
      cdxs[6][3] := +(intsize+intsize)-intsize; { equb/neqb/geqb/grtb/leqb/lesb }
      cdxs[6][4] := +(intsize+intsize)-intsize; { equc/neqc/geqc/grtc/leqc/lesc }
      cdxs[6][5] := +(adrsize+intsize)-adrsize; { equa/neqa/geqa/grta/leqa/lesa }
      cdxs[6][6] := +(ptrsize+ptrsize)-intsize; { equs/neqs/geqs/grts/leqs/less }
      cdxs[6][7] := +(adrsize+adrsize)-intsize; { equm/neqm/geqm/grtm/leqm/lesm }
      cdxs[6][8] := +(adrsize*2+adrsize*2)-intsize; { equv/neqv/geqv/grtv/leqv/lesv }

      pdx[ 1]  := +adrsize;             pdx[ 2]  := +adrsize;
      pdx[ 3]  := +adrsize*2;            pdx[ 4]  := +adrsize*2;
      pdx[ 5]  := +adrsize*2;            pdx[ 6]  := +adrsize*3;
      pdx[ 7]  := 0;                    pdx[ 8]  := +(realsize+intsize+adrsize);
      pdx[ 9]  := +(intsize*2+adrsize); pdx[10]  := +(intsize+adrsize*2+intsize);
      pdx[11]  :=  0;                   pdx[12]  := +ptrsize*2;
      pdx[13]  :=  0;                   pdx[14]  := +adrsize-intsize;
      pdx[15]  :=  0;                   pdx[16]  :=  0;
      pdx[17]  :=  0;                   pdx[18]  :=  0;
      pdx[19]  :=  0;                   pdx[20]  :=  0;
      pdx[21]  := +adrsize;              pdx[22]  := +adrsize;
      pdx[23]  :=  0;                   pdx[24]  := +adrsize;
      pdx[25]  := +adrsize;             pdx[26]  := +adrsize;
      pdx[27]  := +(intsize*2+adrsize);  pdx[28]  := +(realsize+intsize*2+adrsize);
      pdx[29]  := +adrsize*2;           pdx[30]  := +(adrsize*2+intsize);
      pdx[31]  := +(intsize+adrsize);   pdx[32]  := +(realsize+adrsize);
      pdx[33]  := +(intsize+adrsize);   pdx[34]  := +(intsize+adrsize);
      pdx[35]  := +(intsize+adrsize*2); pdx[36]  := +adrsize;
      pdx[37]  := +adrsize;             pdx[38]  := +(intsize+adrsize);
      pdx[39]  := +(intsize+adrsize);   pdx[40]  := +(adrsize*2+intsize*2);
      pdx[41]  := +(adrsize*2+intsize*2); pdx[42]  := +(adrsize+intsize*2);
      pdx[43]  := +(adrsize+intsize*2); pdx[44]  := +adrsize-intsize;
      pdx[45]  := +adrsize-intsize;     pdx[46]  := +adrsize;
      pdx[47]  := +(intsize+adrsize);   pdx[48]  := +(intsize+adrsize);
      pdx[49]  := +adrsize*2+intsize;   pdx[50]  := +adrsize;
      pdx[51]  := +adrsize+intsize;     pdx[52]  := +adrsize;
      pdx[53]  := +adrsize;             pdx[54]  := +adrsize+intsize;
      pdx[55]  := +adrsize*2+intsize*2; pdx[56]  := +adrsize-intsize;
      pdx[57]  := +adrsize-intsize;     pdx[58]  := +adrsize+intsize-intsize;
      pdx[59]  := +adrsize*2+intsize;   pdx[60]  := +adrsize;
      pdx[61]  := +adrsize;             pdx[62]  := 0;
      pdx[63]  := +intsize;             pdx[64]  := +adrsize+intsize+intsize;
      pdx[65]  := +adrsize*3;           pdx[66]  := +adrsize*3;
      pdx[67]  := +adrsize*3;           pdx[68]  := +(adrsize*2+intsize);
      pdx[69]  := +adrsize*3;           pdx[70]  := +adrsize*3;
      pdx[71]  := +adrsize*3;           pdx[72]  := +adrsize*3;
      pdx[73]  := +adrsize*2+intsize;    pdx[74]  := +(adrsize*2+intsize*3);
      pdx[75]  := +adrsize*2+intsize;    pdx[76]  := +adrsize*2+intsize;
      pdx[77]  := +(adrsize*2+intsize*3); pdx[78]  := +adrsize*2+intsize;
      pdx[79]  := +adrsize*2+intsize*2;  pdx[80]  := +adrsize*2+intsize;
      pdx[81]  := +adrsize*2+intsize;   pdx[82]  := +adrsize*2+intsize;
      pdx[83]  := +adrsize*2+intsize;   pdx[84]  := +adrsize*2+intsize;
      pdx[85]  := +adrsize;             pdx[86]  := +adrsize*2+intsize;
      pdx[87]  := +adrsize*2;            pdx[88]  := +adrsize*2+intsize;
      pdx[89]  := +(adrsize*2+intsize*2); pdx[90]  := +(adrsize*2+intsize*3);
      pdx[91]  := +adrsize*2;            pdx[92]  := +adrsize*2;
      pdx[93]  := +adrsize*2;            pdx[94]  := +adrsize*2+intsize;
      pdx[95]  := +adrsize*2+intsize;    pdx[96]  := +adrsize*2+intsize;
      pdx[97]  := +(adrsize*2+intsize*2); pdx[98]  := +(adrsize*2+intsize*2);
      pdx[99]  := +(adrsize*2+intsize*2); pdx[100] := +(adrsize*2+intsize*3);
      pdx[101] := +(adrsize*2+intsize*3); pdx[102] := +(adrsize*2+intsize*3);
      pdx[103] := +adrsize*2;            pdx[104] := +adrsize*2;
      pdx[105] := +adrsize*2;            pdx[106] := +adrsize*2+intsize;
      pdx[107] := +adrsize*2+intsize;    pdx[108] := +adrsize*2+intsize;
      pdx[109] := +(adrsize*2+intsize*2); pdx[110] := +(adrsize*2+intsize*2);
      pdx[111] := +(adrsize*2+intsize*2); pdx[112] := +(adrsize*2+intsize*3);
      pdx[113] := +(adrsize*2+intsize*3); pdx[114] := +(adrsize*2+intsize*3);
      pdx[115] := +intsize;
      pdx[116] := +adrsize*3+intsize;    pdx[117] := +adrsize*3+intsize;
      pdx[118] := +adrsize*2+intsize;    pdx[119] := +adrsize*2+intsize*2;
      pdx[120] := +adrsize*2+intsize*2;  pdx[121] := +adrsize*2+intsize*2;
      pdx[122] := +adrsize*2+intsize*2;  pdx[123] := +adrsize*2+intsize*2;
      pdx[124] := +adrsize*2+intsize;    pdx[125] := +adrsize*2+intsize*2;
      pdx[126] := +adrsize*2+intsize;    pdx[127] := +adrsize*2+intsize*2;
      pdx[128] := +adrsize*2;            pdx[129] := +adrsize*2+intsize;
    end;

  begin (*inittables*)
    reswords; symbols; rators;
    instrmnemonics; procmnemonics;
    chartypes; initdx;
  end (*inittables*) ;

begin

  { Suppress unreferenced errors. These are all MPB (machine parameter
    block) equations that need to stay the same between front end and backend. }
  if heapal = 0 then;
  if inthex = 0 then;
  if market = 0 then;
  if markep = 0 then;
  if marksb = 0 then;
  if maxsize = 0 then;

  { supress errors on breakflag, only used in extention packages }
  breakflag := false;
  if breakflag = true then;

  prdopn := false; { set input and output files not open }
  prropn := false;

  (*initialize*)
  (************)
  initscalars; initsets; inittables;

  write('P6 Pascal compiler vs. ', majorver:1, '.', minorver:1);
  if experiment then write('.x');
  writeln;
  if iso7185 then begin
    writeln('Pascal-P6 complies with the requirements of level 0 of ISO/IEC 7185.');
    writeln
  end else begin
    writeln('Pascal-P6 complies with the requirements of Pascaline version 0.4');
    writeln('and the following annexes: A,B,C,E.');
    writeln
  end;

  (*enter standard names and standard types:*)
  (******************************************)
  level := 0; top := 0; ptop := 0;
  with display[0] do
    begin inidsp(display[0]); define := true; occur := blck; bname := nil end;
  enterstdtypes; stdnames; entstdnames; enterundecl;
  top := 1; level := 1;
  with display[1] do
    begin inidsp(display[1]); define := true; occur := blck; bname := nil end;

  for ii := 1 to maxlin do incbuf[ii] := ' '; { clear include line }
  errfopn := false; errfval := false; lstfull := false;

  { parse command line }
  parse.openpar(cmdhan);
  parse.opencommand(cmdhan, 2000);
  paropt; { parse command line options }
  { parse source filename }
  parse.skpspc(cmdhan);
  if parse.endlin(cmdhan) then begin
    writeln('*** Error: input filename not found');
    goto 99
  end;
  if parse.chkchr(cmdhan) = '"' then
    parse.parstr(cmdhan, srcfil, prdval)
  else
    parse.parfil(cmdhan, srcfil, false, prdval);
  prdval := not prdval; { parfil returns err=true on failure }
  if not prdval then begin
    writeln('*** Error: input filename not found');
    goto 99
  end;
  services.brknam(srcfil, p, n, e); { form full filename }
  services.maknam(srcfil, p, n, 'pas');
  services.fulnam(srcfil);
  assign(prd, srcfil);
  paropt; { parse command line options }
  { parse destination filename }
  parse.skpspc(cmdhan);
  if not parse.endlin(cmdhan) then begin
    if parse.chkchr(cmdhan) = '"' then
      parse.parstr(cmdhan, desfil, prrval)
    else
      parse.parfil(cmdhan, desfil, false, prrval);
    prrval := not prrval { parfil returns err=true on failure }
  end else begin
    { no output file given, derive from source }
    services.brknam(srcfil, p, n, e);
    services.maknam(desfil, p, n, 'p6');
    prrval := true
  end;
  if prrval then begin
    services.brknam(desfil, p, n, e);
    services.maknam(desfil, p, n, 'p6');
    assign(prr, desfil)
  end;
  { if no output file exists, turn off output listing }
  if not prrval then prcode := false;
  paropt; { parse command line options }
  plcopt; { place options in flags }

  { the calling convention options are mutually exclusive }
  if (ord(amd64_sysv)+ord(windows)+ord(arm64_sysv)) > 1 then begin
    writeln('*** Options amd64_sysv, win64 and arm64_sysv are mutually exclusive');
    goto 99
  end;

  { open error file if specified }
  if errfval then begin
    services.brknam(errfil, p, n, e);
    services.maknam(errfil, p, n, 'err');
    assign(errf, errfil);
    rewrite(errf);
    errfopn := true
  end;

  (*compile:*)
  (**********)
  reset(prd); prdopn := true;
  if prrval then begin rewrite(prr); prropn := true end;

  { write generator comment }
  if prcode then begin
    writeln(prr, '!');
    writeln(prr, '! Pascal intermediate file Generated by P6 Pascal compiler vs. ',
            majorver:1, '.', minorver:1);
    writeln(prr, '!');
    writeln(prr, 'p       ', srcfil:*); 

    { write initial option values }
    write(prr, 'o ');
    for oi := 1 to maxopt do
      { exclude pint options and unused }
      if not (oi in [7,8,14,15,16,13,17,19,23,1,6,5,18,11,26,27,28,30,31,32,33]) or
         options[oi] then begin
        for oni :=  1 to optlen do 
          if optsl[oi, oni] <> ' ' then write(prr, optsl[oi, oni]);
      if option[oi] then write(prr, '+') else write(prr, '-');
      write(prr, ' ')
    end;
    if prcode then writeln(prr)
  end;

  nvalid := false; { set no lookahead }
  { init for lookahead }
  sy := ident; op := mul; lgth := 0; kk := 1;
  { open input file }
  new(fp); with fp^ do begin
      next := incstk; incstk := fp; priv := false; linecount := 0; lineout := 0;
      si := 1; sl := 0; lo := false; fio := false; use := false; uselist := nil;
      fn := srcfil; { name the frame so the uses cycle check sees the base }
      mn := nil { no module name on the level-0 frame; putinp/putstrs walk it }
  end;
  readline;
  insymbol;
  modulep(blockbegsys+statbegsys-[casesy]);
  { compile the program }
  outline;
  { release file tracking entries }
  putinp(incstk); putinp(inclst);

  { dispose of levels 0 and 1 }
  putdsp(display[1]);
  putdsp(display[0]);

  { dispose of the pile }
  putpile;

  { remove undeclared ids }
  exitundecl;

  if errfval then writeln(errf, 'Errors in program: ', toterr:1)
  else writeln('Errors in program: ', toterr:1);
  { output error report as required }
  f := true;
  for i := 1 to maxftl do if errtbl[i] > 0 then begin
    if f then begin
      if errfval then begin
        writeln(errf);
        writeln(errf, 'Error numbers in listing:');
        writeln(errf, '-------------------------')
      end else begin
        writeln;
        writeln('Error numbers in listing:');
        writeln('-------------------------')
      end;
      f := false
    end;
    if errfval then write(errf, i:3, ' ', errtbl[i]:3, ' ')
    else write(i:3, ' ', errtbl[i]:3, ' ');
    epl := nil;
    while errltb[i] <> nil do begin ep := errltb[i]; errltb[i] := ep^.next;
      ep^.next := epl; epl := ep
    end;
    ep := epl;
    while ep <> nil do begin
      if errfval then write(errf, ep^.errlin:1)
      else write(ep^.errlin:1);
      ep := ep^.next;
      if ep <> nil then begin
        if errfval then write(errf, ',')
        else write(',')
      end
    end;
    if errfval then begin
      write(errf, ' '); errmsg(errf, i); writeln(errf)
    end else begin
      write(' '); errmsg(output, i); writeln
    end
  end;
  if not f then begin
    if errfval then writeln(errf)
    else writeln
  end;

  if doprtryc then begin { print recyling tracking counts }

    writeln;
    writeln('Recycling tracking counts:');
    writeln;
    writeln('string quants:              ', strcnt:1);
    writeln('constants:                  ', cspcnt:1);
    writeln('structures:                 ', stpcnt:1);
    writeln('identifiers:                ', ctpcnt:1);
    writeln('label counts:               ', lbpcnt:1);
    writeln('file tracking counts:       ', filcnt:1);
    writeln('case entry tracking counts: ', cipcnt:1);
    writeln('tag entry tracking counts:  ', ttpcnt:1);
    writeln('with entry tracking counts: ', wtpcnt:1);
    writeln;

  end;

  if doprtlab then prtlabels; { dump labels}
  if dodmpdsp then prtdsp; { dump display }

  { perform errors for recycling balance }

  if strcnt <> 0 then
     writeln('*** Error: Compiler internal error: string recycle balance: ',
             strcnt:1);
  if cspcnt <> 0 then
     writeln('*** Error: Compiler internal error: constant recycle balance: ',
             cspcnt:1);
  if stpcnt <> 0 then
     writeln('*** Error: Compiler internal error: structure recycle balance: ',
             stpcnt:1);
  if ctpcnt <> 0 then
     writeln('*** Error: Compiler internal error: identifier recycle balance: ',
             ctpcnt:1);
  if lbpcnt <> 0 then
     writeln('*** Error: Compiler internal error: label recycle balance: ',
             lbpcnt:1);
  if filcnt <> 0 then
     writeln('*** Error: Compiler internal error: file recycle balance: ',
             filcnt:1);
  if cipcnt <> 0 then
     writeln('*** Error: Compiler internal error: case recycle balance: ',
             cipcnt:1);
  if ttpcnt <> 0 then
     writeln('*** Error: Compiler internal error: tag recycle balance: ',
             cipcnt:1);
  if wtpcnt <> 0 then
     writeln('*** Error: Compiler internal error: with recycle balance: ',
             wtpcnt:1);

  99:
   if prdopn then close(prd);
   if prropn then begin
      close(prr);
      services.brknam(desfil, p, n, e); { place extension }
      services.maknam(desfil, p, n, 'p6');
      if toterr > 0 then delete(desfil)
   end;
   if errfopn then close(errf);

   { Return number of errors as return code. This does not match any standard,
     because there is no standard, so it might as well be useful. }
   seterr(toterr);

end.
