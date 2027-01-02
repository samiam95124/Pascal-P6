{*******************************************************************************
*                                                                              *
*                         PASCAL-P6 PORTABLE INTERPRETER                       *
*                                                                              *
* LICENSING:                                                                   *
*                                                                              *
* Copyright (c) 1996, 2018, Scott A. Franco                                    *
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
*                           Portable Pascal compiler                           *
*                           ************************                           *
*                                                                              *
*                                 Pascal P5                                    *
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
* Adaption from P4 to P5 by:                                                   *
*                                                                              *
*    Scott A. Moore                                                            *
*    samiam@moorecad.com                                                       *
*                                                                              *
* Note for the implementation.                                                 *
* ===========================                                                  *
* This interpreter is written for the case where all the fundamental types     *
* take one storage unit.                                                       *
*                                                                              *
* In an actual implementation, the handling of the sp pointer has to take      *
* into account the fact that the types may have lengths different from one:    *
* in push and pop operations the sp has to be increased and decreased not      *
* by 1, but by a number depending on the type concerned.                       *
*                                                                              *
* However, where the number of units of storage has been computed by the       *
* compiler, the value must not be corrected, since the lengths of the types    *
* involved have already been taken into account.                               *
*                                                                              *
* P5 errors added:                                                             *
*                                                                              *
* 182 identifier too long                                                      *
* 183 For index variable must be local to this block                           *
* 184 Interprocedure goto does not reference outter block of destination       *
*                                                                              *
* P5 instructions modified:                                                    *
*                                                                              *
* lca'string'       '                                                          *
*                                                                              *
* was changed to                                                               *
*                                                                              *
* lca 'string'''                                                               *
*                                                                              *
* That is, lca has a space before the opening quote, no longer pads to the     *
* right, and represents single quotes with a quote image. pint converts quote  *
* images back to single quotes, and pads out strings to their full length.     *
*                                                                              *
* In addition, the way files work was extensively modified. Original P5 could  *
* not represent files as fully expressed variables, such as within an array    *
* or record, and were effectively treated as constants. To treat them as true  *
* variable accesses, the stacking order of the file in all file subroutines    *
* was changed so that the file is on the bottom. This matches the source       *
* order of the file in write(f, ...) or read(f, ...). Also, the file           *
* operations now leave the file on the stack for the duration of a write or    *
* read, then dump them using a specific new instruction "dmp". This allows     *
* multiparameter writes and reads to be effectively a chain of single          *
* operations using one file reference. Finally, files were tied to the type    *
* ending 'a', because files are now full variable references.                  *
*                                                                              *
* Layout of memory in store:                                                   *
*                                                                              *
*    maxstr ->    ---------------------                                        *
*                 | Stack             |                                        *
*        sp ->    ---------------------                                        *
*                 | Free space        |                                        *
*        np ->    ---------------------                                        *
*                 | Heap              |                                        *
*        gbtop -> ---------------------                                        *
*                 | Globals           |                                        *
*        pctop -> ---------------------                                        *
*                 | Constants         |                                        *
*                 ---------------------                                        *
*                 | Code              |                                        *
*                 ---------------------                                        *
*                                                                              *
* The constants are loaded upside down from the top of memory. The heap grows  *
* down, the stack grows up, and when they cross, it is an overflow error.      *
*                                                                              *
* This is the mach (machine) module. This is a cut down interpreter derived    *
* from pint, whose only job is to interpret the code. It loads from prd in     *
* binary deck form, then interprets the code.                                  *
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

program pmach(input,output,command);

joins parse;   { command line parsing }

uses services, { system services }
     endian,   { endian mode }
     mpb,      { machine parameter block }
     version,  { current version number }
     strings,  { string functions }
     pint_mem, { low level vm access for pint }
     extlink;  { external routine linkages }

label 99;

const

      { ************************************************************************

      Program object sizes and characteristics, sync with pint. These define
      the machine specific characteristics of the target.

      The configurations are as follows:

      type                  #bits 16    #bits 32  #bits 64
      ===========================================================
      integer               16          32        64
      real                  32          64        64
      char                  8           8         8
      boolean               8           8         8
      set                   256         256       256
      pointers              16          32        64
      marks                 16          32        64 (bytes)
      File logical number   8           8         8

      Both endian types are supported. There is no alignment needed, but you
      may wish to use alignment to tune the runtime speed.

      The machine characteristics dependent on byte accessable machines. This
      table is all you should need to adapt to any byte addressable machine.

      }

      { ******************* end of pcom and pint common parameters *********** }

      { internal constants }
      maxdef      = maxstr div 8; { number of definition bits }
      
      maxdigh     = 6;       { number of digits in hex representation of maxstr }
      maxdigd     = 8;       { number of digits in decimal representation of maxstr }
      maxast      = 100;     { maximum size of assert message }
      maxdbf      = 30;      { size of numeric conversion buffer }

      codemax     = maxstr;  { set size of code store to maximum possible }

      maxcstfx = 10000;      { maximum constant fixup in intermediate }
      maxgblfx = 10000;      { maximum global access fixup in intermediate }
      resspc   = 0;          { reserve space in heap (if you want) }

      maxopt   = 33;         { number of options }
      optlen   = 10;         { maximum length of option words }

      { locations of header files after program block mark, each header
        file is two values, a file number and a single character buffer }
      filres     = 2;        { space reserved for file }  
      inputoff   = 0;        { 'input' file address }
      outputoff  = 2;        { 'output' file address }
      prdoff     = 4;        { 'prd' file address }
      prroff     = 6;        { 'prr' file address }
      erroroff   = 8;        { 'error' file address }
      listoff    = 10;       { 'list' file address }
      commandoff = 12;       { 'command' file address }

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

      maxsp       = 125;  { number of predefined procedures/functions }
      maxins      = 255;  { maximum instruction code, 0-255 or byte }
      fillen      = 2000; { maximum length of filenames }
      maxsym      = 20;   { maximum length of symbol/module name }

type

      { define the internally used types }
      pminteger = integer;
      pmreal = real;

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
      mi          = (pi_lodi,    {   0 } pi_ldoi,    {   1 } pi_stri,    {   2 }
                     pi_sroi,    {   3 } pi_lda,     {   4 } pi_lao,     {   5 }
                     pi_stoi,    {   6 } pi_ldcs,    {   7 } pi_cjp,     {   8 }
                     pi_indi,    {   9 } pi_inci,    {  10 } pi_mst,     {  11 }
                     pi_cup,     {  12 } pi_rip,     {  13 } pi_adl,     {  14 }
                     pi_csp,     {  15 } pi_ixa,     {  16 } pi_dvrs,    {  17 }
                     pi_sqrs,    {  18 } pi_brk,     {  19 } pi_lnp,     {  20 }
                     pi_cal,     {  21 } pi_ret,     {  22 } pi_ujp,     {  23 }
                     pi_fjp,     {  24 } pi_xjp,     {  25 } pi_chki,    {  26 }
                     pi_cuv,     {  27 } pi_adi,     {  28 } pi_adr,     {  29 }
                     pi_sbi,     {  30 } pi_sbr,     {  31 } pi_sgs,     {  32 }
                     pi_flt,     {  33 } pi_flo,     {  34 } pi_trc,     {  35 }
                     pi_ngi,     {  36 } pi_ngr,     {  37 } pi_sqi,     {  38 }
                     pi_sqr,     {  39 } pi_abi,     {  40 } pi_abr,     {  41 }
                     pi_notb,    {  42 } pi_and,     {  43 } pi_ior,     {  44 }
                     pi_dif,     {  45 } pi_int,     {  46 } pi_uni,     {  47 }
                     pi_inn,     {  48 } pi_mod,     {  49 } pi_odd,     {  50 }
                     pi_mpi,     {  51 } pi_mpr,     {  52 } pi_dvi,     {  53 }
                     pi_dvr,     {  54 } pi_mov,     {  55 } pi_lca,     {  56 }
                     pi_deci,    {  57 } pi_stp,     {  58 } pi_ordi,    {  59 }
                     pi_chr,     {  60 } pi_ujc,     {  61 } pi_rnd,     {  62 }
                     pi_pck,     {  63 } pi_upk,     {  64 } pi_ldoa,    {  65 }
                     pi_ldor,    {  66 } pi_ldos,    {  67 } pi_sbsu,    {  68 }
                     pi_flos,    {  69 } pi_stra,    {  70 } pi_strr,    {  71 }
                     pi_strs,    {  72 } pi_strb,    {  73 } pi_adsi,    {  74 }
                     pi_sroa,    {  75 } pi_sror,    {  76 } pi_sros,    {  77 }
                     pi_srob,    {  78 } pi_srors,   {  79 } pi_stoa,    {  80 }
                     pi_stor,    {  81 } pi_stos,    {  82 } pi_stob,    {  83 }
                     pi_sbsi,    {  84 } pi_inda,    {  85 } pi_indr,    {  86 }
                     pi_inds,    {  87 } pi_mpsu,    {  88 } pi_adrs,    {  89 }
                     pi_inca,    {  90 } pi_suv,     {  91 } pi_vbs,     {  92 }
                     pi_sbl,     {  93 } pi_mpl,     {  94 } pi_chka,    {  95 }
                     pi_vbe,     {  96 } pi_chks,    {  97 } pi_dvl,     {  98 }
                     pi_mdl,     {  99 } pi_cvbi,    { 100 } pi_ivtx,    { 101 }
                     pi_indrs,    { 102 } pi_adk,     { 103 } pi_sbk,     { 104 }
                     pi_loda,    { 105 } pi_lodr,    { 106 } pi_lods,    { 107 }
                     pi_adsu,    { 108 } pi_flts,    { 109 } pi_rgs,     { 110 }
                     pi_stors,    { 111 } pi_ipj,     { 112 } pi_cip,     { 113 }
                     pi_lpa,     { 114 } pi_cvbx,    { 115 } pi_sbrs,    { 116 }
                     pi_dmp,     { 117 } pi_swp,     { 118 } pi_tjp,     { 119 }
                     pi_lip,     { 120 } pi_mprs,    { 121 } pi_vis,     { 122 }
                     pi_ldci,    { 123 } pi_ldcr,    { 124 } pi_ldcn,    { 125 }
                     pi_ldcb,    { 126 } pi_ldcc,    { 127 } pi_mpk,     { 128 }
                     pi_dvk,     { 129 } pi_retc,    { 130 } pi_mpsi,    { 131 }
                     pi_reta,    { 132 } pi_vip,     { 133 } pi_mdk,     { 134 }
                     pi_lcp,     { 135 } pi_anl,     { 136 } pi_equi,    { 137 }
                     pi_equr,    { 138 } pi_orl,     { 139 } pi_equs,    { 140 }
                     pi_xrl,     { 141 } pi_equm,    { 142 } pi_neqi,    { 143 }
                     pi_neqr,    { 144 } pi_ngl,     { 145 } pi_neqs,    { 146 }
                     pi_abl,     { 147 } pi_neqm,    { 148 } pi_geqi,    { 149 }
                     pi_geqr,    { 150 } pi_eql,     { 151 } pi_geqs,    { 152 }
                     pi_gtl,     { 153 } pi_geqm,    { 154 } pi_grti,    { 155 }
                     pi_grtr,    { 156 } pi_gtk,     { 157 } pi_grts,    { 158 }
                     pi_sxl,     { 159 } pi_grtm,    { 160 } pi_leqi,    { 161 }
                     pi_leqr,    { 162 } pi_zxl,     { 163 } pi_leqs,    { 164 }
                     pi_lti,     { 165 } pi_leqm,    { 166 } pi_lesi,    { 167 }
                     pi_lesr,    { 168 } pi_ltu,     { 169 } pi_less,    { 170 }
                     pi_kti,     { 171 } pi_lesm,    { 172 } pi_chku,    { 173 }
                     pi_mrkl,    { 174 } pi_ckvi,    { 175 } pi_cps,     { 176 }
                     pi_cpc,     { 177 } pi_aps,     { 178 } pi_ldors,    { 179 }
                     pi_strrs,    { 180 } pi_adu,     { 181 } pi_sbu,     { 182 }
                     pi_mpu,     { 183 } pi_dvu,     { 184 } pi_mdu,     { 185 }
                     pi_fltu,    { 186 } pi_cks,     { 187 } pi_cke,     { 188 }
                     pi_inv,     { 189 } pi_ckla,    { 190 } pi_cta,     { 191 }
                     pi_ivti,    { 192 } pi_lodx,    { 193 } pi_ldox,    { 194 }
                     pi_strx,    { 195 } pi_srox,    { 196 } pi_stox,    { 197 }
                     pi_indx,    { 198 } pi_ktu,     { 199 } pi_ltk,     { 200 }
                     pi_fll,     { 201 } pi_flk,     { 202 } pi_lodrs,    { 203 }
                     pi_mkl,     { 204 } pi_noti,    { 205 } pi_xor,     { 206 }
                     pi_bge,     { 207 } pi_ede,     { 208 } pi_mse,     { 209 }
                     pi_apc,     { 210 } pi_cxs,     { 211 } pi_cxc,     { 212 }
                     pi_lft,     { 213 } pi_max,     { 214 } pi_equv,    { 215 }
                     pi_neqv,    { 216 } pi_lesv,    { 217 } pi_grtv,    { 218 }
                     pi_leqv,    { 219 } pi_geqv,    { 220 } pi_vdp,     { 221 }
                     pi_spc,     { 222 } pi_ccs,     { 223 } pi_scp,     { 224 }
                     pi_ldp,     { 225 } pi_vin,     { 226 } pi_vdd,     { 227 }
                     pi_flou,    { 228 } pi_grtu,    { 229 } pi_gequ,    { 230 }
                     pi_lesu,    { 231 } pi_lequ,    { 232 } pi_andu,    { 233 }
                     pi_ioru,    { 234 } pi_stom,    { 235 } pi_rets,    { 236 }
                     pi_retm,    { 237 } pi_ctb,     { 238 } pi_cpp,     { 239 }
                     pi_cpr,     { 240 } pi_lsa,     { 241 } pi_eext,    { 242 }
                     pi_wbs,     { 243 } pi_wbe,     { 244 } pi_sfr,     { 245 }
                     pi_cuf,     { 246 } pi_cif,     { 247 } pi_mpc,     { 248 }
                     pi_cvf,     { 249 } pi_xoru,    { 250 } pi_cpl,     { 251 }
                     pi_sfs,     { 252 } pi_sev,     { 253 } pi_mdc,     { 254 }
                     pi_nrrs,     { 255 }
                     { past the 255 instruction, these instructions don't fit
                       into a single byte. Thus after this, these are pseudo
                       instructions that don't end up as machine instructions. }
                     pi_ltci,    { 256 } pi_ltcr,    { 257 } pi_ltcs,    { 258 }
                     pi_ltcb,    { 259 } pi_ltcc,    { 260 } pi_ltcx,    { 261 }
                     pi_lto,     { 262 } pi_lsp      { 263 }
                    );

      beta        = packed array[1..25] of char; (*error message*)
      ibyte       = byte; { 8-bit byte }
      bytfil      = packed file of byte; { untyped file of bytes }
      charptr     = ^char; { pointer to character }
      filnam      = packed array [1..fillen] of char; { filename strings }
      { VAR reference block }
      varptr       = ^varblk;
      varblk       = record 
                       next: varptr; { next entry }
                       s, e: address { start and end address of block }
                     end;
      { with reference block }
      wthptr       = ^wthblk;
      wthblk       = record
                       next: wthptr; { next entry }
                       b: address    { address of block }
                     end;
      symnam      = packed array [1..maxsym] of char; { symbol/module name }
      filext      = packed array [1..4] of char; { filename extension }
      optinx      = 1..optlen;
      optstr      = packed array [optinx] of char;

var   pc          : address;   (*program address register*)
      pctop       : address;   { top of code store }
      gbtop       : address;   { top of globals, size of globals }
      op : instyp; p : lvltyp; q : address;  (*instruction register*)
      q1,q2: address; { extra parameters }
      store       : packed array [0..maxstr] of ibyte; { complete program storage }
      storedef    : packed array [0..maxdef] of ibyte; { defined bits }
      sdi         : 0..maxdef; { index for that }
      mp,sp,np,ep : address;  (* address registers *)
      expadr      : address; { exception address of exception handler starts }
      expstk      : address; { exception address of sp at handlers }
      expmrk      : address; { exception address of mp at handlers }
      (*mp  points to beginning of a data segment
        sp  points to top of the stack
        ep  points to the maximum extent of the stack
        np  points to top of the dynamically allocated area*)
      bitmsk      : packed array [0..7] of ibyte; { bits in byte }
      
      { check flags: these turn on runtime checks }
      dochkovf: boolean; { check arithmetic overflow }

      { debug flags: turn these on for various dumps and traces }
      dosrclin: boolean; { add source line sets to code }
      dorecycl: boolean; { obey heap space recycle requests }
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

      { unused (here) flags }
      dodmplab: boolean; { dump label definitions }
      dodebug:  boolean; { start up debug on entry }
      dodbgflt: boolean; { enter debug on fault }
      dodbgsrc: boolean; { do source file debugging }
      dodckout: boolean; { do output code deck }
      dochkvbk: boolean; { do check VAR blocks }
      doechlin: boolean; { do echo command line for testing (unused) }
      windows: boolean; { use Windows calling convention }
      arm64_sysv: boolean; { use the AAPCS64 (ARM64) calling convention }
      
      iso7185: boolean; { iso7185 standard flag }
      flipend: boolean; { endian mode is opposing }
      
      prd,prr     : text; (*prd for read only, prr for write only *)

      srclin      : integer; { current source line executing }
      stopins     : boolean; { stop instruction executed }

      { general (temp) binary file holders }
      bfiltable   : array [1..maxfil] of bytfil;
      { file buffer full status }
      filbuff     : array [1..maxfil] of boolean;
      { file name has been assigned }
      filanamtab  : array [1..maxfil] of boolean;
      varlst      : varptr; { active var block pushdown stack }
      varfre      : varptr; { free var block entries }
      wthlst      : wthptr; { active with block pushdown stack }
      wthcnt      : integer; { number of outstanding with levels }
      wthfre      : wthptr; { free with block entries }
      maxpow10    : integer; { maximum power of 10 }
      decdig      : integer; { digits in unsigned decimal }
      maxpow16    : integer; { maximum power of 16 }
      hexdig      : integer; { digits in unsigned hex }
      maxpow8     : integer; { maximum power of 8 }
      octdig      : integer; { digits in unsigned octal }
      maxpow2     : integer; { maximum power of 2 }
      bindig      : integer; { digits in unsigned binary }
      extvecbase  : integer; { base of external vectors }
      stpaddr     : address; { address of the loader prelude stp }
      exitcode    : integer; { exit code for program }
      breakflag   : boolean; { user break signaled }
      prdval      : boolean; { input source file parsed }
      prrval      : boolean; { output source file parsed }
      
      i           : integer;
      bai         : integer;
      oi          : 1..maxopt;

      cmdhan      : parse.parhan;                    { parse handle for command line }
      option      : array [1..maxopt] of boolean;    { option array }
      options     : array [1..maxopt] of boolean;    { option was set array }
      opts        : array [1..maxopt] of optstr;     { short option names }
      optsl       : array [1..maxopt] of optstr;     { long option names }
      srcfil(fillen): string;                        { source filename }
      desfil(fillen): string;                        { destination filename }
      fnp(fillen), fnn(fillen), fne(fillen): string;  { filename components }

(*--------------------------------------------------------------------*)

procedure wrtnum(var tf: text; v: integer; r: integer; f: integer; lz: boolean);
const digmax = 64; { maximum total digits }
var p,i,x,d,t,n: integer; sgn: boolean;
    digits: packed array [1..digmax] of char;
function digit(d: integer): char;
var c: char;
begin
  if d < 10 then c := chr(d+ord('0'))
  else c := chr(d-10+ord('A'));
  digit := c
end;
begin sgn := false;
   if (r = 10) and (v < 0) then begin sgn := true; v := -v; lz := false end;
   if r = 16 then n := hexdig
   else if r = 10 then n := decdig
   else if r = 8 then n := octdig
   else n := bindig;
   for i := 1 to digmax do digits[i] := '0';
   { adjust signed radix }
   if (r = 16) and (v < 0) then begin
     v := v+1+maxint; { convert number to 31 bit unsigned }
     t := v div maxpow16+8; { extract high digit w/sign }
     digits[hexdig] := digit(t); { place high digit }
     v := v mod maxpow16; { remove digit }
     n := hexdig-1 { set number of digits-1 }
   end else if (r = 8) and (v < 0) then begin
     v := v+1+maxint; { convert number to 31 bit unsigned }
     if (bindig mod 3) = 2 then { top is either 2 bits or 1 }
       t := v div maxpow8+4 { extract high digit w/sign }
     else t := 1; { it is sign }
     digits[octdig] := digit(t); { place high digit }
     v := v mod maxpow8; { remove digit }
     n := octdig-1 { set number of digits-1 }
   end else if (r = 2) and (v < 0) then begin
     v := v+1+maxint; { convert number to 31 bit unsigned }
     digits[bindig] := '1'; { place high digit (sign) }
     n := bindig-1 { set number of digits-1 }
   end;
   p := 1;
   for i := 1 to n do begin
      d := v div p mod r; { extract digit }
      digits[i] := digit(d); { place }
      if i < n then p := p*r
   end;
   i := digmax; 
   while (digits[i] = '0') and (i > 1) do i := i-1; { find sig digits }
   if sgn then begin digits[i+1] := '-'; i := i+1 end;
   if not lz then for x := digmax downto i+1 do digits[x] := ' '; 
   if i > f then f := i;
   if f > digmax then begin 
     for i := 1 to f-8 do if lz then write(tf, '0') else write(tf, ' '); 
     f := digmax 
   end;
   { print result }
   for i := f downto 1 do write(tf, digits[i])
end;

procedure wrthex(var tf: text; v: integer; f: integer; lz: boolean);
begin
  wrtnum(tf, v, 16, f, lz)
end;

{ print hex full word with leading zeros for diagnostics }
procedure prthex(v: integer);
begin
  wrthex(output, v, maxdigh, true)
end;

procedure dmpmem(s, e: address);
var c: integer;
begin
    c := 0;
    while s <= e do begin
        if c = 0 then begin wrtnum(output, s, 16, 8, true); write(': ') end;
        wrtnum(output, store[s], 16, 2, true); write(' '); c := c+1; s := s+1;
        if c = 16 then begin writeln; c := 0 end
    end;
    if c <> 0 then writeln;
    writeln
end;

{ Low level error check and handling }

procedure errors(a: address; l: address);
begin writeln; write('*** Runtime error'); 
      if srclin > 0 then write(' [', srclin:1, ']');
      write(': ');
      if l > maxast then l := maxast;
      while l > 0 do begin write(chr(store[a])); a := a+1; l := l-1 end;
      goto 99
end;(*errori*)

{ Error handling:

  To throw a standard exception, errore() is used. To bypass the interceptable
  exceptions and directly print, use errorv().
 
}

{ throw an exception by vector }
override procedure errore(ei: integer); forward;
procedure sinins; forward;

{ handle exception vector }
procedure errorv(ea: address);
begin writeln; write('*** Runtime error');
  if srclin > 0 then write(' [', srclin:1, ']');
  write(': ');
  case ea of
  
    { Exceptions that can be intercepted }
    ValueOutOfRange:                    writeln('Value out of range');
    ArrayLengthMatch:                   writeln('Array length match');
    CaseValueNotFound:                  writeln('Case value not found');
    ZeroDivide:                         writeln('Zero divide');
    InvalidOperand:                     writeln('Invalid operand');
    NilPointerDereference:              writeln('Nil pointer dereference');
    RealOverflow:                       writeln('Real overflow');
    RealUnderflow:                      writeln('Real underflow');
    RealProcessingFault:                writeln('Real processing fault');
    TagValueNotActive:                  writeln('Tag value not active');
    TooManyFiles:                       writeln('Too many files');
    FileIsOpen:                         writeln('File is open');
    FileAlreadyNamed:                   writeln('File already named');
    FileNotOpen:                        writeln('File not open');
    FileModeIncorrect:                  writeln('File mode incorrect');
    InvalidFieldSpecification:          writeln('Invalid field specification');
    InvalidRealNumber:                  writeln('Invalid real number');
    InvalidFractionSpecification:       writeln('Invalid fraction specification');
    InvalidIntegerFormat:               writeln('Invalid integer format');
    IntegerValueOverflow:               writeln('Integer value overflow');
    InvalidRealFormat:                  writeln('Invalid real format');
    EndOfFile:                          writeln('End of file');
    InvalidFilePosition:                writeln('Invalid file position');
    FilenameTooLong:                    writeln('Filename too long');
    FileOpenFail:                       writeln('File open fail');
    FileSIzeFail:                       writeln('File size fail');
    FileCloseFail:                      writeln('File close fail');
    FileReadFail:                       writeln('File read fail');
    FileWriteFail:                      writeln('File write fail');
    FilePositionFail:                   writeln('File position fail');
    FileDeleteFail:                     writeln('File delete fail');
    FileNameChangeFail:                 writeln('File name change fail');
    SpaceAllocateFail:                  writeln('Space allocate fail');
    SpaceReleaseFail:                   writeln('Space release fail');
    SpaceAllocateNegative:              writeln('Space allocate negative');
    CannotPerformSpecial:               writeln('Cannot perform special');
    CommandLineTooLong:                 writeln('Command line too long');
    ReadPastEOF:                        writeln('Read past eof');
    FileTransferLengthZero:             writeln('File transfer length zero');
    FileSizeTooLarge:                   writeln('File size too large');
    FilenameEmpty:                      writeln('Filename empty');
    CannotOpenStandard:                 writeln('Cannot open standard');
    TooManyTemporaryFiles:              writeln('Too many temporary files');
    InputBufferOverflow:                writeln('Input buffer overflow');
    TooManyThreads:                     writeln('Too many threads');
    CannotStartThread:                  writeln('Cannot start thread');
    InvalidThreadHandle:                writeln('Invalid thread handle');
    CannotStopThread:                   writeln('Cannot stop thread');
    TooManyIntertaskLocks:              writeln('Too many inter task locks');
    InvalidLockHandle:                  writeln('Invalid lock handle');
    LockSequenceFail:                   writeln('Lock sequence fail');
    TooManySignals:                     writeln('Too many signals');
    CannotCreateSignal:                 writeln('Cannot create signal');
    InvalidSignalHandle:                writeln('Invalid signal handle');
    CannotDeleteSignal:                 writeln('Cannot delete signal');
    CannotSendSignal:                   writeln('Cannot send signal');
    WaitForSignalFail:                  writeln('Wait for signal fail');
    FieldNotBlank:                      writeln('Field not blank');
    ReadOnWriteOnlyFile:                writeln('Read on write only file');              
    WriteOnReadOnlyFile:                writeln('Write on read only file');              
    FileBufferVariableUndefined:        writeln('File buffer variable undefined');      
    NondecimalRadixOfNegative:          writeln('Nondecimal radix of negative');        
    InvalidArgumentToLn:                writeln('Invalid argument to ln');              
    InvalidArgumentToSqrt:              writeln('Invalid argument to sqrt');            
    CannotResetOrRewriteStandardFile:   writeln('Cannot reset or rewrite standard file'); 
    CannotResetWriteOnlyFile:           writeln('Cannot reset write only file');         
    CannotRewriteReadOnlyFile :         writeln('Cannot rewrite read only file');        
    SetElementOutOfRange:               writeln('Set element out of range');             
    RealArgumentTooLarge:               writeln('Real argument too large');             
    BooleanOperatorOfNegative:          writeln('Boolean operator of negative');        
    InvalidDivisorToMod:                writeln('Invalid divisor to mod');              
    PackElementsOutOfBounds:            writeln('Pack elements out of bounds');          
    UnpackElementsOutOfBounds:          writeln('Unpack elements out of bounds');
    CannotResetClosedTempFile:          writeln('Cannot reset closed temp file');       
    ReadCharacterMismatch:              writeln('Read character mismatch'); 
                      
    { Exceptions that can't be intercepted }
    UndefinedLocationAccess:            writeln('Undefined location access');
    FunctionNotImplemented:             writeln('Function not implemented');
    InvalidInISO7185Mode:               writeln('Invalid in ISO 7185 mode');              
    HeapFormatInvalid:                  writeln('Heap format invalid');                 
    DisposeOfUninitalizedPointer:       writeln('Dispose of uninitalized pointer');      
    DisposeOfNilPointer:                writeln('Dispose of nil pointer');               
    BadPointerValue:                    writeln('Bad pointer value');                   
    BlockAlreadyFreed:                  writeln('Block already freed');                 
    InvalidStandardProcedureOrFunction: writeln('Invalid standard procedure or function');
    InvalidInstruction:                 writeln('Invalid instruction');                
    NewDisposeTagsMismatch:             writeln('New dispose tags mismatch');            
    PCOutOfRange:                       writeln('Pc out of range');                      
    StoreOverflow:                      writeln('Store overflow');                    
    StackBalance:                       writeln('Stack balance');                     
    SetInclusion:                       writeln('Set inclusion');                     
    UninitializedPointer:               writeln('Uninitialized pointer');             
    DereferenceOfNilPointer:            writeln('Dereference of nil pointer');          
    PointerUsedAfterDispose:            writeln('Pointer used after dispose');          
    VariantNotActive:                   writeln('Variant not active');                 
    InvalidCase:                        writeln('Invalid case');                      
    SystemError:                        writeln('System error');                      
    ChangeToAllocatedTagfield:          writeln('Change to allocated tag field');  
    UnhandledException:                 writeln('Unhandled exception');   
    ProgramCodeAssertion:               writeln('Program code assertion');
    VarListEmpty:                       writeln('VAR block list empty');
    ChangeToVarReferencedVariant:       writeln('Change to VAR referenced variant');
    DisposeOfVarReferencedBlock:        writeln('Dispose of VAR referenced block');
    VarReferencedFileBufferModified:    writeln('VAR referenced file buffer modified');
    ContainerMismatch:                  writeln('Container length(s) do not match');
    InvalidContainerLevel:              writeln('InvalidContainerLevel');
    DisposeOfWithReferencedBlock:       writeln('Dispose of with referenced block');
    WithBaseListEmpty:                  writeln('With base list empty');
    ExternalsNotEnabled:                writeln('Externals not enabled');
  end;
  goto 99
end;

procedure errorm(ea: address);
begin 
  { check is a standard exception }
  if (ea-pctop >= exceptionbase) and 
     (ea-pctop <= exceptiontop) then errorv(ea-pctop)
  else errorv(UnhandledException)
end;

{ get bit from defined array }

function getdef(a: address): boolean;

var b: ibyte;
    r: boolean;

begin

  if dochkdef then begin

    b := storedef[a div 8]; { get byte }
    r := odd(b div bitmsk[a mod 8])

  end else r := true; { always set defined }

  getdef := r

end;

{ put bit to defined array }

procedure putdef(a: address; b: boolean);

var sb: ibyte;
    r:  boolean;

begin

  if dochkdef then begin

    sb := storedef[a div 8]; { get byte }
    { test bit as is }
    r := odd(sb div bitmsk[a mod 8]);
    if r <> b then begin

      if b then sb := sb+bitmsk[a mod 8]
      else sb := sb-bitmsk[a mod 8];
      storedef[a div 8] := sb

    end

  end

end;

procedure chkdef(a: address);
begin
   if dochkdef then if not getdef(a) then errorv(UndefinedLocationAccess)
end;

(*-------------------------------------------------------------------------*)

                        { Boolean integer emulation }

  { Boolean emulation can be remapped directly to operators for performance
    reasons, but is typically left alone. The results are the same. }
  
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

(*-------------------------------------------------------------------------*)

                        { Cardinal support }

  { Cardinals are held in the store, and on the stack, as the integer of the
    same pattern. These routines convert between that integer and the
    cardinal, so that the cardinal operators can be carried out with the
    cardinal arithmetic of the host. Where the target integer is smaller than
    that of the host, the pattern is that of the target size. }

(*-------------------------------------------------------------------------*)

function i2u(i: integer): cardinal;
var r: record case boolean of
         true:  (i: integer);
         false: (c: cardinal)
       end;
begin
  if pmmaxint = maxint then begin r.i := i; i2u := r.c end
  else if i < 0 then begin i := i+pmmaxint; i := i+pmmaxint; i2u := i+2 end
  else i2u := i
end;

function u2i(c: cardinal): integer;
var r: record case boolean of
         true:  (i: integer);
         false: (c: cardinal)
       end;
    i: integer;
begin
  if pmmaxint = maxint then begin r.c := c; u2i := r.i end
  else if c > pmmaxint then begin
    c := c-pmmaxint; i := c; i := i-pmmaxint; u2i := i-2
  end else u2i := c
end;

{ find maximum cardinal }
function umax: cardinal;
begin umax := i2u(-1) end;

{ add cardinals, overflow is flagged and the result wraps }
procedure uadd(a, b: cardinal; var r: cardinal; var ovf: boolean);
begin
  ovf := b > umax-a;
  if ovf then r := b-(umax-a)-1 else r := a+b
end;

{ subtract cardinals, overflow is flagged and the result wraps }
procedure usub(a, b: cardinal; var r: cardinal; var ovf: boolean);
begin
  ovf := b > a;
  if ovf then r := umax-(b-a)+1 else r := a-b
end;

function uand(a, b: cardinal): cardinal;
var r, p: cardinal;
begin
  r := 0; p := 1;
  while (a <> 0) and (b <> 0) do begin
    if odd(a) and odd(b) then r := r+p;
    a := a div 2; b := b div 2;
    if (a <> 0) and (b <> 0) then p := p*2
  end;
  uand := r
end;

function uor(a, b: cardinal): cardinal;
var r, p: cardinal;
begin
  r := 0; p := 1;
  while (a <> 0) or (b <> 0) do begin
    if odd(a) or odd(b) then r := r+p;
    a := a div 2; b := b div 2;
    if (a <> 0) or (b <> 0) then p := p*2
  end;
  uor := r
end;

function uxor(a, b: cardinal): cardinal;
var r, p: cardinal;
begin
  r := 0; p := 1;
  while (a <> 0) or (b <> 0) do begin
    if odd(a) <> odd(b) then r := r+p;
    a := a div 2; b := b div 2;
    if (a <> 0) or (b <> 0) then p := p*2
  end;
  uxor := r
end;

{ End of language extension routines }

(*--------------------------------------------------------------------*)

{ The external assigns read a filename off the command line. The original name
  of the header file is also passed in, and can be used to process. However,
  this implementation ignores them and just reads the names in order off the
  command line (as provided for in Annex C of the Pascaline standard).
  
  The processing of command line filenames does not exclude the use of the
  command file. The command file simply starts reading after all filename
  parameters have been removed.
}

procedure assignexternaltext(var f: text; var fn: filnam);
var fne: filnam; i: integer;
begin
  refer(fn); { unused }
  for i := 1 to fillen do fne[i] := ' ';
  { skip leading spaces }
  while not parse.endlin(cmdhan) and not parse.endfil(cmdhan) and
        (parse.chkchr(cmdhan) = ' ') do parse.getchr(cmdhan);
  i := 1;
  while not parse.endlin(cmdhan) and not parse.endfil(cmdhan) and
        (parse.chkchr(cmdhan) <> ' ') do begin
    if i = fillen then errorv(FilenameTooLong);
    fne[i] := parse.chkchr(cmdhan);
    parse.getchr(cmdhan);
    i := i+1
  end;
  if fne[1] = ' ' then errorv(FileNameEmpty);
  assign(f, fne) { assign to that }
end;

procedure assignexternalbin(var f: bytfil; var fn: filnam);
var fne: filnam; i: integer;
begin
  refer(fn); { unused }
  for i := 1 to fillen do fne[i] := ' ';
  { skip leading spaces }
  while not parse.endlin(cmdhan) and not parse.endfil(cmdhan) and
        (parse.chkchr(cmdhan) = ' ') do parse.getchr(cmdhan);
  i := 1;
  while not parse.endlin(cmdhan) and not parse.endfil(cmdhan) and
        (parse.chkchr(cmdhan) <> ' ') do begin
    if i = fillen then errorv(FileNameTooLong);
    fne[i] := parse.chkchr(cmdhan);
    parse.getchr(cmdhan);
    i := i+1
  end;
  if fne[1] = ' ' then errorv(FileNameEmpty);
  assign(f, fne) { assign to that }
end;

(*--------------------------------------------------------------------*)

{ Accessor functions

  These translate store variables to internal, and convert to and from store RAM
  formats.

  The acessors are fairly machine independent, they rely here on the machine
  being byte addressable. The endian format is inherent to the machine.

  The exception are the get/put int8,16,32,64 and 128 bit routines, which are
  dependent on the endian mode of the machine.

}

{ check running on a little endian processor }

function litend: boolean;

var r: record case boolean of

         true: (i: integer);
         false: (b: ibyte);

       end;

begin

   r.i := 1;
   litend := r.b <> 0

end;

override function getint(a: address): integer;

var r: record case boolean of

          true:  (i: integer);
          false: (b: packed array [1..intsize] of ibyte);

       end;
    i: 1..intsize;

begin
   if dochkdef then chkdef(a);
   if flipend then for i := intsize downto 1 do r.b[i] := store[a+(intsize-i)]
   else for i := 1 to intsize do r.b[i] := store[a+i-1];

   getint := r.i
end;

override procedure putint(a: address; x: integer);

var r: record case boolean of

          true:  (i: integer);
          false: (b: packed array [1..intsize] of ibyte);

       end;
    i: 1..intsize;

begin

   r.i := x;
   if flipend then for i := intsize downto 1 do
     begin store[a+(intsize-i)] := r.b[i]; putdef(a+(intsize-i), true) end
   else for i := 1 to intsize do
     begin store[a+i-1] := r.b[i]; putdef(a+i-1, true) end

end;

override function getrel(a: address): real;

var r: record case boolean of

          true:  (r: real);
          false: (b: packed array [1..realsize] of ibyte);

       end;
    i: 1..realsize;

begin

   if dochkdef then chkdef(a);
   if flipend then for i := realsize downto 1 do r.b[i] := store[a+(realsize-i)]
   else for i := 1 to realsize do r.b[i] := store[a+i-1];
   getrel := r.r

end;

override procedure putrel(a: address; f: real);

var r: record case boolean of

          true:  (r: real);
          false: (b: packed array [1..realsize] of ibyte);

       end;
    i: 1..realsize;

begin

   r.r := f;
   if flipend then for i := realsize downto 1 do
     begin store[a+(realsize-i)] := r.b[i]; putdef(a+(realsize-i), true) end
   else for i := 1 to realsize do
     begin store[a+i-1] := r.b[i]; putdef(a+i-1, true) end

end;

override function getbol(a: address): boolean;

var b: boolean;

begin

   if dochkdef then chkdef(a);
   if store[a] = 0 then b := false else b := true;
   getbol := b

end;

override procedure putbol(a: address; b: boolean);

begin

   store[a] := ord(b); putdef(a, true)

end;

override procedure getset(a: address; var s: settype);

var r: record case boolean of

          true:  (s: settype);
          false: (b: packed array [1..setsize] of ibyte);

       end;
    i: 1..setsize;

begin

   if dochkdef then chkdef(a);
   for i := 1 to setsize do r.b[i] := store[a+i-1];
   s := r.s

end;

override procedure putset(a: address; s: settype);

var r: record case boolean of

          true:  (s: settype);
          false: (b: packed array [1..setsize] of ibyte);

       end;
    i: 1..setsize;

begin

   r.s := s;
   for i := 1 to setsize do
     begin store[a+i-1] := r.b[i]; putdef(a+i-1, true) end

end;

override function getchr(a: address): char;

begin

   if dochkdef then chkdef(a);
   getchr := chr(store[a])

end;

override procedure putchr(a: address; c: char);

begin

   store[a] := ord(c); putdef(a, true)

end;

override function getbyt(a: address): ibyte;

begin

   if dochkdef then chkdef(a);
   getbyt := store[a]

end;

override procedure putbyt(a: address; b: ibyte);

begin

   store[a] := b; putdef(a, true)

end;

override function getadr(a: address): address;

var r: record case boolean of

          true:  (a: integer{address});
          false: (b: packed array [1..adrsize] of ibyte);

       end;
    i: 1..adrsize;

begin

   if dochkdef then chkdef(a);
   if flipend then for i := adrsize downto 1 do r.b[i] := store[a+(adrsize-i)]
   else for i := 1 to adrsize do r.b[i] := store[a+i-1];

   getadr := r.a

end;

override procedure putadr(a: address; ad: address);

var r: record case boolean of

          true:  (a: integer{address});
          false: (b: packed array [1..adrsize] of ibyte);

       end;
    i: 1..adrsize;

begin

   r.a := ad;
   if flipend then for i := adrsize downto 1 do
     begin store[a+(adrsize-i)] := r.b[i]; putdef(a+(adrsize-i), true) end
   else for i := 1 to adrsize do
     begin store[a+i-1] := r.b[i]; putdef(a+i-1, true) end
     
end;

{ Swap pointer on top with second on stack. The size of the second is given. }

procedure swpstk(l: address);

var sb: packed array [1..maxsize] of ibyte;
    p:  address;
    i:  1..maxsize;

begin

   { get the top pointer }
   p := getadr(sp);
   { load up the second on stack }
   for i := 1 to l do sb[i] := store[sp+adrsize+i-1];
   putadr(sp+l, p); { place pointer at bottom }
   for i := 1 to l do begin 
     store[sp+i-1] := sb[i]; { place second as new top }
     putdef(sp+i-1, true)
   end

end;

{ end of accessor functions }

(*--------------------------------------------------------------------*)

{ Push/pop

  These routines handle both the data type, and their lengths on the stack.

}

{ The long integer and long cardinal are two words in store, the low word
  first. They are calculated in the long types of the host. }

{ find the number of values of a word }
function lngwrd: lcardinal;
var k: lcardinal;
begin k := umax; lngwrd := k+1 end;

{ find maximum long cardinal }
function lcdmax: lcardinal;
begin lcdmax := (lngwrd-1)*lngwrd+(lngwrd-1) end;

{ find maximum long integer }
function lngmax: linteger;
var k: lcardinal;
begin k := (lngwrd div 2-1)*lngwrd+(lngwrd-1); lngmax := k end;

{ get long cardinal from store }
function getlcd(a: address): lcardinal;
var k: lcardinal;
begin k := i2u(getint(a+intsize)); getlcd := k*lngwrd+i2u(getint(a)) end;

{ put long cardinal to store }
procedure putlcd(a: address; k: lcardinal);
var lo, hi: cardinal;
begin
  lo := k mod lngwrd; hi := k div lngwrd;
  putint(a, u2i(lo)); putint(a+intsize, u2i(hi))
end;

{ get long integer from store }
function getlng(a: address): linteger;
var k: lcardinal; l: linteger;
begin
  if getint(a+intsize) >= 0 then begin k := getlcd(a); getlng := k end
  else begin
    { negative: found from the not of it, which is not }
    k := umax-i2u(getint(a+intsize));
    k := k*lngwrd+(umax-i2u(getint(a)));
    l := k; getlng := -l-1
  end
end;

{ put long integer to store }
procedure putlng(a: address; l: linteger);
var k: lcardinal; lo, hi: cardinal;
begin
  if l >= 0 then begin k := l; putlcd(a, k) end
  else begin
    { negative: placed as the not of the not of it }
    l := -(l+1); k := l; lo := k mod lngwrd; hi := k div lngwrd;
    putint(a, u2i(umax-lo)); putint(a+intsize, u2i(umax-hi))
  end
end;

{ check long integer is not the most negative pattern, which has no
  positive }
procedure lngchk(l: linteger);
begin if l < -lngmax then errore(IntegerValueOverflow) end;

{ add, subtract and multiply long integers, with overflow check }
function lngadd(a, b: linteger): linteger;
begin
  if b > 0 then begin if a > lngmax-b then errore(IntegerValueOverflow) end
  else if b < 0 then
    begin if a < -lngmax-b then errore(IntegerValueOverflow) end;
  lngadd := a+b
end;

function lngsub(a, b: linteger): linteger;
begin
  if b < 0 then begin if a > lngmax+b then errore(IntegerValueOverflow) end
  else if b > 0 then
    begin if a < -lngmax+b then errore(IntegerValueOverflow) end;
  lngsub := a-b
end;

function lngmul(a, b: linteger): linteger;
begin
  lngchk(a); lngchk(b);
  if (a <> 0) and (b <> 0) then
    if abs(a) > lngmax div abs(b) then errore(IntegerValueOverflow);
  lngmul := a*b
end;

{ The sreal is four bytes in store, and is a real on the stack. These get it
  from store widened to real, and put it narrowed from real. }
function getsrl(a: address): real;
var r: record case boolean of
          true:  (r: sreal);
          false: (b: packed array [1..srealsize] of ibyte);
       end;
    i: 1..srealsize;
begin
   if dochkdef then chkdef(a);
   if flipend then
     for i := srealsize downto 1 do r.b[i] := store[a+(srealsize-i)]
   else for i := 1 to srealsize do r.b[i] := store[a+i-1];
   getsrl := r.r
end;

procedure putsrl(a: address; f: real);
var r: record case boolean of
          true:  (r: sreal);
          false: (b: packed array [1..srealsize] of ibyte);
       end;
    i: 1..srealsize;
begin
   r.r := f;
   if flipend then for i := srealsize downto 1 do
     begin store[a+(srealsize-i)] := r.b[i]; putdef(a+(srealsize-i), true) end
   else for i := 1 to srealsize do
     begin store[a+i-1] := r.b[i]; putdef(a+i-1, true) end
end;

{ round real to the value an sreal holds }
function rndsrl(f: real): real;
var s: sreal;
begin s := f; rndsrl := s end;

{ convert integer to the value an sreal holds }
function fltsrl(i: integer): real;
var s: sreal;
begin s := i; fltsrl := s end;

procedure popint(var i: integer); begin i := getint(sp); sp := sp+intsize end;
procedure pshint(i: integer); begin sp := sp-intsize; putint(sp, i) end;
procedure poprel(var r: real); begin r := getrel(sp); sp := sp+realsize end;
procedure pshrel(r: real); begin sp := sp-realsize; putrel(sp, r) end;
procedure popset(var s: settype); begin getset(sp, s); sp := sp+setsize end;
procedure pshset(s: settype); begin sp := sp-setsize; putset(sp, s) end;
procedure popadr(var a: address); begin a := getadr(sp); sp := sp+adrsize end;
procedure pshadr(a: address); begin sp := sp-adrsize; putadr(sp, a) end;

{ throw an exception by vector }
override procedure errore(ei: integer);
var ad: address;
begin
  if expadr = 0 then errorm(pctop+ei); { no surrounding frame, throw system }
  mp := expmrk; sp := expstk; pc := expadr; popadr(ad); pshadr(pctop+ei); 
  ep := getadr(mp+market) { get the mark ep }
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
  if (flc mod algn) <> 0 then begin
    l := flc+1;
    flc := l - algn  +  (algn-l) mod algn
  end
end (*align*);

{ clear filename string }

procedure clrfn(var fn: filnam);
var i: 1..fillen;
begin
  for i := 1 to fillen do fn[i] := ' '
end;

(*--------------------------------------------------------------------*)

{ load code file }

procedure load;

   var  ad, ad2: address;
        i, l, cs, csc, b: integer;
        c: char;

   procedure errorl; (*error in loading*)
   begin writeln;
      writeln('*** Invalid code deck');
      goto 99
   end; (*errorl*)

   procedure readhex(var v: integer; d: integer);
   var i: integer; c: char;
   begin v:= 0;
     for i := 1 to d do begin
       if eof(prd) or eoln(prd) then errorl;
       read(prd, c); if not (c in ['0'..'9', 'A'..'F']) then errorl;
       if c in ['0'..'9'] then v:= v*16+ord(c)-ord('0')
       else v := v*16+ord(c)-ord('A')+10
     end
   end;
       
begin (*load*)
  ad := 0; l := 1;
  while not eof(prd) and (l > 0) do begin
    read(prd, c); if c <> ':' then errorl;
    readhex(l, 2); readhex(i, 16); ad2 := i; 
    if (ad <> ad2) and (l > 0) then errorl;
    cs := 0; 
    for i := 1 to l do 
      begin readhex(b, 2); putbyt(ad, b); cs := (cs+b) mod 256; ad := ad+1 end;
    readhex(csc, 2); if cs <> csc then errorl;
    readln(prd)
  end;
  pctop := ad
end; (*load*)

(*------------------------------------------------------------------------*)

{ runtime handlers }

procedure varenter(s, e: address);
var vp: varptr;
begin
  if varfre <> nil then begin vp := varfre; varfre := vp^.next end
  else new(vp);
  vp^.s := s; vp^.e := e; vp^.next := varlst; varlst := vp
end;

procedure varexit;
var vp: varptr;
begin
  if varlst = nil then errorv(VarListEmpty);
  vp := varlst; varlst := vp^.next; vp^.next := varfre; varfre := vp
end;

function varinc(s, e: address): boolean;
var vp: varptr; f: boolean;
begin
  vp := varlst; f := false;
  while (vp <> nil) and not f do begin
    f := (vp^.s >= s) and (vp^.e <= e);
    vp := vp^.next 
  end;
  
  varinc := f
end;

procedure withenter(b: address);
var wp: wthptr;
begin
  if wthfre <> nil then begin wp := wthfre; wthfre := wp^.next end
  else new(wp);
  wp^.b := b; wp^.next := wthlst; wthlst := wp;
  wthcnt := wthcnt+1
end;

procedure withexit;
var wp: wthptr;
begin
  if wthlst = nil then errorv(WithBaseListEmpty);
  wp := wthlst; wthlst := wp^.next; wp^.next := wthfre; wthfre := wp;
  wthcnt := wthcnt-1
end;

function withsch(b: address): boolean;
var wp: wthptr; f: boolean;
begin
  wp := wthlst; f := false;
  while (wp <> nil) and not f do begin
    f := wp^.b = b;
    wp := wp^.next
  end;
  withsch := f
end;

procedure compare(var b: boolean; var a1, a2: address);
(*comparing is only correct if result by comparing integers will be*)
var i: integer;
begin
  i := 0; b := true;
  while b and (i<q) do begin
    chkdef(a1+i); chkdef(a2+i);
    if store[a1+i] = store[a2+i] then i := i+1
    else b := false
  end;
  if i = q then i := i-1; { point at last location }
  a1 := a1+i; a2 := a2+i
end; (*compare*)

override procedure valfil(fa: address); { attach file to file entry }
var i,ff: integer;
begin
   if store[fa] = 0 then begin { no file }
     if fa = pctop+inputoff then begin
       { a hosting flavor may redirect the standard files }
       if vmstdin <> 0 then ff := vmstdin else ff := inputfn
     end else if fa = pctop+outputoff then begin
       if vmstdout <> 0 then ff := vmstdout else ff := outputfn
     end
     else if fa = pctop+prdoff then ff := prdfn
     else if fa = pctop+prroff then ff := prrfn
     else if fa = pctop+erroroff then ff := errorfn
     else if fa = pctop+listoff then ff := listfn
     else if fa = pctop+commandoff then ff := commandfn
     else begin
       i := commandfn+1; { start search after the header files }
       ff := 0;
       while i <= maxfil do begin
         if filstate[i] = fnone then 
           begin ff := i; filstate[i] := fclosed; i := maxfil+1 end
         else i := i+1
       end;
       if ff = 0 then errore(TooManyFiles);
     end;
     store[fa] := ff; putdef(fa, true)
   end
end;

{ call an interpreted procedure with one address parameter (see pint) }

override procedure callvm(sl, pa, pr: address);

var mps: address;

begin

   mps := mp; { save our frame }
   pshadr(pr); { the single address parameter }
   pshadr(stpaddr); { return lands on the loader stp }
   mp := sl; { static environment for the callee's mark }
   pc := pa;
   repeat sinins until stopins; { run the callee to completion }
   stopins := false;
   mp := mps { restore our frame }

end;

{ reserve scratch space on the interpreted stack }

override function resvm(sz: integer): address;

begin

   sp := sp-sz;
   if sp <= np then errorv(StoreOverflow);
   resvm := sp

end;

{ release scratch space on the interpreted stack }

override procedure relvm(sz: integer);

begin

   sp := sp+sz

end;

{ the interpreted global frame pointer: every frame's display entry 1 }

override function globalframe: address;

begin

   globalframe := getadr(mp-ptrsize)

end;

procedure valfilwm(fa: address); { validate file write mode }
begin
   valfil(fa); { validate file address }
   if filstate[store[fa]] <> fwrite then errore(FileModeIncorrect)
end;

procedure valfilrm(fa: address); { validate file read mode }
begin
   valfil(fa); { validate file address }
   if filstate[store[fa]] <> fread then errore(FileModeIncorrect)
end;

procedure getop; { get opcode }

begin

   op := store[pc]; pc := pc+1

end;

procedure getp; { get p parameter }

begin

   p := store[pc]; pc := pc+1

end;

procedure getq; { get q parameter }

begin

   q := getadr(pc); pc := pc+adrsize

end;

procedure getq1; { get q1 parameter }

begin

   q1 := getadr(pc); pc := pc+adrsize

end;

procedure getq2; { get q2 parameter }

begin

   q2 := getadr(pc); pc := pc+adrsize

end;

{

   Blocks in the heap are dead simple. The block begins with a length, including
   the length itself. If the length is positive, the block is free. If negative,
   the block is allocated. This means that AddressOfBLock+abs(lengthOfBlock) is
   address of the next block, and RequestedSize <= LengthOfBLock+adrsize is a
   reasonable test for if a free block fits the requested size, since it will
   never be true of occupied blocks.

}

{ find free block using length }

procedure fndfre(len: address; var blk: address);
var l, b: address;
begin
  b := 0; { set no block found }
  blk := gbtop; { set to bottom of heap }
  while blk < np do begin { search blocks in heap }
     l := getadr(blk); { get length }
     if (abs(l) < heapal) or (blk+abs(l) > np) then errorv(HeapFormatInvalid);
     if l >= len+adrsize then begin b := blk; blk := np end { found }
     else blk := blk+abs(l) { go next block }
  end;
  if b > 0 then begin { block was found }
     putadr(b, -l); { allocate block }
     blk := b+adrsize; { set base address }
     if l > len+adrsize+adrsize+resspc then begin
        { If there is enough room for the block, header, and another header,
          then a reserve factor if desired. }
        putadr(b, -(len+adrsize)); { allocate block }
        b := b+len+adrsize; { go to top of allocated block }
        putadr(b, l-(len+adrsize)) { set length of stub space }
     end
  end else blk := 0 { set no block found }
end;

{ coalesce space in heap }

procedure cscspc;
var ad, ad1, l, l1: address;
begin
   { first, colapse all free blocks at the heap top }
   l := 0; 
   while (l >= 0) and (np > gbtop) do begin
     { find last entry }
     ad := gbtop;
     while ad < np do begin ad1 := ad; ad := ad+abs(getadr(ad)) end;
     l := getadr(ad1); { get header length }
     if l >= 0 then np := ad1; { release to free space }
   end;
   { now, walk up and collapse adjacent free blocks }
   ad := gbtop; { index bottom }
   while ad < np do begin
      l := getadr(ad); { get header length }
      if l >= 0 then begin { free }
         ad1 := ad+l; { index next block }
         if ad1 < np then begin { not against end }
            l1 := getadr(ad1); { get length next }
            if l1 >=0 then
               putadr(ad, l+l1) { both blocks are free, combine the blocks }
            else ad := ad+l+abs(l1) { skip both blocks }
         end else ad := ad1         { skip to end, done }
      end else ad := ad+abs(l) { this block is not free, skip it }
   end
end;

{ allocate space in heap }

override procedure newspc(len: address; var blk: address);
var ad,ad1: address;
begin
  alignu(adrsize, len); { align to units of address }
  fndfre(len, blk); { try finding an existing free block }
  if blk = 0 then begin { allocate from heap top }
     ad := np; { save base of new block }
     np := np+(len+adrsize); { find new heap top }
     ad1 := np; { save address }
     alignu(heapal, np); { align to arena }
     len := len+(np-ad1); { adjust length upwards for alignment }
     if np > ep then errore(SpaceAllocateFail);
     putadr(ad, -(len+adrsize)); { allocate block }
     blk := ad+adrsize { index start of block }
  end;
  { clear block and set undefined }
  for ad := blk to blk+len-1 do begin store[ad] := 0; putdef(ad, false) end
end;

{ dispose of space in heap }

override procedure dspspc(len, blk: address);
var ad: address;
begin
   len := len; { shut up compiler check }
   if blk = 0 then errorv(DisposeOfUninitalizedPointer)
   else if blk = nilval then errorv(DisposeOfNilPointer)
   else if (blk < gbtop) or (blk > np) then errorv(BadPointerValue);
   ad := blk-adrsize; { index header }
   if getadr(ad) >= 0 then errorv(BlockAlreadyFreed);
   if dorecycl and not dochkrpt and not donorecpar then begin 
      { obey recycling requests }
      putadr(ad, abs(getadr(ad))); { set block free }
      cscspc { coalesce free space }
   end else if dochkrpt or donorecpar then begin { perform special recycle }
      { check can break off top block }
      len := abs(getadr(ad)); { get length }
      if len >= adrsize*2 then begin
        if donorecpar then putadr(ad+adrsize, -(abs(getadr(ad))-adrsize))
        else putadr(ad+adrsize, abs(getadr(ad))-adrsize);
      end;
      { the "marker" is a block with a single address. Since it can't
        hold more than that, it will never be reused }
      putadr(ad, adrsize) { indicate freed but fixed block }
   end
end;

{ check pointer indexes free entry }

function isfree(blk: address): boolean;
begin
   isfree := getadr(blk-adrsize) = adrsize
end;

{ system routine call}

procedure callsp;
   var i, j, k, w, l, f: integer;
       c: char;
       b: boolean;
       ad,ad1,ad2: address;
       r, r1: real;
       fn: fileno;
       mn,mx: integer;
       fl1, fl2: filnam;
       rd: integer;
       lz: boolean;
       fld: boolean;
       rx: integer;
       u: cardinal;
       lk: lcardinal; ll: linteger; lsgn: boolean;

   function buffn(fn: fileno): char;
   begin 
     if fn <= commandfn then case fn of
       inputfn:   buffn := input^;
       prdfn:     buffn := prd^;
       outputfn,prrfn,errorfn,
       listfn:    errore(ReadOnWriteOnlyFile);
       commandfn: buffn := parse.chkchr(cmdhan);
     end else begin
       if filstate[fn] <> fread then errore(FileModeIncorrect);
       buffn := filtable[fn]^
     end
   end;
   
   procedure getfn(fn: fileno);
   begin 
     if fn <= commandfn then case fn of
       inputfn:   get(input);       
       prdfn:     get(prd);
       outputfn,prrfn,errorfn,
       listfn:    errore(ReadOnWriteOnlyFile);
       commandfn: parse.getchr(cmdhan);
     end else begin
       if filstate[fn] <> fread then errore(FileModeIncorrect);
       get(filtable[fn])
     end
   end;
   
   function eoffn(fn: fileno): boolean;
   begin 
     if fn <= commandfn then case fn of
       inputfn:   eoffn := eof(input);
       outputfn:  eoffn := eof(output);
       prdfn:     eoffn := eof(prd);
       prrfn:     eoffn := eof(prr);
       errorfn:   eoffn := eof(output);
       listfn:    eoffn := eof(output);
       commandfn: eoffn := parse.endfil(cmdhan);
     end else begin
       if filstate[fn] = fclosed then errore(FileNotOPen);
       eoffn := eof(filtable[fn])
     end
   end;
   
   function eolnfn(fn: fileno): boolean;
   begin 
     if fn <= commandfn then case fn of
       inputfn:   eolnfn := eoln(input);
       outputfn:  eolnfn := eoln(output);
       prdfn:     eolnfn := eoln(prd);
       prrfn:     eolnfn := eoln(prr);
       errorfn:   eolnfn := eoln(output);
       listfn:    eolnfn := eoln(output);
       commandfn: eolnfn := parse.endlin(cmdhan);
     end else begin
       if filstate[fn] = fclosed then errore(FileNotOpen);
       eolnfn := eoln(filtable[fn])
     end
   end;

   procedure readi(fn: fileno; var i: integer; var w: integer; fld: boolean; 
                   r: integer);
   var s: integer; d: integer; lm: integer;
   function chkbuf: char;
   begin if w > 0 then chkbuf := buffn(fn) else chkbuf := ' ' end;
   procedure getbuf;
   begin
     if w > 0 then begin
       if eoffn(fn) then errore(EndOfFile);
       getfn(fn); w := w-1
     end
   end;
   function chkend: boolean;
   begin
     chkend := (w = 0) or eoffn(fn)
   end;
   function valchr: boolean;
   begin
     valchr := 
       ((chkbuf in ['0'..'9','_']) and (r = 10)) or
       ((lcase(chkbuf) in ['0'..'9','a'..'f','_']) and (r = 16)) or
       ((chkbuf in ['0'..'1','_']) and (r = 2)) or
       ((chkbuf in ['0'..'7','_']) and (r = 8))
   end;
   begin
      s := +1; { set sign }
      { skip leading spaces }
      while (chkbuf = ' ') and not chkend do getbuf;
      if not (chkbuf in ['+', '-', '$','%','&']) and not valchr then
        errore(InvalidIntegerFormat);
      if chkbuf = '$' then begin getbuf; r := 16 end
      else if chkbuf = '%' then begin getbuf; r := 2 end
      else if chkbuf = '&' then begin getbuf; r := 8 end
      else if chkbuf = '+' then getbuf
      else if chkbuf = '-' then begin getbuf; s := -1 end;
      if not valchr then errore(InvalidIntegerFormat);
      i := 0; { clear initial value }
      while valchr do begin { parse digit }
        while (chkbuf = '_') and not chkend do getbuf;
        if valchr then begin
          if chkbuf in ['0'..'9'] then d := ord(chkbuf)-ord('0')
          else d := ord(lcase(chkbuf))-ord('a')+10;
          { the number is gathered as a negative, since the most negative
            integer has no positive }
          lm := -pmmaxint; if s < 0 then lm := lm-1;
          if i < (lm+d) div r then errore(IntegerValueOverFlow);
          i := i*r-d; { add in new digit }
          getbuf
        end
      end;
      if s > 0 then i := -i; { place sign }
      { if fielded, validate the rest of the field is blank }
      if fld then while not chkend do begin
        if chkbuf <> ' ' then errore(FieldNotBlank);
        getbuf
      end
   end;

   { read cardinal, as readi reads an integer. A cardinal has no sign, but a
     '+' is accepted. }
   procedure readu(fn: fileno; var u: cardinal; var w: integer; fld: boolean; 
                   r: integer);
   var d: integer; rc, dc, mx: cardinal;
   function chkbuf: char;
   begin if w > 0 then chkbuf := buffn(fn) else chkbuf := ' ' end;
   procedure getbuf;
   begin
     if w > 0 then begin
       if eoffn(fn) then errore(EndOfFile);
       getfn(fn); w := w-1
     end
   end;
   function chkend: boolean;
   begin
     chkend := (w = 0) or eoffn(fn)
   end;
   function valchr: boolean;
   begin
     valchr := 
       ((chkbuf in ['0'..'9','_']) and (r = 10)) or
       ((lcase(chkbuf) in ['0'..'9','a'..'f','_']) and (r = 16)) or
       ((chkbuf in ['0'..'1','_']) and (r = 2)) or
       ((chkbuf in ['0'..'7','_']) and (r = 8))
   end;
   begin
      mx := umax; { find maximum cardinal }
      { skip leading spaces }
      while (chkbuf = ' ') and not chkend do getbuf;
      if not (chkbuf in ['+', '$','%','&']) and not valchr then
        errore(InvalidIntegerFormat);
      if chkbuf = '$' then begin getbuf; r := 16 end
      else if chkbuf = '%' then begin getbuf; r := 2 end
      else if chkbuf = '&' then begin getbuf; r := 8 end
      else if chkbuf = '+' then getbuf;
      if not valchr then errore(InvalidIntegerFormat);
      u := 0; { clear initial value }
      rc := r;
      while valchr do begin { parse digit }
        while (chkbuf = '_') and not chkend do getbuf;
        if valchr then begin
          if chkbuf in ['0'..'9'] then d := ord(chkbuf)-ord('0')
          else d := ord(lcase(chkbuf))-ord('a')+10;
          dc := d;
          if (u > mx div rc) or
             ((u = mx div rc) and (dc > mx mod rc)) then
            errore(IntegerValueOverFlow);
          u := u*rc+dc; { add in new digit }
          getbuf
        end
      end;
      { if fielded, validate the rest of the field is blank }
      if fld then while not chkend do begin
        if chkbuf <> ' ' then errore(FieldNotBlank);
        getbuf
      end
   end;

   procedure readr(fn: fileno; var r: real; w: integer; fld: boolean);
   var i: integer; { integer holding }
       e: integer; { exponent }
       d: integer; { digit }
       s: boolean; { sign }
   function chkbuf: char;
   begin if w > 0 then chkbuf := buffn(fn) else chkbuf := ' ' end;
   procedure getbuf; 
   begin
     if w > 0 then begin
       if eoffn(fn) then errore(EndOfFile);
       getfn(fn); w := w-1 
     end
   end;
   function chkend: boolean;
   begin
     chkend := (w = 0) or eoffn(fn)
   end;
   { find power of ten }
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
   begin
      e := 0; { clear exponent }
      s := false; { set sign }
      r := 0.0; { clear result }
      { skip leading spaces }
      while (chkbuf = ' ') and not chkend do getbuf;
      { get any sign from number }
      if chkbuf = '-' then begin getbuf; s := true end
      else if chkbuf = '+' then getbuf;
      if not (chkbuf in ['0'..'9']) then errore(InvalidRealNumber);
      while (chkbuf in ['0'..'9']) do begin { parse digit }
         d := ord(chkbuf)-ord('0');
         r := r*10+d; { add in new digit }
         getbuf
      end;
      if chkbuf in ['.', 'e', 'E'] then begin { it's a real }
         if chkbuf = '.' then begin { decimal point }
            getbuf; { skip '.' }
            if not (chkbuf in ['0'..'9']) then errore(InvalidRealNumber);
            while (chkbuf in ['0'..'9']) do begin { parse digit }
               d := ord(chkbuf)-ord('0');
               r := r*10+d; { add in new digit }
               getbuf;
               e := e-1 { count off right of decimal }
            end;
         end;
         if chkbuf in ['e', 'E'] then begin { exponent }
            getbuf; { skip 'e' }
            if not (chkbuf in ['0'..'9', '+', '-']) then
               errore(InvalidRealNumber);
            readi(fn, i, w, fld, 10); { get exponent }
            { find with exponent }
            e := e+i
         end;
         if e < 0 then r := r/pwrten(e) else r := r*pwrten(e)
      end;
      if s then r := -r;
      { if fielded, validate the rest of the field is blank }
      if fld then while not chkend do begin 
        if chkbuf <> ' ' then errore(FieldNotBlank);
        getbuf
      end
   end;

   procedure readc(fn: fileno; var c: char; w: integer; fld: boolean);
   function chkbuf: char;
   begin if w > 0 then chkbuf := buffn(fn) else chkbuf := ' ' end;
   procedure getbuf; 
   begin 
     if w > 0 then begin
       if eoffn(fn) then errore(EndOfFile);
       getfn(fn); w := w-1 
     end
   end;
   function chkend: boolean;
   begin
     chkend := (w = 0) or eoffn(fn)
   end;
   begin 
      c := chkbuf; getbuf;
      { if fielded, validate the rest of the field is blank }
      if fld then while not chkend do begin 
        if chkbuf <> ' ' then errore(FieldNotBlank);
        getbuf
      end
   end;(*readc*)
   
   procedure reads(fn: fileno; ad: address; l: integer; w: integer; 
                   fld: boolean);
   var c: char;
   function chkbuf: char;
   begin if w > 0 then chkbuf := buffn(fn) else chkbuf := ' ' end;
   procedure getbuf; 
   begin 
     if w > 0 then begin
       if eoffn(fn) then errore(EndOfFile);
       getfn(fn); w := w-1 
     end
   end;
   function chkend: boolean;
   begin
     chkend := (w = 0) or eoffn(fn)
   end;
   begin
     if w < 0 then begin w := abs(w); if w < l then l := w;
       while l > 0 do begin
         c := chkbuf; getbuf; putchr(ad, c); ad := ad+1; l := l-1
       end;
       { if fielded, validate the rest of the field is blank }
       if fld then while not chkend do begin
         if chkbuf <> ' ' then errore(FieldNotBlank);
         getbuf
       end
     end else begin if w < l then l := w;
       if fld then while w > l do begin
         if chkbuf <> ' ' then errore(FieldNotBlank);
         getbuf
       end;
       while l > 0 do begin
         c := chkbuf; getbuf; putchr(ad, c); ad := ad+1; l := l-1
       end
     end
   end;(*reads*)
   
   procedure readsp(fn: fileno; ad: address; l: integer);
   var c: char;
   begin
     while (l > 0) and not eolnfn(fn) do begin
       if eoffn(fn) then errore(EndOfFile);
       c := buffn(fn); getfn(fn); putchr(ad, c); ad := ad+1; l := l-1
     end;
     while l > 0 do begin putchr(ad, ' '); ad := ad+1; l := l-1 end
   end;

   procedure readsc(fn: fileno; ad: address; l: integer);
   var c: char;
   begin
     while (l > 0) and not eolnfn(fn) do begin
       if eoffn(fn) then errore(EndOfFile);
       c := buffn(fn); getfn(fn);
       if c <> getchr(ad) then errorv(ReadCharacterMismatch);
       ad := ad+1; l := l-1
     end
   end;

   procedure writestr(var f: text; ad: address; w: integer; l: integer);
      var i: integer;
   begin (* l and w are numbers of characters *)
         if l > abs(w) then l := abs(w);
         if w >= 1 then for i := 1 to w-l do write(f,' '); 
         for i := 0 to l-1 do write(f, getchr(ad+i));
         if w < 1 then for i:=1 to abs(w)-l do write(f,' ') 
   end;(*writestr*)
   
   procedure writestrp(var f: text; ad: address; l: integer);
      var i: integer;
   begin
         ad1 := ad+l-1; { find end }
         while (l > 1) and (getchr(ad1) = ' ') do
           begin ad1 := ad1-1; l := l-1 end;
         if getchr(ad1) <> ' ' then
         for i := 0 to l-1 do write(f, getchr(ad+i));
   end;
   
   procedure writec(var f: text; c: char; w: integer);
   var i: integer;
   begin
     if w < 1 then begin 
       if abs(w) > 0 then write(f, c); 
       for i := 1 to abs(w)-1 do write(f,' ') 
     end else write(f, c:w)
   end;

   procedure putfile(var f: text; var ad: address; fn: fileno);
   begin if not filbuff[fn] then errore(FileBufferVariableUndefined);
         f^:= getchr(ad+fileidsize); put(f);
         filbuff[fn] := false
   end;(*putfile*)
   
   procedure writei(var f: text; w: integer; fl: integer; r: integer; 
                    lz: boolean);
   var digit: array [1..maxdbf] of char; i: integer;
       sgn: boolean; d, ds: integer;
   procedure filllz(n: integer); 
   begin while n > 0 do begin write(f, '0'); n := n-1 end 
   end;
   begin
     if w < 0 then begin 
       sgn := true; w := abs(w);
       if r <> 10 then errore(NondecimalRadixOfNegative) 
     end else sgn := false;
     for i := 1 to maxdbf do digit[i] := ' ';
     i := maxdbf; d := 0;
     repeat 
       if (w mod r) < 10 then digit[i] := chr(w mod r+ord('0'))
       else digit[i] := chr(w mod r -10 +ord('a'));
       w := w div r; i := i-1; d := d+1
     until w = 0;   
     if sgn then ds := d+1 else ds := d; { add sign }
     if ds > abs(fl) then if fl < 0 then fl := -ds else fl := ds;
     if (fl > 0) and (fl > ds) then 
       if lz then filllz(fl-ds) else write(f, ' ':fl-ds);
     if sgn then write(f, '-');
     for i := maxdbf-d+1 to maxdbf do write(f, digit[i]);
     if (fl < 1) and (abs(fl) > ds) then write(f, ' ':abs(fl)-ds)
   end;
   
   { write cardinal, as writei writes an integer }
   procedure writeu(var f: text; w: cardinal; fl: integer; r: integer;
                    lz: boolean);
   const maxubf = 80; { size of conversion buffer, for binary digits }
   var digit: array [1..maxubf] of char; i: integer;
       d, dg: integer; rc: cardinal;
   procedure filllz(n: integer);
   begin while n > 0 do begin write(f, '0'); n := n-1 end
   end;
   begin
     for i := 1 to maxubf do digit[i] := ' ';
     i := maxubf; d := 0; rc := r;
     repeat
       dg := w mod rc;
       if dg < 10 then digit[i] := chr(dg+ord('0'))
       else digit[i] := chr(dg-10+ord('a'));
       w := w div rc; i := i-1; d := d+1
     until w = 0;
     if d > abs(fl) then if fl < 0 then fl := -d else fl := d;
     if (fl > 0) and (fl > d) then
       if lz then filllz(fl-d) else write(f, ' ':fl-d);
     for i := maxubf-d+1 to maxubf do write(f, digit[i]);
     if (fl < 1) and (abs(fl) > d) then write(f, ' ':abs(fl)-d)
   end;

   { write long cardinal with sign, as writeu writes a cardinal. A long
     integer is written as its sign and magnitude. }
   procedure writek(var f: text; w: lcardinal; sgn: boolean; fl: integer;
                    r: integer; lz: boolean);
   const maxkbf = 140; { size of conversion buffer, for binary digits }
   var digit: array [1..maxkbf] of char; i: integer;
       d, ds, dg: integer; rc: lcardinal;
   procedure filllz(n: integer);
   begin while n > 0 do begin write(f, '0'); n := n-1 end
   end;
   begin
     for i := 1 to maxkbf do digit[i] := ' ';
     i := maxkbf; d := 0; rc := r;
     repeat
       dg := w mod rc;
       if dg < 10 then digit[i] := chr(dg+ord('0'))
       else digit[i] := chr(dg-10+ord('a'));
       w := w div rc; i := i-1; d := d+1
     until w = 0;
     if sgn then ds := d+1 else ds := d; { add sign }
     if ds > abs(fl) then if fl < 0 then fl := -ds else fl := ds;
     if (fl > 0) and (fl > ds) then
       if lz then filllz(fl-ds) else write(f, ' ':fl-ds);
     if sgn then write(f, '-');
     for i := maxkbf-d+1 to maxkbf do write(f, digit[i]);
     if (fl < 1) and (abs(fl) > ds) then write(f, ' ':abs(fl)-ds)
   end;

   { Read long as its magnitude and sign, as readu reads a cardinal. If
     sgnd is true, a '-' is accepted, and the magnitude is held to that of
     a long integer. If not, it is held to that of a long cardinal. }
   procedure readk(fn: fileno; var u: lcardinal; var neg: boolean;
                   var w: integer; fld: boolean; r: integer; sgnd: boolean);
   var d: integer; rc, dc, mx: lcardinal;
   function chkbuf: char;
   begin if w > 0 then chkbuf := buffn(fn) else chkbuf := ' ' end;
   procedure getbuf;
   begin
     if w > 0 then begin
       if eoffn(fn) then errore(EndOfFile);
       getfn(fn); w := w-1
     end
   end;
   function chkend: boolean;
   begin
     chkend := (w = 0) or eoffn(fn)
   end;
   function valchr: boolean;
   begin
     valchr := 
       ((chkbuf in ['0'..'9','_']) and (r = 10)) or
       ((lcase(chkbuf) in ['0'..'9','a'..'f','_']) and (r = 16)) or
       ((chkbuf in ['0'..'1','_']) and (r = 2)) or
       ((chkbuf in ['0'..'7','_']) and (r = 8))
   end;
   begin
      neg := false;
      { skip leading spaces }
      while (chkbuf = ' ') and not chkend do getbuf;
      if not (chkbuf in ['+', '$','%','&']) and not valchr and
         not ((chkbuf = '-') and sgnd) then
        errore(InvalidIntegerFormat);
      if chkbuf = '$' then begin getbuf; r := 16 end
      else if chkbuf = '%' then begin getbuf; r := 2 end
      else if chkbuf = '&' then begin getbuf; r := 8 end
      else if chkbuf = '+' then getbuf
      else if chkbuf = '-' then begin getbuf; neg := true end;
      if not valchr then errore(InvalidIntegerFormat);
      { find maximum magnitude }
      if sgnd then mx := lngmax else mx := lcdmax;
      u := 0; { clear initial value }
      rc := r;
      while valchr do begin { parse digit }
        while (chkbuf = '_') and not chkend do getbuf;
        if valchr then begin
          if chkbuf in ['0'..'9'] then d := ord(chkbuf)-ord('0')
          else d := ord(lcase(chkbuf))-ord('a')+10;
          dc := d;
          if (u > mx div rc) or
             ((u = mx div rc) and (dc > mx mod rc)) then
            errore(IntegerValueOverFlow);
          u := u*rc+dc; { add in new digit }
          getbuf
        end
      end;
      { if fielded, validate the rest of the field is blank }
      if fld then while not chkend do begin
        if chkbuf <> ' ' then errore(FieldNotBlank);
        getbuf
      end
   end;

   procedure writerf(var f: text; r: real; fl: integer; fr: integer);
   var c: integer; p: real;
 
   begin
     if fl < 1 then begin
       c := 2; if r < 0 then c := c+1;
       p := 10.0;
       while p <= abs(r) do begin c := c+1; p := p*10 end;
       write(f, r:c:fr);
       if abs(fl) > c then write(f, ' ':abs(fl)-(c+fr))
     end else write(f, r:fl:fr)
   end;

begin (*callsp*)
      if q > maxsp then errorv(InvalidStandardProcedureOrFunction);

      case q of
           0 (*get*): begin popadr(ad); valfil(ad); fn := store[ad];
                        if varinc(ad+fileidsize, ad+fileidsize) then
                          errorv(VarReferencedFileBufferModified); 
                        getfn(fn)
                      end;
           1 (*put*): begin popadr(ad); valfil(ad); fn := store[ad];
                           if fn <= commandfn then case fn of                              
                              outputfn: putfile(output, ad, fn); 
                              prrfn: putfile(prr, ad, fn);
                              errorfn: putfile(output, ad, fn); 
                              listfn: putfile(output, ad, fn); 
                              inputfn,prdfn,
                              commandfn: errore(WriteOnReadOnlyFile)
                           end else begin
                                if filstate[fn] <> fwrite then
                                   errore(FileModeIncorrect);
                                putfile(filtable[fn], ad, fn)
                           end
                      end;
           3 (*rln*): begin popadr(ad); valfil(ad); fn := store[ad];
                           if fn <= commandfn then case fn of
                              inputfn: begin
                                 if eof(input) then errore(EndOfFile);
                                 readln(input)
                              end;
                              prdfn: begin
                                 if eof(prd) then errore(EndOfFile);
                                 readln(prd)
                              end;
                              outputfn,prrfn,errorfn,
                              listfn: errore(ReadOnWriteOnlyFile);
                              commandfn: parse.getlin(cmdhan)
                           end else begin
                                if filstate[fn] <> fread then
                                   errore(FileModeIncorrect);
                                if eof(filtable[fn]) then errore(EndOfFile);
                                readln(filtable[fn])
                           end
                      end;
           4 (*new*): begin popadr(ad1); newspc(ad1, ad);
                      (*top of stack gives the length in units of storage *)
                            popadr(ad1); putadr(ad1, ad)
                      end;
           39 (*nwl*): begin popadr(ad1); popint(i);
                            l := 0; if (i = 0) and donorecpar then l := 1;
                            newspc(ad1+(i+l+1)*intsize, ad); 
                            ad1 := ad+(i+l)*intsize; putint(ad1, i+adrsize+1);
                            k := i;
                            while k > 0 do
                              begin ad1 := ad1-intsize; popint(j);
                                    putint(ad1, j); k := k-1
                              end;
                            popadr(ad1); putadr(ad1, ad+(i+l+1)*intsize)
                      end;
           5 (*wln*): begin popadr(ad); valfil(ad); fn := store[ad];
                           if fn <= commandfn then case fn of
                              outputfn: writeln(output); 
                              prrfn: writeln(prr);
                              errorfn: writeln(output);
                              listfn: writeln(output); 
                              prdfn,inputfn,
                              commandfn: errore(WriteOnReadOnlyFile)
                           end else begin
                                if filstate[fn] <> fwrite then
                                   errore(FileModeIncorrect);
                                writeln(filtable[fn])
                           end
                      end;
           6 (*wrs*): begin popint(w); popadr(ad1); popint(l); 
                           popadr(ad); valfil(ad); fn := store[ad];
                           if (w < 1) and iso7185 then 
                             errore(InvalidFieldSpecification);
                           if fn <= commandfn then case fn of
                              outputfn: writestr(output, ad1, w, l); 
                              prrfn: writestr(prr, ad1, w, l);
                              errorfn: writestr(output, ad1, w, l);
                              listfn: writestr(output, ad1, w, l); 
                              prdfn,inputfn,
                              commandfn: errore(WriteOnReadOnlyFile);
                           end else begin
                                if filstate[fn] <> fwrite then
                                   errore(FileModeIncorrect);
                                writestr(filtable[fn], ad1, w, l)
                           end;
                      end;
           65 (*wrsp*): begin popadr(ad1); popint(l);
                           popadr(ad); valfil(ad); fn := store[ad];
                           if (w < 1) and iso7185 then 
                             errore(InvalidFieldSpecification);
                           if fn <= commandfn then case fn of
                             outputfn: writestrp(output, ad1, l); 
                             prrfn: writestrp(prr, ad1, l);
                             errorfn: writestrp(output, ad1, l); 
                             listfn: writestrp(output, ad1, l); 
                             prdfn,inputfn,
                             commandfn: errore(WriteOnReadOnlyFile);
                           end else begin
                             if filstate[fn] <> fwrite then
                               errore(FileModeIncorrect);
                             writestrp(filtable[fn], ad1, l)
                           end;
                      end;
          41 (*eof*): begin popadr(ad); valfil(ad); fn := store[ad]; 
                        pshint(ord(eoffn(fn)))
                      end;
          42 (*efb*): begin
                        popadr(ad); valfilrm(ad); fn := store[ad];
                        { eof is file eof, and buffer not full }
                        pshint(ord(eof(bfiltable[fn]) and not filbuff[fn]))
                      end;
           7 (*eln*): begin popadr(ad); valfil(ad); fn := store[ad];
                        pshint(ord(eolnfn(fn)))
                      end;
           8 (*wri*),
           62 (*wrih*),
           63 (*wrio*),
           64 (*wrib*),
           66 (*wiz*),
           67 (*wizh*),
           68 (*wizo*),
           69 (*wizb*): begin popint(w); popint(i); popadr(ad);
                            rd := 10;
                            if (q = 62) or (q = 67) then rd := 16
                            else if (q = 63) or (q = 68) then rd := 8
                            else if (q = 64) or (q = 69) then rd := 2;
                            lz := (q >= 66) and (q <= 69);
                            valfil(ad); fn := store[ad];
                            if (w < 1) and iso7185 then 
                              errore(InvalidFieldSpecification);
                            if fn <= commandfn then case fn of
                                 outputfn: writei(output, i, w, rd, lz); 
                                 prrfn: writei(prr, i, w, rd, lz);
                                 errorfn: writei(output, i, w, rd, lz); 
                                 listfn: writei(output, i, w, rd, lz); 
                                 prdfn,inputfn,
                                 commandfn: errore(WriteOnReadOnlyFile)
                              end
                            else begin
                                if filstate[fn] <> fwrite then
                                   errore(FileModeIncorrect);
                                writei(filtable[fn], i, w, rd, lz)
                            end
                      end;
           9 (*wrr*): begin popint(w); poprel(r); popadr(ad);
                            valfil(ad); fn := store[ad];
                            if w < 1 then errore(InvalidFieldSpecification);
                            if fn <= commandfn then case fn of
                                 outputfn: write(output, r: w); 
                                 prrfn: write(prr, r:w);
                                 errorfn: write(output, r: w); 
                                 listfn: write(output, r: w); 
                                 prdfn,inputfn,
                                 commandfn: errore(WriteOnReadOnlyFile)
                              end
                            else begin
                                if filstate[fn] <> fwrite then
                                   errore(FileModeIncorrect);
                                write(filtable[fn], r:w)
                            end;
                      end;
           10(*wrc*): begin popint(w); popint(i); c := chr(i); popadr(ad);
                            valfil(ad); fn := store[ad];
                            if (w < 1) and iso7185 then 
                              errore(InvalidFieldSpecification);
                            if fn <= commandfn then case fn of
                                 outputfn: writec(output, c, w); 
                                 prrfn: writec(prr, c, w);
                                 errorfn: writec(output, c, w); 
                                 listfn: writec(output, c, w); 
                                 prdfn,inputfn,
                                 commandfn: errore(WriteOnReadOnlyfile)
                              end
                            else begin
                                if filstate[fn] <> fwrite then
                                   errore(FIleModeIncorrect);
                                writec(filtable[fn], c, w)
                            end
                      end;
           11(*rdi*),
           72(*rdif*),
           82(*rdx*),
           83(*rdxf*),
           87(*rdih*),
           88(*rdio*),
           89(*rdib*),
           90(*rifh*),
           91(*rifo*),
           92(*rifb*),
           99(*rdxh*),
           100(*rdxo*),
           101(*rdxb*),
           102(*rxfh*),
           103(*rxfo*),
           104(*rxfb*): begin w := pmmaxint; 
                           fld := q in [72,83,90,91,92,102,103,104];
                           rx := 10;
                           if q in [87,90,99,102] then rx := 16
                           else if q in [88,91,100,103] then rx := 8
                           else if q in [89,92,101,104] then rx := 2;
                           if fld then popint(w);
                           popadr(ad1); popadr(ad);
                           valfil(ad); fn := store[ad]; readi(fn, i, w, fld, rx);
                           if q in [82,83,99,100,101,102,103,104] then begin
                             if (i < 0) or (i > 255) then errore(ValueOutOfRange);
                             putbyt(ad1, i)
                           end else putint(ad1, i)
                      end;
           37(*rib*),
           71(*ribf*),
           84(*rxb*),
           85(*rxbf*),
           93(*ribh*),
           94(*ribo*),
           95(*ribb*),
           96(*rbfh*),
           97(*rbfo*),
           98(*rbfb*),
           105(*rxbh*),
           106(*rxbo*),
           107(*rxbb*),
           108(*rbxh*),
           109(*rbxo*),
           110(*rbxb*): begin w := pmmaxint; 
                           fld := q in [71,85,96,97,98,108,109,110];
                           rx := 10;
                           if q in [93,96,105,108] then rx := 16
                           else if q in [94,97,106,109] then rx := 8
                           else if q in [95,98,107,110] then rx := 2;
                           popint(mx); popint(mn);
                           if fld then popint(w); popadr(ad1); popadr(ad);
                           valfil(ad); fn := store[ad];
                           readi(fn, i, w, fld, rx);
                           if (i < mn) or (i > mx) then
                             errore(ValueOutOfRange);
                           { note: value should be in byte range }
                           if q in [82,83,105,106,107,108,109,110] then putbyt(ad1, i)
                           else putint(ad1, i)
                      end;
           12(*rdr*),
           73(*rdrf*): begin w := maxint; fld := q = 73; if fld then popint(w);
                           popadr(ad1); popadr(ad); 
                           valfil(ad); fn := store[ad];
                           readr(fn, r, w, fld); putrel(ad1, r)
                      end;
           13(*rdc*),
           75(*rdcf*): begin w := maxint; fld := q = 75; if fld then popint(w);
                           popadr(ad1); popadr(ad); 
                           valfil(ad); fn := store[ad];
                           readc(fn, c, w, fld); putchr(ad1, c)
                      end;
           38(*rcb*),
           74(*rcbf*): begin w := maxint; fld := q = 74; popint(mx); popint(mn); 
                            if fld then popint(w); popadr(ad1); popadr(ad);
                            valfil(ad);
                            fn := store[ad];
                            readc(fn, c, w, fld);
                            if (ord(c) < mn) or (ord(c) > mx) then
                              errore(ValueOutOfRange);
                            putchr(ad1, c)
                      end;
           14(*sin*): begin poprel(r1); pshrel(sin(r1)) end;
           15(*cos*): begin poprel(r1); pshrel(cos(r1)) end;
           16(*exp*): begin poprel(r1); pshrel(exp(r1)) end;
           17(*log*): begin poprel(r1);
                            if r1 <= 0 then errore(InvalidArgumentToLn);
                            pshrel(ln(r1)) end;
           18(*sqt*): begin poprel(r1);
                            if r1 < 0 then errore(InvalidArgumentToSqrt);
                            pshrel(sqrt(r1)) end;
           19(*atn*): begin poprel(r1); pshrel(arctan(r1)) end;
           { placeholder for "mark" }
           20(*sav*): errorv(InvalidStandardProcedureOrFunction);
           21(*pag*): begin popadr(ad); valfil(ad); fn := store[ad];
                           if fn <= commandfn then case fn of
                                outputfn: page(output); 
                                prrfn: page(prr);
                                errorfn: page(output); 
                                listfn: page(output); 
                                prdfn,inputfn,
                                commandfn: errore(WriteOnReadOnlyFile)
                              end
                           else begin
                                if filstate[fn] <> fwrite then
                                   errore(FileModeIncorrect);
                                page(filtable[fn])
                           end
                      end;
           22(*rsf*): begin popadr(ad); valfil(ad); fn := store[ad];
                           if fn <= commandfn then case fn of
                                prdfn: reset(prd);
                                prrfn: errore(CannotResetWriteOnlyFile);
                                outputfn,errorfn,listfn,inputfn,
                                commandfn: 
                                  errore(CannotResetOrRewriteStandardFile)
                              end
                           else begin
                                if (filstate[fn] = fclosed) and 
                                   not filanamtab[fn] then
                                  errore(CannotResetClosedTempFile);
                                filstate[fn] := fread;
                                reset(filtable[fn]);
                                filbuff[fn] := false
                           end
                      end;
           23(*rwf*): begin popadr(ad); valfil(ad); fn := store[ad];
                           if fn <= commandfn then case fn of
                                prrfn: rewrite(prr);
                                prdfn: errore(CannotRewriteReadOnlyFile);
                                errorfn,listfn,outputfn,inputfn,
                                commandfn: 
                                  errore(CannotResetOrRewriteStandardFile)
                              end
                           else begin
                                filstate[fn] := fwrite;
                                rewrite(filtable[fn])
                           end
                      end;
           24(*wrb*): begin popint(w); popint(i); b := i <> 0; popadr(ad);
                            valfil(ad); fn := store[ad];
                            if w < 1 then errore(InvalidFieldSpecification);
                            if fn <= commandfn then case fn of
                                 outputfn: write(output, b:w); 
                                 prrfn: write(prr, b:w);
                                 errorfn: write(output, b:w); 
                                 listfn: write(output, b:w); 
                                 prdfn,inputfn,
                                 commandfn: errore(WriteOnReadOnlyFile)
                              end
                            else begin
                                if filstate[fn] <> fwrite then
                                   errore(FileModeIncorrect);
                                write(filtable[fn], b:w)
                            end
                      end;
           25(*wrf*): begin popint(f); popint(w); poprel(r); popadr(ad);
                            valfil(ad); fn := store[ad];
                            if (w < 1) and iso7185 then 
                              errore(InvalidFieldSpecification);
                            if f < 1 then errore(InvalidFractionSpecification);
                            if fn <= commandfn then case fn of
                                 outputfn: writerf(output, r, w, f); 
                                 prrfn: writerf(prr, r, w, f);
                                 errorfn: writerf(output, r, w, f); 
                                 listfn: writerf(output, r, w, f); 
                                 prdfn,
                                 inputfn,
                                 commandfn: errore(WriteOnReadOnlyFile)
                              end
                            else begin
                                if filstate[fn] <> fwrite then
                                   errore(FileModeIncorrect);
                                writerf(filtable[fn], r, w, f)
                            end
                      end;
           26(*dsp*): begin
                           popadr(ad1); popadr(ad); 
                           if varinc(ad, ad+ad1-1) then 
                             errorv(DisposeOfVarReferencedBlock);
                           if withsch(ad) then
                             errorv(DisposeOfWithReferencedBlock);
                           dspspc(ad1, ad)
                      end;
           40(*dsl*): begin
                           popadr(ad1); popint(i);
                           l := 0; if (i = 0) and donorecpar then l := 1; 
                           ad := getadr(sp+i*intsize); { get rec addr }
                           if getint(ad-intsize) <= adrsize then
                             errorv(BlockAlreadyFreed);
                           if i <> getint(ad-intsize)-adrsize-1 then
                             errorv(NewDisposeTagsMismatch);
                           ad := ad-intsize*2; ad2 := sp;
                           k := i;
                           while k > 0 do
                             begin
                               if getint(ad) <> getint(ad2) then
                                 errorv(NewDisposeTagsMismatch);
                               ad := ad-intsize; ad2 := ad2+intsize; k := k-1
                             end;
                           ad := ad+intsize; ad1 := ad1+(i+1)*intsize;
                           ad := ad-(l*intsize); ad1 := ad1+(l*intsize);
                           if varinc(ad, ad+ad1-1) then
                             errorv(DisposeOfVarReferencedBlock);
                           if withsch(ad) then
                             errorv(DisposeOfWithReferencedBlock);
                           dspspc(ad1, ad);
                           while i > 0 do begin popint(j); i := i-1 end;
                           popadr(ad);
                           if donorecpar then 
                             putadr(ad-adrsize, adrsize)
                      end;
           27(*wbf*): begin popint(l); popadr(ad1); popadr(ad);
                           valfilwm(ad); fn := store[ad];
                           for i := 1 to l do begin
                              chkdef(ad1); write(bfiltable[fn], store[ad1]);
                              ad1 := ad1+1
                           end
                      end;
           28(*wbi*): begin popint(i); popadr(ad); pshint(i);
                            valfilwm(ad); fn := store[ad];
                            for i := 1 to intsize do
                               write(bfiltable[fn], store[sp+i-1]);
                            popint(i)
                      end;
           45(*wbx*): begin popint(i); popadr(ad); pshint(i);
                            valfilwm(ad); fn := store[ad];
                            write(bfiltable[fn], store[sp]);
                            popint(i)
                      end;
           29(*wbr*): begin poprel(r); popadr(ad); pshrel(r);
                            valfilwm(ad); fn := store[ad];
                            for i := 1 to realsize do
                               write(bfiltable[fn], store[sp+i-1]);
                            poprel(r)
                      end;
           30(*wbc*): begin popint(i); c := chr(i); popadr(ad); pshint(i);
                            valfilwm(ad); fn := store[ad];
                            for i := 1 to charsize do
                               write(bfiltable[fn], store[sp+i-1]);
                            popint(i)
                      end;
           31(*wbb*): begin popint(i); popadr(ad); pshint(i);
                            valfilwm(ad); fn := store[ad];
                            for i := 1 to boolsize do
                               write(bfiltable[fn], store[sp+i-1]);
                            popint(i)
                      end;
           32(*rbf*): begin popint(l); popadr(ad1); popadr(ad);
                            valfilrm(ad); fn := store[ad];
                            if filbuff[fn] then
                            for i := 1 to l do begin
                              store[ad1+i-1] := store[ad+fileidsize+i-1]; 
                              putdef(ad1+i-1, true)
                            end else
                              for i := 1 to l do begin
                                if eof(bfiltable[fn]) then
                                  errore(EndOfFile);
                                read(bfiltable[fn], store[ad1]);
                                putdef(ad1, true);
                                ad1 := ad1+1
                              end
                      end;
           33(*rsb*): begin popadr(ad); valfil(ad); fn := store[ad];
                           if (filstate[fn] = fclosed) and 
                              not filanamtab[fn] then
                             errore(CannotResetClosedTempFile);
                           filstate[fn] := fread;
                           reset(bfiltable[fn]);
                           filbuff[fn] := false
                      end;
           34(*rwb*): begin popadr(ad); valfil(ad); fn := store[ad];
                           filstate[fn] := fwrite;
                           rewrite(bfiltable[fn]);
                           filbuff[fn] := false
                      end;
           35(*gbf*): begin popint(i); popadr(ad); valfilrm(ad);
                           fn := store[ad];
                           if varinc(ad+fileidsize, ad+fileidsize+i-1) then
                             errorv(VarReferencedFileBufferModified);
                           if filbuff[fn] then filbuff[fn] := false
                           else
                             for j := 1 to i do
                                read(bfiltable[fn], store[ad+fileidsize+j-1])
                      end;
           36(*pbf*): begin popint(i); popadr(ad); valfilwm(ad);
                        fn := store[ad];
                        if not filbuff[fn] then
                          errore(FileBufferVariableUndefined);
                        for j := 1 to i do
                          write(bfiltable[fn], store[ad+fileidsize+j-1]);
                        filbuff[fn] := false;
                      end;
           43 (*fbv*): begin popadr(ad); valfil(ad);
                          fn := store[ad];
                          if fn = inputfn then putchr(ad+fileidsize, input^)
                          else if fn = prdfn then putchr(ad+fileidsize, prd^)
                          else if fn = commandfn then
                            putchr(ad+fileidsize, parse.chkchr(cmdhan))
                          else begin
                            if filstate[fn] = fread then
                            putchr(ad+fileidsize, filtable[fn]^)
                          end;
                          filbuff[fn] := true { validate buffer }
                        end;
           44 (*fvb*): begin popint(i); popadr(ad); valfil(ad);
                          fn := store[ad];
                          { load buffer only if in read mode, and buffer is
                            empty }
                          if (filstate[fn] = fread) and not filbuff[fn] then
                            begin
                              for j := 1 to i do begin
                                read(bfiltable[fn], store[ad+fileidsize+j-1]);
                                putdef(ad+fileidsize+j-1, true)
                              end
                            end;
                          filbuff[fn] := true
                        end;
           { extended Pascaline file handlers }
           46 (*asst*): begin popadr(ad1); popint(i); popadr(ad); valfil(ad); 
                         fn := store[ad]; clrfn(fl1);
                         for j := 1 to i do fl1[j] := chr(store[ad1+j-1]);
                         assign(filtable[fn], fl1); 
                         filanamtab[fn] := true
                       end;
           56 (*assb*): begin popadr(ad1); popint(i); popadr(ad); valfil(ad); 
                         fn := store[ad]; clrfn(fl1); 
                         for j := 1 to i do fl1[j] := chr(store[ad1+j-1]); 
                         assign(bfiltable[fn], fl1); 
                         filanamtab[fn] := true
                       end;
           47 (*clst*): begin popadr(ad); valfil(ad); fn := store[ad]; 
                         close(filtable[fn]); filstate[fn] := fclosed
                       end;
           57 (*clsb*): begin popadr(ad); valfil(ad); fn := store[ad]; 
                         close(bfiltable[fn]); filstate[fn] := fclosed
                       end;
           48 (*pos*): begin popint(i); popadr(ad); valfil(ad); fn := store[ad];
                         if i < 1 then errore(InvalidFilePosition); 
                         position(bfiltable[fn], i)
                       end;
           49 (*upd*): begin popadr(ad); valfil(ad); fn := store[ad]; 
                         update(bfiltable[fn]); filstate[fn] := fwrite;
                         filbuff[fn] := false
                       end;
           50 (*appt*): begin popadr(ad); valfil(ad); fn := store[ad]; 
                         append(filtable[fn]); filstate[fn] := fwrite;
                         filbuff[fn] := false
                       end;
           58 (*appb*): begin popadr(ad); valfil(ad); fn := store[ad]; 
                         append(bfiltable[fn]); filstate[fn] := fwrite;
                         filbuff[fn] := false
                       end;
           51 (*del*): begin popadr(ad1); popint(i); clrfn(fl1); 
                         for j := 1 to i do fl1[j] := chr(store[ad1+j-1]); 
                         delete(fl1) 
                       end;
           52 (*chg*): begin popadr(ad1); popint(i); popadr(ad); popint(l); 
                         clrfn(fl1); clrfn(fl2);
                         for j := 1 to i do fl1[j] := chr(store[ad1+j-1]);
                         for j := 1 to l do fl2[j] := chr(store[ad+j-1]); 
                         change(fl2, fl1) 
                       end;
           53 (*len*): begin popadr(ad); valfil(ad); fn := store[ad]; 
                         pshint(length(bfiltable[fn]))
                       end;
           54 (*loc*): begin popadr(ad); valfil(ad); fn := store[ad]; 
                         pshint(location(bfiltable[fn]))
                       end;
           55 (*exs*): begin popadr(ad1); popint(i); clrfn(fl1); 
                         for j := 1 to i do fl1[j] := chr(store[ad1+j-1]); 
                         pshint(ord(exists(fl1))) 
                       end;  
           59 (*hlt*): goto 99;
           60 (*ast*): begin popint(i); 
                         if i = 0 then errorv(ProgramCodeAssertion);
                       end;
           61 (*asts*): begin popadr(ad); popint(i); popint(j);
                         if j = 0 then errors(ad, i);
                       end;
           70(*rds*),
           76(*rdsf*): begin w := pmmaxint; fld := q = 76; 
                         if fld then popint(w); popadr(ad1); popint(i); 
                         popadr(ad); valfil(ad); fn := store[ad];
                         reads(fn, ad1, i, w, fld);
                       end;
           77(*rdsp*): begin popadr(ad1); popint(i); popadr(ad);
                         valfil(ad); fn := store[ad];
                         readsp(fn, ad1, i)
                       end;
           86(*rdsc*): begin popadr(ad1); popint(i); 
                         popadr(ad); valfil(ad); fn := store[ad];
                         readsc(fn, ad1, i)
                      end;
           78(*aeft*): begin popint(i); popadr(ad1); popadr(ad); valfil(ad); 
                         fn := store[ad]; clrfn(fl1);
                         for j := 1 to i do fl1[j] := chr(store[ad1+j-1]);
                         assignexternaltext(filtable[fn], fl1);
                         filanamtab[fn] := true
                       end;
           79(*aefb*): begin popint(i); popadr(ad1); popadr(ad); valfil(ad); 
                         fn := store[ad]; clrfn(fl1);
                         for j := 1 to i do fl1[j] := chr(store[ad1+j-1]);
                         assignexternalbin(bfiltable[fn], fl1);
                         filanamtab[fn] := true
                       end;
           80(*rdie*): begin w := maxint; popint(i); popadr(ad1); popadr(ad); 
                         readi(commandfn, i, w, false, 10); putint(ad, i);
                       end;
           81(*rdre*): begin w := maxint; popint(i); popadr(ad1); popadr(ad); 
                         readr(commandfn, r, w, false); putrel(ad, r);
                       end;
           2(*thw*):   begin popadr(ad1); mp := expmrk; sp := expstk; 
                         pc := expadr; popadr(ad2); pshadr(ad1); 
                         ep := getadr(mp+market) { get the mark ep }
                         { release to search vectors }
                       end;
           111(*sete*): begin popint(i) end; { noop for now }
           112(*wru*),
           113(*wuz*): begin popint(rd); popint(w); popint(i); popadr(ad);
                            lz := q = 113;
                            valfil(ad); fn := store[ad];
                            if (w < 1) and iso7185 then
                              errore(InvalidFieldSpecification);
                            if fn <= commandfn then case fn of
                                 outputfn: begin 
                                   writeu(output, i2u(i), w, rd, lz);
                                   newline := false end;
                                 prrfn: writeu(prr, i2u(i), w, rd, lz);
                                 errorfn: begin 
                                   writeu(output, i2u(i), w, rd, lz);
                                   newline := false end;
                                 listfn: begin 
                                   writeu(output, i2u(i), w, rd, lz);
                                   newline := false end;
                                 prdfn,inputfn,
                                 commandfn: errore(WriteOnReadOnlyFile)
                              end
                            else begin
                                if filstate[fn] <> fwrite then
                                   errore(FileModeIncorrect);
                                writeu(filtable[fn], i2u(i), w, rd, lz)
                            end
                      end;
           114(*rdu*),
           115(*rduf*): begin w := pmmaxint; fld := q = 115;
                           popint(rx); if fld then popint(w);
                           popadr(ad1); popadr(ad);
                           valfil(ad); fn := store[ad]; 
                           readu(fn, u, w, fld, rx);
                           putint(ad1, u2i(u))
                      end;
           116(*wrl*),
           117(*wlz*),
           118(*wrk*),
           119(*wkz*): begin popint(rd); popint(w); popadr(ad1); popadr(ad);
                            lz := (q = 117) or (q = 119);
                            { find the magnitude and sign }
                            lsgn := false;
                            if q <= 117 then begin
                              ll := getlng(ad1);
                              if ll < 0 then begin
                                if rd <> 10 then
                                  errore(NondecimalRadixOfNegative);
                                lsgn := true; ll := -(ll+1); lk := ll;
                                lk := lk+1
                              end else lk := ll
                            end else lk := getlcd(ad1);
                            valfil(ad); fn := store[ad];
                            if (w < 1) and iso7185 then
                              errore(InvalidFieldSpecification);
                            if fn <= commandfn then case fn of
                                 outputfn: begin 
                                   writek(output, lk, lsgn, w, rd, lz);
                                   newline := false end;
                                 prrfn: writek(prr, lk, lsgn, w, rd, lz);
                                 errorfn: begin 
                                   writek(output, lk, lsgn, w, rd, lz);
                                   newline := false end;
                                 listfn: begin 
                                   writek(output, lk, lsgn, w, rd, lz);
                                   newline := false end;
                                 prdfn,inputfn,
                                 commandfn: errore(WriteOnReadOnlyFile)
                              end
                            else begin
                                if filstate[fn] <> fwrite then
                                   errore(FileModeIncorrect);
                                writek(filtable[fn], lk, lsgn, w, rd, lz)
                            end
                      end;
           120(*rdl*),
           121(*rdlf*),
           122(*rdk*),
           123(*rdkf*): begin w := pmmaxint; fld := (q = 121) or (q = 123);
                           popint(rx); if fld then popint(w);
                           popadr(ad1); popadr(ad);
                           valfil(ad); fn := store[ad]; 
                           readk(fn, lk, lsgn, w, fld, rx, q <= 121);
                           if q <= 121 then begin
                             ll := lk; if lsgn then ll := -ll;
                             putlng(ad1, ll)
                           end else putlcd(ad1, lk)
                      end;
           124(*rsr*),
           125(*rsrf*): begin w := maxint; fld := q = 125; if fld then popint(w);
                           popadr(ad1); popadr(ad); 
                           valfil(ad); fn := store[ad];
                           readr(fn, r, w, fld); putsrl(ad1, r)
                      end;
                       
      end;(*case q*)
end;(*callsp*)

{ Set operations. A set is of any size in whole base sets of setsize bytes,
  each holding sethigh+1 members from member 0 up, and each instruction gives
  the sizes of its sets. The part of a set past its size reads as empty. }

{ get base set number n of the set at a, of size l }
procedure setget(a: address; l, n: integer; var s: settype);
begin
  if n*setsize < l then getset(a+n*setsize, s) else s := []
end;

{ make the set at a, of size l, of the members lo to hi }
procedure setrng(a: address; l: integer; lo, hi: integer);
var n, b, x, y, t: integer; s: settype;
begin
  if lo > hi then begin t := lo; lo := hi; hi := t end;
  if (lo < 0) or (hi >= l div setsize*(sethigh+1)) then
    errorv(SetElementOutOfRange);
  for n := 0 to l div setsize-1 do begin
    b := n*(sethigh+1); s := [];
    x := lo; if x < b then x := b;
    y := hi; if y > b+sethigh then y := b+sethigh;
    if x <= y then s := [x-b..y-b];
    putset(a+n*setsize, s)
  end
end;

{ find if i is a member of the set at a, of size l }
function setinn(a: address; l: integer; i: integer): boolean;
var s: settype;
begin
  setinn := false;
  if (i >= 0) and (i < l div setsize*(sethigh+1)) then begin
    getset(a+i div (sethigh+1)*setsize, s);
    setinn := i mod (sethigh+1) in s
  end
end;

{ place the union (1), intersection (2) or difference (3) of the sets at a
  and b in the set at d }
procedure setopr(op: integer; d: address; dl: integer; a: address;
                 al: integer; b: address; bl: integer);
var n: integer; s1, s2: settype;
begin
  for n := 0 to dl div setsize-1 do begin
    setget(a, al, n, s1); setget(b, bl, n, s2);
    if op = 1 then s1 := s1+s2
    else if op = 2 then s1 := s1*s2
    else s1 := s1-s2;
    putset(d+n*setsize, s1)
  end
end;

{ find if the sets at a and b are equal (1), or a includes b (2) }
function setcmp(op: integer; a: address; al: integer; b: address;
                bl: integer): boolean;
var n, m: integer; s1, s2: settype; r: boolean;
begin
  r := true; m := al; if bl > m then m := bl;
  for n := 0 to m div setsize-1 do begin
    setget(a, al, n, s1); setget(b, bl, n, s2);
    if op = 1 then begin if s1 <> s2 then r := false end
    else if not (s1 >= s2) then r := false
  end;
  setcmp := r
end;

{ check the set at a, of size l, has no member outside lo to hi }
procedure setchk(a: address; l: integer; lo, hi: integer);
var n, j, b: integer; s: settype;
begin
  for n := 0 to l div setsize-1 do begin
    getset(a+n*setsize, s); b := n*(sethigh+1);
    if s <> [] then
      for j := setlow to sethigh do
        if j in s then
          if (j+b < lo) or (j+b > hi) then errorv(SetElementOutOfRange)
  end
end;

procedure sinins;
var ad,ad1,ad2,ad3,ad4: address; b: boolean; i,j,i1,i2 : integer; c1: char;
    i3,i4: integer; r1,r2: real; b1: boolean; s1,s2: settype;
    u1,u2: cardinal; ln1,ln2: linteger; lk1,lk2: lcardinal; 
    a1,a2,a3: address;
begin
  if pc >= pctop then errorv(PCOutOfRange);
  
  { uncomment for instruction trace }
  {
  wrtnum(output, pc, 16, maxdigh, true);
  write('/');
  wrtnum(output, sp, 16, maxdigh, true);
  write(' ');
  wrtnum(output, getbyt(pc), 16, 2, true);
  writeln;
  }

  { fetch instruction from byte store }
  getop;
  
  (*execute*)

  case mi(op) of

    pi_lodi: begin getp; getq; pshint(getint(getadr(mp-p*ptrsize)+q)) end;
    pi_lodx: begin getp; getq; pshint(getbyt(getadr(mp-p*ptrsize)+q)) end;
    pi_loda: begin getp; getq; pshadr(getadr(getadr(mp-p*ptrsize)+q)) end;
    pi_lodr: begin getp; getq; pshrel(getrel(getadr(mp-p*ptrsize)+ q)) end;
    pi_lods: begin getp; getq; pshadr(getadr(mp-p*ptrsize)+q) end;

    pi_ldoi: begin getq; pshint(getint(q)) end;
    pi_ldox: begin getq; pshint(getbyt(q)) end;
    pi_ldoa: begin getq; pshadr(getadr(q)) end;
    pi_ldor: begin getq; pshrel(getrel(q)) end;
    pi_ldos: begin getq; pshadr(q) end;

    pi_stri: begin getp; getq; popint(i); putint(getadr(mp-p*ptrsize)+q, i) end;
    pi_strx: begin getp; getq; popint(i); putbyt(getadr(mp-p*ptrsize)+q, i) end;
    pi_stra: begin getp; getq; popadr(ad); putadr(getadr(mp-p*ptrsize)+q, ad) end;
    pi_strr: begin getp; getq; poprel(r1); putrel(getadr(mp-p*ptrsize)+q, r1) end;
    pi_strs: begin getp; getq; popadr(ad); getset(ad, s1); putset(getadr(mp-p*ptrsize)+q, s1) end;
    pi_strb: begin getp; getq; popint(i1); b1 := i1 <> 0;
                        putbol(getadr(mp-p*ptrsize)+q, b1) end;

    pi_sroi: begin getq; popint(i); putint(q, i) end;
    pi_srox: begin getq; popint(i); putbyt(q, i) end;
    pi_sroa: begin getq; popadr(ad); putadr(q, ad) end;
    pi_sror: begin getq; poprel(r1); putrel(q, r1) end;
    pi_sros: begin getq; popadr(ad); getset(ad, s1); putset(q, s1) end;
    pi_srob: begin getq; popint(i1); b1 := i1 <> 0; putbol(q, b1) end;

    pi_lda: begin getp; getq; pshadr(getadr(mp-p*ptrsize)+q) end;
    pi_lao: begin getq; pshadr(q) end;

    pi_stoi: begin popint(i); popadr(ad); putint(ad, i) end;
    pi_stox: begin popint(i); popadr(ad); putbyt(ad, i) end;
    pi_stoa: begin popadr(ad1); popadr(ad); putadr(ad, ad1) end;
    pi_stor: begin poprel(r1); popadr(ad); putrel(ad, r1) end;
    pi_stos: begin popadr(ad); getset(ad, s1); popadr(ad1); putset(ad1, s1) end;
    pi_stob: begin popint(i1); b1 := i1 <> 0; popadr(ad); putbol(ad, b1)
                  end;

    pi_stom: begin getq; getq1; ad1 := getadr(sp+q1); ad2 := sp;
                    for i := 0 to q-1 do begin
                      store[ad1+i] := store[ad2+i]; putdef(ad1+i, getdef(ad2+i))
                    end;
                    sp := sp+q1+adrsize
                  end;
    pi_ctb: begin getq; getq1; popadr(ad1); ad2 := sp;
                    for i := 0 to q-1 do begin
                      store[ad1+i] := store[ad2+i]; putdef(ad1+i, getdef(ad2+i))
                    end;
                    sp := sp+q1; pshadr(ad1)
                  end;

    pi_sfs: begin getq; getq1; popadr(ad1); ad2 := sp;
                    for i := 0 to q-1 do begin
                      store[ad1+i] := store[ad2+i]; putdef(ad1+i, getdef(ad2+i))
                    end;
                    sp := sp+q1
                  end;

    pi_ldcc: begin pshint(ord(getchr(pc))); pc := pc+1 end;
    pi_ldcb: begin pshint(ord(getbol(pc))); pc := pc+1 end;
    pi_ldci: begin i := getint(pc); pc := pc+intsize; pshint(i) end;
    pi_ldcn: pshadr(nilval) (* load nil *) ;
    pi_ldcr: begin getq; pshrel(getrel(q)) end;
    pi_ldcs: begin getq; pshadr(q) end;

    pi_indi: begin getq; popadr(ad); pshint(getint(ad+q)) end;
    pi_indx: begin getq; popadr(ad); pshint(getbyt(ad+q)) end;
    pi_inda: begin getq; popadr(ad); ad1 := getadr(ad+q);
                        pshadr(ad1) end;
    pi_indr: begin getq; popadr(ad); pshrel(getrel(ad+q)) end;
    pi_inds: begin getq; popadr(ad); pshadr(ad+q) end;

    pi_inci: begin getq; popint(i1);
                   if dochkovf then if (i1<0) = (q<0) then
                      if maxint-abs(i1) < abs(q) then
                        errore(IntegerValueOverflow);
                   pshint(i1+q)
                   end;
    pi_inca: begin getq; popadr(a1); pshadr(a1+q) end;

    pi_sfr: begin getq;
                   { allocate function result as zeros }
                   for j := 1 to q div intsize do pshint(0);
                   { set function result undefined }
                   for j := 1 to q do putdef(sp+j-1, false)
                 end;
    pi_mst: begin getp; getq; getq1;
                  pshadr(0); { place current ep }
                  pshadr(0); { place bottom of stack }
                  pshadr(ep); { previous ep }
                  pshadr(mp); { save old mp on stack }
                  ad1 := mp; { save old mp }
                  mp := sp; { set new mp }
                  { copy old display to stack }
                  for i := 1 to p do begin ad1 := ad1-ptrsize; pshadr(getadr(ad1)) end;
                  pshadr(mp); { push new mp to complete display } 
                  ad := sp-q; (*q = length of dataseg*)
                  if ad <= np then errorv(StoreOverflow);
                  { clear allocated memory and set undefined }
                  while sp > ad do 
                    begin sp := sp-1; store[sp] := 0; putdef(sp, false) end;
                  putadr(mp+marksb, sp); { set bottom of stack }
                  ep := sp-q1; if ep <= np then errorv(StoreOverFlow);
                  putadr(mp+market, ep) { place current ep }
                end;

    pi_cup,
    pi_cuf: begin (*q=entry point*)
                 getq; pshadr(pc); pc := q
                end;

    pi_cuv,
    pi_cvf: begin (*q=vector entry point*)
                 getq; pshadr(pc); pc := getadr(q)
                end;

    pi_suv: begin getq; getq1; putadr(q1, q) end;

    { For characters and booleans, need to clean 8 bit results because
      only the lower 8 bits were stored to. }
    pi_retc: begin getq;
                   ep := getadr(mp+markep);
                   sp := mp; { index old mark }
                   popadr(mp); { restore old mp }
                   sp := sp+marksize; { skip mark }
                   popadr(pc); { load return address }
                   sp := sp+q; { remove parameters }
                   { clean result }
                   putint(sp, ord(getchr(sp)))
                 end;
    pi_rets,
    pi_reta: begin getq;
                   ep := getadr(mp+markep);
                   sp := mp; { index old mp }
                   popadr(mp); { restore old mp }
                   sp := sp+marksize; { skip mark }
                   popadr(pc); { load return address }
                   sp := sp+q { remove parameters and mark }
                 end;

    pi_retm: begin getq;
                   ep := getadr(mp+markep);
                   sp := mp; { index old mp }
                   popadr(mp); { restore old mp }
                   sp := sp+marksize; { skip mark }
                   popadr(pc); { load return address }
                   sp := sp+q { remove parameters }
                 end;
               
    pi_csp: begin q := store[pc]; pc := pc+1; callsp end;

    pi_ixa: begin getq; popint(i); popadr(a1); pshadr(q*i+a1) end;

    pi_equi: begin popint(i2); popint(i1); pshint(ord(i1=i2)) end;
    pi_equr: begin poprel(r2); poprel(r1); pshint(ord(r1=r2)) end;
    pi_equs: begin getq; getq1; popadr(ad1); popadr(ad);
                   pshint(ord(setcmp(1, ad, q, ad1, q1))) end;
    pi_equm: begin getq; popadr(a2); popadr(a1); compare(b, a1, a2);
                        pshint(ord(b)) end;
    pi_equv: begin popadr(a2); popint(i); q := i; popadr(a1); popint(i1);
                        compare(b, a1, a2); pshint(ord(b)) end;

    pi_neqi: begin popint(i2); popint(i1); pshint(ord(i1<>i2)) end;
    pi_neqr: begin poprel(r2); poprel(r1); pshint(ord(r1<>r2)) end;
    pi_neqs: begin getq; getq1; popadr(ad1); popadr(ad);
                   pshint(ord(not setcmp(1, ad, q, ad1, q1))) end;
    pi_neqm: begin getq; popadr(a2); popadr(a1); compare(b, a1, a2);
                        pshint(ord(not b)) end;
    pi_neqv: begin popadr(a2); popint(i); q := i; popadr(a1); popint(i1);
                        compare(b, a1, a2); pshint(ord(not b)) end;

    pi_geqi: begin popint(i2); popint(i1); pshint(ord(i1>=i2)) end;
    pi_geqr: begin poprel(r2); poprel(r1); pshint(ord(r1>=r2)) end;
    pi_geqs: begin getq; getq1; popadr(ad1); popadr(ad);
                   pshint(ord(setcmp(2, ad, q, ad1, q1))) end;
    pi_geqm: begin getq; popadr(a2); popadr(a1); compare(b, a1, a2);
                        pshint(ord(b or (store[a1] >= store[a2])))
                  end;
    pi_geqv: begin popadr(a2); popint(i); q := i; popadr(a1); popint(i1);
                        compare(b, a1, a2);
                        pshint(ord(b or (store[a1] >= store[a2]))) end;

    pi_grti: begin popint(i2); popint(i1); pshint(ord(i1>i2)) end;
    pi_grtr: begin poprel(r2); poprel(r1); pshint(ord(r1>r2)) end;
    pi_grts: errorv(SetInclusion);
    pi_grtm: begin getq; popadr(a2); popadr(a1); compare(b, a1, a2);
                        pshint(ord(not b and (store[a1] > store[a2])))
                  end;
    pi_grtv: begin popadr(a2); popint(i); q := i; popadr(a1); popint(i1);
                        compare(b, a1, a2);
                        pshint(ord(not b and (store[a1] > store[a2]))) end;

    pi_leqi: begin popint(i2); popint(i1); pshint(ord(i1<=i2)) end;
    pi_leqr: begin poprel(r2); poprel(r1); pshint(ord(r1<=r2)) end;
    pi_leqs: begin getq; getq1; popadr(ad1); popadr(ad);
                   pshint(ord(setcmp(2, ad1, q1, ad, q))) end;
    pi_leqm: begin getq; popadr(a2); popadr(a1); compare(b, a1, a2);
                        pshint(ord(b or (store[a1] <= store[a2])))
                  end;
    pi_leqv: begin popadr(a2); popint(i); q := i; popadr(a1); popint(i1);
                        compare(b, a1, a2);
                        pshint(ord(b or (store[a1] <= store[a2]))) end;

    pi_lesi: begin popint(i2); popint(i1); pshint(ord(i1<i2)) end;
    pi_lesr: begin poprel(r2); poprel(r1); pshint(ord(r1<r2)) end;
    pi_less: errorv(SetInclusion);
    pi_lesm: begin getq; popadr(a2); popadr(a1); compare(b, a1, a2);
                        pshint(ord(not b and (store[a1] < store[a2])))
                  end;
    pi_lesv: begin popadr(a2); popint(i); q := i; popadr(a1); popint(i1);
                        compare(b, a1, a2);
                        pshint(ord(not b and (store[a1] < store[a2]))) end;

    pi_ujp: begin getq; pc := q end;
    pi_fjp: begin getq; popint(i); if i = 0 then pc := q end;
    pi_xjp: begin getq; popint(i1); pc := i1*ujplen+q end;

    pi_chka,
    pi_ckla: begin getq; popadr(a1); pshadr(a1);
                       {     0 = assign pointer including nil
                         Not 0 = assign pointer from heap address }
                       if a1 = 0 then
                          { if zero, but not nil, it's never been assigned }
                          errorv(UninitializedPointer)
                       else if (q <> 0) and (a1 = nilval) then
                          { q <> 0 means deref, and it was nil
                            (which is not zero) }
                          errorv(DereferenceOfNilPointer)
                       else if ((a1 < gbtop) or (a1 >= np)) and
                               (a1 <> nilval) then
                          { outside heap space (which could have
                            contracted!) }
                          errorv(BadPointerValue)
                       else if (dochkrpt or donorecpar) and 
                               (a1 <> nilval) then begin
                         { perform use of freed space check }
                         if isfree(a1) then
                           { attempt to dereference or assign a freed
                             block }
                           errorv(PointerUsedAfterDispose)
                       end
                 end;
    pi_chks: begin getq; getq1; popadr(ad); pshadr(ad);
                   setchk(ad, q1, getint(q), getint(q+intsize)) end;
    pi_chki: begin getq; popint(i1); pshint(i1);
                  if (i1 < getint(q)) or (i1 > getint(q+intsize)) then
                  errore(ValueOutOfRange)
                end;

    pi_chku: begin getq; popint(i1); pshint(i1);
                  if (i2u(i1) < i2u(getint(q))) or
                     (i2u(i1) > i2u(getint(q+intsize))) then
                  errore(ValueOutOfRange)
                end;
    pi_adu: begin popint(i2); popint(i1);
                  uadd(i2u(i1), i2u(i2), u1, b1);
                  if dochkovf then if b1 then errore(IntegerValueOverflow);
                  pshint(u2i(u1)) end;
    pi_sbu: begin popint(i2); popint(i1);
                  usub(i2u(i1), i2u(i2), u1, b1);
                  if dochkovf then if b1 then errore(IntegerValueOverflow);
                  pshint(u2i(u1)) end;
    pi_mpu: begin popint(i2); popint(i1); u1 := i2u(i1); u2 := i2u(i2);
                  { note the overflow is always checked, since the host
                    cannot multiply without it }
                  if u1 <> 0 then if u2 > umax div u1 then
                    errore(IntegerValueOverflow);
                  pshint(u2i(u1*u2)) end;
    pi_dvu: begin popint(i2); popint(i1); u1 := i2u(i1); u2 := i2u(i2);
                  if u2 = 0 then errore(ZeroDivide);
                  pshint(u2i(u1 div u2)) end;
    pi_mdu: begin popint(i2); popint(i1); u1 := i2u(i1); u2 := i2u(i2);
                  if u2 = 0 then errore(InvalidDivisorToMod);
                  pshint(u2i(u1 mod u2)) end;
    pi_fltu: begin popint(i1); u1 := i2u(i1); r1 := u1; pshrel(r1) end;
    pi_flou: begin poprel(r1); popint(i1); u1 := i2u(i1); r2 := u1;
                   pshrel(r2); pshrel(r1) end;
    pi_grtu: begin popint(i2); popint(i1); 
                   pshint(ord(i2u(i1)>i2u(i2))) end;
    pi_gequ: begin popint(i2); popint(i1); 
                   pshint(ord(i2u(i1)>=i2u(i2))) end;
    pi_lesu: begin popint(i2); popint(i1); 
                   pshint(ord(i2u(i1)<i2u(i2))) end;
    pi_lequ: begin popint(i2); popint(i1); 
                   pshint(ord(i2u(i1)<=i2u(i2))) end;
    pi_andu: begin popint(i2); popint(i1);
                   pshint(u2i(uand(i2u(i1), i2u(i2)))) end;
    pi_ioru: begin popint(i2); popint(i1);
                   pshint(u2i(uor(i2u(i1), i2u(i2)))) end;
    pi_xoru: begin popint(i2); popint(i1);
                   pshint(u2i(uxor(i2u(i1), i2u(i2)))) end;

    pi_cks: pshint(0);
    pi_ckvi: begin getq; popint(i2); popint(i1);
                    pshint(i1); pshint(ord((i1 = q) or (i2 <> 0)));
                  end;
    pi_cke: begin popint(i2); popint(i1);
                    if i2 = 0 then errorv(VariantNotActive)
                  end;

    pi_inv: begin popadr(ad); putdef(ad, false) end;

    pi_adi: begin popint(i2); popint(i1);
                  if dochkovf then if (i1<0) = (i2<0) then
                    if maxint-abs(i1) < abs(i2) then
                      errore(IntegerValueOverflow);
                pshint(i1+i2) end;
    pi_adr: begin poprel(r2); poprel(r1); pshrel(r1+r2) end;
    pi_sbi: begin popint(i2); popint(i1);
                  if dochkovf then if (i1<0) <> (i2<0) then
                    if maxint-abs(i1) < abs(i2) then
                      errore(IntegerValueOverflow);
                pshint(i1-i2) end;
    pi_sbr: begin poprel(r2); poprel(r1); pshrel(r1-r2) end;
    pi_sgs: begin getq; popadr(ad); popint(i1);
                  setrng(ad, q, i1, i1); pshadr(ad) end;
    pi_flt: begin popint(i1); pshrel(i1) end;

    { note that flo implies the tos is float as well }
    pi_flo: begin poprel(r1); popint(i1); pshrel(i1); pshrel(r1) end;

    pi_trc: begin poprel(r1);
                  if dochkovf then if (r1 < -maxint) or (r1 > maxint) then
                    errore(RealArgumentTooLarge);
                  pshint(trunc(r1)) end;
    pi_ngi: begin popint(i1); pshint(-i1) end;
    pi_ngr: begin poprel(r1); pshrel(-r1) end;
    pi_sqi: begin popint(i1);
                if dochkovf then if i1 <> 0 then
                  if abs(i1) > maxint div abs(i1) then
                    errore(IntegerValueOverflow);
                pshint(sqr(i1)) end;
    pi_sqr: begin poprel(r1); pshrel(sqr(r1)) end;
    pi_abi: begin popint(i1); pshint(abs(i1)) end;
    pi_abr: begin poprel(r1); pshrel(abs(r1)) end;
    pi_notb: begin popint(i1); b1 := i1 <> 0; pshint(ord(not b1)) end;
    pi_noti: begin popint(i1);
                      if i1 < 0 then errore(BooleanOperatorOfNegative);
                      pshint(bnot(i1)) end;
    pi_and: begin popint(i2);
                      if i2 < 0 then errore(BooleanOperatorOfNegative);
                      popint(i1); 
                      if i1 < 0 then errore(BooleanOperatorOfNegative);
                      pshint(band(i1, i2)) end;
    pi_ior: begin popint(i2);
                      if i2 < 0 then errore(BooleanOperatorOfNegative);
                      popint(i1);
                      if i1 < 0 then errore(BooleanOperatorOfNegative);
                      pshint(bor(i1, i2)) end;
    pi_xor: begin popint(i2);
                      if i2 < 0 then errore(BooleanOperatorOfNegative);
                      popint(i1); b1 := i1 <> 0;
                      if i1 < 0 then errore(BooleanOperatorOfNegative);
                      pshint(bxor(i1, i2)) end;
    pi_dif: begin getq; getq1; getq2; popadr(ad); popadr(ad2); popadr(ad1);
                  setopr(3, ad, q2, ad1, q, ad2, q1); pshadr(ad) end;
    pi_int: begin getq; getq1; getq2; popadr(ad); popadr(ad2); popadr(ad1);
                  setopr(2, ad, q2, ad1, q, ad2, q1); pshadr(ad) end;
    pi_uni: begin getq; getq1; getq2; popadr(ad); popadr(ad2); popadr(ad1);
                  setopr(1, ad, q2, ad1, q, ad2, q1); pshadr(ad) end;
    pi_inn: begin getq; popadr(ad); popint(i1);
                  pshint(ord(setinn(ad, q, i1))) end;
    pi_mod: begin popint(i2); popint(i1);
                  if dochkovf then if i2 <= 0 then 
                    errore(InvalidDivisorToMod);
                  pshint(i1 mod i2) end;
    pi_odd: begin popint(i1); pshint(ord(odd(i1))) end;
    pi_mpi: begin popint(i2); popint(i1);
                  if dochkovf then if (i1 <> 0) and (i2 <> 0) then
                    if abs(i1) > maxint div abs(i2) then
                      errore(IntegerValueOverflow);
                  pshint(i1*i2) end;
    pi_mpr: begin poprel(r2); poprel(r1); pshrel(r1*r2) end;
    pi_dvi: begin popint(i2); popint(i1);
                      if dochkovf then if i2 = 0 then errore(ZeroDivide);
                      pshint(i1 div i2) end;
    pi_dvr: begin poprel(r2); poprel(r1);
                      if dochkovf then if r2 = 0.0 then errore(ZeroDivide);
                      pshrel(r1/r2) end;
    pi_mov: begin getq; popint(i2); popint(i1);
                 for i3 := 0 to q-1 do
                   begin store[i1+i3] := store[i2+i3];
                         putdef(i1+i3, getdef(i2+i3)) end;
                 (* q is a number of storage units *)
                end;
    pi_lca: begin getq; pshadr(q) end;

    pi_deci: begin getq; popint(i1);
                    if dochkovf then if (i1<0) <> (q<0) then
                      if maxint-abs(i1) < abs(q) then
                        errore(IntegerValueOverflow);
                    pshint(i1-q) end;

    pi_stp: stopins := true;

    { Long integer and long cardinal. The operands are the addresses of
      them, and the address for a long result is the last operand, and is
      left as the result. }
    pi_adl: begin popadr(ad3); popadr(ad2); popadr(ad1);
                  putlng(ad3, lngadd(getlng(ad1), getlng(ad2)));
                  pshadr(ad3) end;
    pi_sbl: begin popadr(ad3); popadr(ad2); popadr(ad1);
                  putlng(ad3, lngsub(getlng(ad1), getlng(ad2)));
                  pshadr(ad3) end;
    pi_mpl: begin popadr(ad3); popadr(ad2); popadr(ad1);
                  putlng(ad3, lngmul(getlng(ad1), getlng(ad2)));
                  pshadr(ad3) end;
    pi_dvl: begin popadr(ad3); popadr(ad2); popadr(ad1);
                  ln1 := getlng(ad1); ln2 := getlng(ad2);
                  if ln2 = 0 then errore(ZeroDivide);
                  lngchk(ln1); lngchk(ln2);
                  putlng(ad3, ln1 div ln2); pshadr(ad3) end;
    pi_mdl: begin popadr(ad3); popadr(ad2); popadr(ad1);
                  ln1 := getlng(ad1); ln2 := getlng(ad2);
                  if ln2 <= 0 then errore(InvalidDivisorToMod);
                  putlng(ad3, ln1 mod ln2); pshadr(ad3) end;
    pi_adk: begin popadr(ad3); popadr(ad2); popadr(ad1);
                  lk1 := getlcd(ad1); lk2 := getlcd(ad2);
                  if lk2 > lcdmax-lk1 then errore(IntegerValueOverflow);
                  putlcd(ad3, lk1+lk2); pshadr(ad3) end;
    pi_sbk: begin popadr(ad3); popadr(ad2); popadr(ad1);
                  lk1 := getlcd(ad1); lk2 := getlcd(ad2);
                  if lk2 > lk1 then errore(IntegerValueOverflow);
                  putlcd(ad3, lk1-lk2); pshadr(ad3) end;
    pi_mpk: begin popadr(ad3); popadr(ad2); popadr(ad1);
                  lk1 := getlcd(ad1); lk2 := getlcd(ad2);
                  if lk1 <> 0 then if lk2 > lcdmax div lk1 then
                    errore(IntegerValueOverflow);
                  putlcd(ad3, lk1*lk2); pshadr(ad3) end;
    pi_dvk: begin popadr(ad3); popadr(ad2); popadr(ad1);
                  lk1 := getlcd(ad1); lk2 := getlcd(ad2);
                  if lk2 = 0 then errore(ZeroDivide);
                  putlcd(ad3, lk1 div lk2); pshadr(ad3) end;
    pi_mdk: begin popadr(ad3); popadr(ad2); popadr(ad1);
                  lk1 := getlcd(ad1); lk2 := getlcd(ad2);
                  if lk2 = 0 then errore(InvalidDivisorToMod);
                  putlcd(ad3, lk1 mod lk2); pshadr(ad3) end;
    pi_anl: begin popadr(ad3); popadr(ad2); popadr(ad1);
                  u1 := uand(i2u(getint(ad1)), i2u(getint(ad2)));
                  u2 := uand(i2u(getint(ad1+intsize)),
                             i2u(getint(ad2+intsize)));
                  putint(ad3, u2i(u1)); putint(ad3+intsize, u2i(u2));
                  pshadr(ad3) end;
    pi_orl: begin popadr(ad3); popadr(ad2); popadr(ad1);
                  u1 := uor(i2u(getint(ad1)), i2u(getint(ad2)));
                  u2 := uor(i2u(getint(ad1+intsize)),
                            i2u(getint(ad2+intsize)));
                  putint(ad3, u2i(u1)); putint(ad3+intsize, u2i(u2));
                  pshadr(ad3) end;
    pi_xrl: begin popadr(ad3); popadr(ad2); popadr(ad1);
                  u1 := uxor(i2u(getint(ad1)), i2u(getint(ad2)));
                  u2 := uxor(i2u(getint(ad1+intsize)),
                             i2u(getint(ad2+intsize)));
                  putint(ad3, u2i(u1)); putint(ad3+intsize, u2i(u2));
                  pshadr(ad3) end;
    pi_ngl: begin popadr(ad2); popadr(ad1); ln1 := getlng(ad1);
                  lngchk(ln1); putlng(ad2, -ln1); pshadr(ad2) end;
    pi_abl: begin popadr(ad2); popadr(ad1); ln1 := getlng(ad1);
                  lngchk(ln1); putlng(ad2, abs(ln1)); pshadr(ad2) end;
    pi_eql: begin popadr(ad2); popadr(ad1);
                  pshint(ord((getint(ad1) = getint(ad2)) and
                             (getint(ad1+intsize) = getint(ad2+intsize))))
            end;
    pi_gtl: begin popadr(ad2); popadr(ad1);
                  i1 := getint(ad1+intsize); i2 := getint(ad2+intsize);
                  pshint(ord((i1 > i2) or
                             ((i1 = i2) and
                              (i2u(getint(ad1)) > i2u(getint(ad2))))))
            end;
    pi_gtk: begin popadr(ad2); popadr(ad1);
                  u1 := i2u(getint(ad1+intsize));
                  u2 := i2u(getint(ad2+intsize));
                  pshint(ord((u1 > u2) or
                             ((u1 = u2) and
                              (i2u(getint(ad1)) > i2u(getint(ad2))))))
            end;
    pi_sxl: begin popadr(ad1); popint(i1); putint(ad1, i1);
                  if i1 < 0 then putint(ad1+intsize, -1)
                  else putint(ad1+intsize, 0);
                  pshadr(ad1) end;
    pi_zxl: begin popadr(ad1); popint(i1); putint(ad1, i1);
                  putint(ad1+intsize, 0); pshadr(ad1) end;
    pi_lti: begin popadr(ad1); i1 := getint(ad1);
                  i2 := getint(ad1+intsize);
                  if not (((i2 = 0) and (i1 >= 0)) or
                          ((i2 = -1) and (i1 < 0))) then
                    errore(ValueOutOfRange);
                  pshint(i1) end;
    pi_ltu,
    pi_ktu: begin popadr(ad1); i1 := getint(ad1);
                  if getint(ad1+intsize) <> 0 then errore(ValueOutOfRange);
                  pshint(i1) end;
    pi_kti: begin popadr(ad1); i1 := getint(ad1);
                  if (getint(ad1+intsize) <> 0) or (i1 < 0) then
                    errore(ValueOutOfRange);
                  pshint(i1) end;
    pi_ltk: begin popadr(ad1);
                  if getint(ad1+intsize) < 0 then errore(ValueOutOfRange);
                  pshadr(ad1) end;
    pi_fll: begin popadr(ad1); ln1 := getlng(ad1); r1 := ln1;
                  pshrel(r1) end;
    pi_flk: begin popadr(ad1); lk1 := getlcd(ad1); r1 := lk1;
                  pshrel(r1) end;
    pi_mkl: begin popadr(ad1); popint(i2); popint(i1); putint(ad1, i1);
                  putint(ad1+intsize, i2); pshadr(ad1) end;

    { sreal: four bytes in store, a real on the stack. The results are
      rounded to the value an sreal holds. }
    pi_lodrs: begin getp; getq; pshrel(getsrl(getadr(mp-p*ptrsize)+ q)) end;
    pi_ldors: begin getq; pshrel(getsrl(q)) end;
    pi_strrs: begin getp; getq; poprel(r1); putsrl(getadr(mp-p*ptrsize)+q, r1) end;
    pi_srors: begin getq; poprel(r1); putsrl(q, r1) end;
    pi_indrs: begin getq; popadr(ad); pshrel(getsrl(ad+q)) end;
    pi_stors: begin poprel(r1); popadr(ad); putsrl(ad, r1) end;
    pi_adrs: begin poprel(r2); poprel(r1); pshrel(rndsrl(r1+r2)) end;
    pi_sbrs: begin poprel(r2); poprel(r1); pshrel(rndsrl(r1-r2)) end;
    pi_mprs: begin poprel(r2); poprel(r1); pshrel(rndsrl(r1*r2)) end;
    pi_dvrs: begin poprel(r2); poprel(r1);
                      if dochkovf then if r2 = 0.0 then errore(ZeroDivide);
                      pshrel(rndsrl(r1/r2)) end;
    pi_sqrs: begin poprel(r1); pshrel(rndsrl(sqr(r1))) end;
    pi_flts: begin popint(i1); pshrel(fltsrl(i1)) end;
    pi_flos: begin poprel(r1); popint(i1); pshrel(fltsrl(i1)); pshrel(r1) end;
    pi_nrrs: begin poprel(r1); pshrel(rndsrl(r1)) end;

    { Saturated add, subtract and multiply. A result that would overflow
      is the limit of the word on that side: maxint or -maxint-1 for
      integer, the maximum or 0 for cardinal. }
    pi_adsi: begin popint(i2); popint(i1); b1 := false;
                   if (i1<0) = (i2<0) then b1 := maxint-abs(i1) < abs(i2);
                   if b1 then begin
                     if i1 < 0 then pshint(-maxint-1) else pshint(maxint)
                   end else pshint(i1+i2) end;
    pi_sbsi: begin popint(i2); popint(i1); b1 := false;
                   if (i1<0) <> (i2<0) then b1 := maxint-abs(i1) < abs(i2);
                   if b1 then begin
                     if i1 < 0 then pshint(-maxint-1) else pshint(maxint)
                   end else pshint(i1-i2) end;
    pi_mpsi: begin popint(i2); popint(i1); b1 := false;
                   if (i1 <> 0) and (i2 <> 0) then
                     b1 := abs(i1) > maxint div abs(i2);
                   if b1 then begin
                     if (i1<0) = (i2<0) then pshint(maxint) else pshint(-maxint-1)
                   end else pshint(i1*i2) end;
    pi_adsu: begin popint(i2); popint(i1);
                   uadd(i2u(i1), i2u(i2), u1, b1);
                   if b1 then u1 := umax;
                   pshint(u2i(u1)) end;
    pi_sbsu: begin popint(i2); popint(i1);
                   usub(i2u(i1), i2u(i2), u1, b1);
                   if b1 then u1 := 0;
                   pshint(u2i(u1)) end;
    pi_mpsu: begin popint(i2); popint(i1); u1 := i2u(i1); u2 := i2u(i2);
                   b1 := false;
                   if u1 <> 0 then b1 := u2 > umax div u1;
                   if b1 then pshint(u2i(umax)) else pshint(u2i(u1*u2)) end;
    pi_ordi: ; { ord is a no-op }

    pi_chr: ; { chr is a no-op }

    pi_ujc: errorv(InvalidCase);
    pi_rnd: begin poprel(r1);
                  if dochkovf then if (r1 < -(maxint+0.5)) or (r1 > maxint+0.5) then
                    errore(RealArgumentTooLarge);
                  pshint(round(r1)) end;
    pi_pck: begin getq; getq1; popadr(a3); popadr(a2); popadr(a1);
                 if a2+q > q1 then errore(PackElementsOutOfBounds);
                 for i4 := 0 to q-1 do begin chkdef(a1+a2);
                    store[a3+i4] := store[a1+a2];
                    putdef(a3+i4, getdef(a1+a2));
                    a2 := a2+1
                 end
               end;
    pi_upk: begin getq; getq1; popadr(a3); popadr(a2); popadr(a1);
                 if a3+q > q1 then errore(UnpackElementsOutOfBounds);
                 for i4 := 0 to q-1 do begin chkdef(a1+i4);
                    store[a2+a3] := store[a1+i4];
                    putdef(a2+a3, getdef(a1+i4));
                    a3 := a3+1
                 end
               end;

    pi_rgs: begin getq; popadr(ad); popint(i2); popint(i1);
                  setrng(ad, q, i1, i2); pshadr(ad) end;
    pi_ipj: begin getp; getq; pc := q;
                 mp := getadr(mp-p*ptrsize); { index the mark to restore }
                 sp := getadr(mp+marksb); { get the stack bottom }
                 ep := getadr(mp+market) { get the mark ep }
               end;
    pi_cip,
    pi_cif: begin popadr(ad); ad1 := mp;
                mp := getadr(ad+1*ptrsize); pshadr(pc); pc := getadr(ad)
              end;
    { restore frame after indirect call: q is the static distance from the
      post-call stack position back to the caller's own mark (the native
      generator preserves the frame in a register instead) }
    pi_rip: begin getq; mp := sp+q end;
    pi_lpa: begin getp; getq; { place procedure address on stack }
                pshadr(getadr(mp-p*ptrsize));
                pshadr(q)
              end;
    pi_dmp: begin getq; sp := sp+q end; { remove top of stack }

    pi_swp: begin getq; swpstk(q) end;

    pi_tjp: begin getq; popint(i); if i <> 0 then pc := q end;

    pi_lip: begin getp; getq; ad := getadr(mp-p*ptrsize) + q;
                   ad1 := getadr(ad); ad2 := getadr(ad+1*ptrsize);
                   pshadr(ad2); pshadr(ad1);
                 end;

    pi_cta: begin getq; getq1; getq2; popint(i); popadr(ad); pshadr(ad);
                       pshint(i); ad := ad-q-intsize; ad1 := getadr(ad);
                       if ad1 < intsize then
                         errorv(SystemError);
                       ad1 := ad1-adrsize-1;
                       if ad1 >= q1 then begin
                         ad := ad-ad1*intsize;
                         if (i < 0) or (i >= getint(q2)) then
                           errorv(ValueOutOfRange);
                         if getadr(ad+(q1-1)*intsize) <> 
                            getint(q2+(i+1)*intsize) then
                           errorv(ChangeToAllocatedTagfield);
                       end
                 end;

    pi_ivti,
    pi_ivtx: begin getq; getq1; getq2; popint(i); popadr(ad);
                      pshadr(ad); pshint(i);
                      if (i < 0) or (i >= getint(q2)) then
                        errorv(ValueOutOfRange);
                      if dochkdef then begin
                        b := getdef(ad);
                        if b then begin
                          if op = ord(pi_ivti) then j := getint(ad) else j := getbyt(ad);
                          b := getint(q2+(i+1)*intsize) <>
                               getint(q2+(j+1)*intsize);
                        end;
                        if b then begin
                          ad := ad+q;
                          for j := 1 to q1 do
                            begin putdef(ad, false); ad := ad+1 end
                        end
                      end
                end;

    pi_cvbi,
    pi_cvbx: begin getq; getq1; getq2; popint(i); popadr(ad);
                      pshadr(ad); pshint(i);
                      if (i < 0) or (i >= getint(q2)) then
                        errorv(ValueOutOfRange);
                      b := getdef(ad);
                      if b then begin
                        if op = ord(pi_cvbi) then j := getint(ad) else j := getbyt(ad);
                        b := getint(q2+(i+1)*intsize) <>
                             getint(q2+(j+1)*intsize)
                      end;
                      if b then begin
                        ad := ad+q;
                        if varinc(ad, ad+q1-1) then
                          errorv(ChangeToVarReferencedVariant);
                      end
                end;

    pi_wbs: begin popadr(ad); pshadr(ad); withenter(ad) end;
    pi_wbe: withexit;

    pi_mrkl: begin getq; srclin := q end;

    pi_bge: begin getq;
                   { save current exception framing }
                   pshadr(expadr); pshadr(expstk); pshadr(expmrk);
                   pshadr(0); { place dummy vector }
                   { place new exception frame }
                   expadr := q; expstk := sp; expmrk := mp
                 end;
    pi_ede: begin popadr(a1); { dispose vector }
                   { restore previous exception frame }
                   popadr(expmrk); popadr(expstk); popadr(expadr)
                 end;
    pi_mse: begin popadr(a1);
                   { restore previous exception frame }
                   popadr(expmrk); popadr(expstk); popadr(expadr);
                   { if there is no surrounding frame, handle fixed }
                   if expadr = 0 then errorm(a1)
                   else begin { throw to new frame }
                     mp := expmrk; sp := expstk; pc := expadr;
                     popadr(a2); pshadr(a1);
                     ep := getadr(mp+market) { get the mark ep }
                     { release to search vectors }
                   end
                 end;
    pi_sev: begin getp; getq; a1 := getadr(mp-p*ptrsize)+q;
                        popadr(ad); pshadr(ad); putadr(a1, ad)
                  end;
    pi_cjp: begin getq; getq1; popint(i1); pshint(i1);
                  if (i1 >= getint(q)) and (i1 <= getint(q+intsize)) then
                    begin pc := q1; popint(i1) end
                end;
    pi_lnp: begin getq; np := q; gbtop := np; ad := pctop;
                  { clear global memory and set undefined }
                  while np > ad do
                    begin store[ad] := 0; putdef(ad, false); ad := ad+1 end
                end;
    pi_cal: begin getq; pshadr(pc); pc := q end;
    pi_ret: popadr(pc);
    pi_vbs: begin getq; popadr(ad); varenter(ad, ad+q-1) end;
    pi_vbe: varexit;
    pi_brk: ; { breaks are no-ops here }
    pi_vis: begin getq; getq1; popadr(ad); ad1 := ad+q*intsize;
                   for i := 1 to q do begin
                     popint(i1); putint(ad1, i1); ad1 := ad1-intsize; q1 := q1*i1;
                   end;
                   popadr(ad1); sp := sp-q1; putadr(ad, sp); pshadr(ad1)
                 end;
    pi_vip: begin getq; getq1; popadr(ad); ad1 := ad+q*intsize;
                   for i := 1 to q do begin
                     popint(i1); putint(ad1, i1); ad1 := ad1-intsize; q1 := q1*i1;
                   end;
                   newspc(q1, ad2); putadr(ad1, ad2)
                 end;
    pi_vin: begin getq; getq1; popadr(ad); ad2 := sp;
                   for i := 1 to q do 
                     begin q1 := q1*getint(ad2); ad2 := ad2+intsize end;
                   newspc(q1+q*intsize, ad2); putadr(ad, ad2);
                   ad2 := ad2+q*intsize;
                   for i := 1 to q do 
                     begin popint(i1); ad2 := ad2-intsize; putint(ad2, i1) end
                 end;
    pi_lcp: begin popadr(ad); pshadr(ad+ptrsize); pshadr(getadr(ad)) end;
    pi_cps: begin popadr(ad1); popint(i1); popadr(ad2); popint(i2);
                       pshint(i2); pshadr(ad2); pshint(i1); pshadr(ad1);
                       if i1 <> i2 then errorv(ContainerMismatch)
                 end;
    pi_cpc: begin getq; popadr(ad1); popadr(ad2); popadr(ad3); popadr(ad4);
                       pshadr(ad4); pshadr(ad3); pshadr(ad2); pshadr(ad1);
                       for i := 1 to q do begin
                         if getint(ad2) <> getint(ad4) then 
                           errorv(ContainerMismatch);
                         ad2 := ad2+ptrsize; ad4 := ad4+ptrsize
                       end
                 end;

    pi_aps: begin getq; popadr(ad1); popadr(ad); popadr(ad); popint(i1);
                       for i := 0 to i1*q-1 do begin
                         store[ad+i] := store[ad1+i]; putdef(ad+i, getdef(ad1+i)) 
                       end
                 end;
    pi_apc: begin getq; getq1; popadr(ad1); popadr(ad); popadr(ad);
                       popadr(ad2);
                       for i := 1 to q do 
                         begin q1 := q1*getint(ad2); ad2 := ad2+intsize end;
                       for i := 0 to q1-1 do begin
                         store[ad+i] := store[ad1+i]; putdef(ad+i, getdef(ad1+i)) 
                       end
                 end;
    pi_cxs: begin getq; popint(i); popadr(ad); popint(i1);
                       if (i < 1) or (i > i1) then errore(ValueOutOfRange);
                       pshadr(ad+(i-1)*q)
                 end;
    pi_cxc: begin getq; getq1; popint(i); popadr(ad); popadr(ad1);
                       ad2 := ad1+ptrsize;
                       for j := 1 to q-1 do
                         begin q1 := q1*getint(ad2); ad2 := ad2+intsize end;
                       if (i < 1) or (i > getint(ad1)) then 
                         errore(ValueOutOfRange);
                       pshadr(ad1+ptrsize); pshadr(ad+(i-1)*q1) 
                 end;
    pi_lft: begin getq; popadr(ad); pshadr(q); pshadr(ad) end;
    pi_max: begin getq; popint(i); popadr(ad1);
                       if q > 1 then popadr(ad) else popint(i1);
                       if (i < 1) or (i > q) then errorv(InvalidContainerLevel);
                       if q = 1 then i := i1
                       else i := getint(ad+(i-1)*intsize);
                       pshint(i)
                 end;
    pi_vdp,
    pi_vdd: begin popadr(ad); dspspc(0, ad) end;
    pi_spc: begin popadr(ad); popadr(ad1); pshint(getint(ad1)); pshadr(ad) end;
    pi_ccs: begin getq; getq1; popadr(ad); popadr(ad1); ad3 := ad1;
                       if q = 1 then q1 := q1*ad1
                       else for i := 1 to q do 
                         begin q1 := q1*getint(ad3); ad3 := ad3+intsize end;
                       ad2 := sp-q1; alignd(stackelsize, ad2); sp := ad2;
                       for i := 0 to q1-1 do begin
                         store[ad2+i] := store[ad+i]; putdef(ad2+i, getdef(ad+i));
                       end;
                       pshadr(ad1); pshadr(ad2)
                 end;
    pi_scp: begin popadr(ad); popadr(ad1); popadr(ad2); putadr(ad2, ad);
                       putadr(ad2+ptrsize, ad1) end;
    pi_ldp: begin popadr(ad); pshadr(getadr(ad+ptrsize));
                       pshadr(getadr(ad)) end;
    pi_cpp: begin getq; getq1; ad := sp+q; sp := sp-q1; ad1 := sp;
                       for i := 1 to q1 do begin
                         store[ad1] := store[ad]; putdef(ad1, getdef(ad)); 
                         ad := ad+1; ad1 := ad1+1 
                       end
                 end;
    pi_cpr: begin getq; getq1; ad := sp+q+q1; ad1 := sp+q;
                       for i := 1 to q do begin
                         ad := ad-1; ad1 := ad1-1;
                         store[ad] := store[ad1]; putdef(ad, getdef(ad1)) 
                       end;
                       sp := sp+q1
                 end; 
    pi_lsa: begin getq; pshadr(sp+q) end;
    pi_cpl: begin popadr(ad1); popadr(ad2); pshadr(ad2); pshadr(ad1);
                       pshadr(ad2) end;
    pi_mdc: begin getq; popint(i1); pshint(i1); pshint(i1+q) end;

    pi_eext: begin
                    i1 := sp+adrsize; { index parameters }
                    ExecuteExternal(pc-extvecbase, i1);
                    popadr(pc); { load return address }
                    sp := i1; { skip parameters }
                  end;

    { illegal instructions }
    pi_mpc: errorv(InvalidInstruction)

  end
end;

procedure fndpow(var m: integer; p: integer; var d: integer);
begin
  m := 1; d := 1;
  while m < maxint div p do begin m := m*p; d := d+1 end
end;

{ parse command line options }
procedure paropt;
var w(fillen): string; { word holder }
    err: boolean; { error flag }
    optfnd: boolean; { option found }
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
    setflg('mal', 'mrkasslin', option[28], options[28]);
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
      31: windows    := option[oi];
      32: arm64_sysv := option[oi];
      2:; 3:; 4:; 12:; 20:; 21:; 22:;
      24:; 25:; 26:; 10:; 18:; 27:; 28:; 29:; 30:; 33:;
    end
end;

begin (* main *)

  { Suppress unreferenced errors. }
  if adral = 0 then;
  if adral = 0 then;     
  if boolal = 0 then;    
  if charmax = 0 then;   
  if charal = 0 then;     
  if codemax = 0 then;    
  if filesize = 0 then;   
  if intdig = 0 then;     
  if ordminchar = 0 then; 
  if ordmaxchar = 0 then; 
  if stackelsize = 0 then; 

  { supress unreferenced fpc warnings }
  if opts[1,1] = ' ' then;
  if optsl[1, 1] = ' ' then;
  if dosrclin then;
  if dodmplab then;
  if dodebug then;
  if dodbgflt then;
  if dodbgsrc then;
  if dodckout then;
  if dochkvbk then;
  if doechlin then;
  refer(windows);
  extvecbase := 0;
  if extvecbase = 0 then;

  write('P6 Pascal pmach interpreter vs. ', majorver:1, '.', minorver:1);
  if experiment then write('.x');
  writeln;
  writeln;

  { supress errors on breakflag, only used in extention packages }
  breakflag := false;
  if breakflag = true then;

  for oi := 1 to maxopt do begin option[oi] := false; options[oi] := false end;
  { initialize options tables }
  opts[1]  := 'a         ';
  opts[2]  := 'b         ';
  opts[3]  := 'c         ';
  opts[4]  := 'd         ';
  opts[5]  := 'e         ';
  opts[6]  := 'f         ';
  opts[7]  := 'g         ';
  opts[8]  := 'h         ';
  opts[9]  := 'i         ';
  opts[10] := 'ee        ';
  opts[11] := '          ';
  opts[12] := 'l         ';
  opts[13] := 'm         ';
  opts[14] := 'n         ';
  opts[15] := 'o         ';
  opts[16] := 'p         ';
  opts[17] := 'q         ';
  opts[18] := 'r         ';
  opts[19] := 's         ';
  opts[20] := 't         ';
  opts[21] := 'u         ';
  opts[22] := 'v         ';
  opts[23] := 'w         ';
  opts[24] := 'x         ';
  opts[25] := 'y         ';
  opts[26] := 'z         ';
  opts[27] := 'md        ';
  opts[28] := 'mal       ';
  opts[29] := 'amd64_sysv';
  opts[30] := 'amdpar    ';
  opts[31] := 'win64     ';
  opts[32] := 'arm64_sysv';
  opts[33] := 'arm64_mac ';
  optsl[1]  := 'debugflt  ';
  optsl[2]  := 'prtlab    ';
  optsl[3]  := 'lstcod    ';
  optsl[4]  := 'chk       ';
  optsl[5]  := 'machdeck  ';
  optsl[6]  := 'debugsrc  ';
  optsl[7]  := 'prtlabdef ';
  optsl[8]  := 'sourceset ';
  optsl[9]  := 'varblk    ';
  optsl[10] := 'experror  ';
  optsl[11] := 'echoline  ';
  optsl[12] := 'list      ';
  optsl[13] := 'breakheap ';
  optsl[14] := 'recycle   ';
  optsl[15] := 'chkoverflo';
  optsl[16] := 'chkreuse  ';
  optsl[17] := 'chkundef  ';
  optsl[18] := 'reference ';
  optsl[19] := 'iso7185   ';
  optsl[20] := 'prttables ';
  optsl[21] := 'undestag  ';
  optsl[22] := 'chkvar    ';
  optsl[23] := 'debug     ';
  optsl[24] := 'prtlex    ';
  optsl[25] := 'prtdisplay';
  optsl[26] := 'lineinfo  ';
  optsl[27] := 'modules   ';
  optsl[28] := 'mrkasslin ';
  optsl[29] := 'amd64_sysv';
  optsl[30] := 'amdpar    ';
  optsl[31] := 'win64     ';
  optsl[32] := 'arm64_sysv';
  optsl[33] := 'arm64_mac ';
  { preset options }
  dochkovf := true;  { check arithmetic overflow }
  dosrclin := true;  { add source line sets to code }
  dorecycl := true;  { obey heap space recycle requests }
  dochkrpt := false;  { check reuse of freed entry (automatically) }
  donorecpar := false; { check reuse, but leave whole block unused }
  dochkdef := true;  { check undefined accesses }
  iso7185 := false;  { iso7185 standard mode }
  windows := false; { don't use Windows calling convention }
  arm64_sysv := false; { don't use the AAPCS64 calling convention }
  varlst := nil; { set no VAR block entries }
  varfre := nil;
  wthlst := nil; { set no with block entries }
  wthcnt := 0;
  wthfre := nil;
  exitcode:= 0; { clear program exit code }
  { The external vectors table sits after the loader prelude pint assembles
    (lnp q, cal q, stp = 9+9+1 bytes); the deck bakes vector addresses
    against that base. Must match pint's vector placement. }
  extvecbase := 19;
  { the prelude stp before the vectors: interpreted callbacks return there }
  stpaddr := 18;
  { endian flip status is set if the host processor and the target disagree on
    endian mode }
  flipend := litend <> lendian;
  fndpow(maxpow10, 10, decdig);
  fndpow(maxpow16, 16, hexdig);
  fndpow(maxpow8, 8, octdig);
  fndpow(maxpow2, 2, bindig); bindig := bindig+1; { add sign bit }

  { parse command line }
  parse.openpar(cmdhan);
  parse.opencommand(cmdhan, 2000);
  paropt; { parse command line options }
  { parse input filename }
  parse.skpspc(cmdhan);
  if parse.endlin(cmdhan) then begin
    writeln('*** Error: input filename not found');
    goto 99
  end;
  parse.parfil(cmdhan, srcfil, false, prdval);
  prdval := not prdval; { parfil returns err=true on failure }
  if not prdval then begin
    writeln('*** Error: input filename not found');
    goto 99
  end;
  brknam(srcfil, fnp, fnn, fne);
  maknam(srcfil, fnp, fnn, 'p6o');
  assign(prd, srcfil);
  paropt; { parse options between filenames }
  { parse optional output filename }
  parse.skpspc(cmdhan);
  if not parse.endlin(cmdhan) then begin
    parse.parfil(cmdhan, desfil, false, prrval);
    prrval := not prrval;
    if prrval then begin
      brknam(desfil, fnp, fnn, fne);
      maknam(desfil, fnp, fnn, 'out')
    end
  end else begin
    { derive output from input }
    brknam(srcfil, fnp, fnn, fne);
    maknam(desfil, fnp, fnn, 'out');
    prrval := true
  end;
  if prrval then assign(prr, desfil);
  paropt; { parse trailing options }
  plcopt; { place options in flags }

  reset(prd);
  if prrval then rewrite(prr);

  { construct bit equivalence table }
  i := 1;
  for bai := 0 to 7 do begin bitmsk[bai] := i; i := i*2 end;
  
  for sdi := 0 to maxdef do storedef[sdi] := 0; { clear storage defined flags }

  writeln('loading program');
  load; (* assembles and stores code *)

  { initialize file state }
  for i := 1 to maxfil do
    begin filstate[i] := fnone; filanamtab[i] := false end;

  { give a hosting flavor its chance to place the interpreted program's
    standard files (the graphics interpreter opens a window here) }
  vmstdin := 0;
  vmstdout := 0;
  vmpctop := pctop;
  vmhost;

  pc := 0; sp := maxtop; np := -1; mp := maxtop; ep := 5; srclin := 1;
  expadr := 0; expstk := 0; expmrk := 0;
  
  writeln('Running program');
  writeln;
  repeat
    stopins := false; { set no stop flag }
    sinins
  until stopins; { until stop instruction is seen }

  99: { abort run }

  writeln;
  writeln('program complete');

  { give external package a chance to exit }
  {exitprogram(exitcode) does nothing for now}

end.
