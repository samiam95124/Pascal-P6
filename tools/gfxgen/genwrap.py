#!/usr/bin/env python3
# Phase 2: generate graphics_wrapper.c (C wrappers) from the prototypes.
# Self-contained: reads funcs.txt next to this script and writes
# libs/source/graphics_wrapper.c in the repository. No /tmp dependency.
import re, os

HERE = os.path.dirname(os.path.abspath(__file__))
ROOT = os.path.dirname(os.path.dirname(HERE))   # tools/gfxgen -> repo root
FUNCS = os.path.join(HERE, 'funcs.txt')
OUT   = os.path.join(ROOT, 'libs', 'source', 'graphics_wrapper.c')

def parse_proto(line):
    m = re.match(r'^(.*?\bami_([a-z0-9]+))\s*\((.*)\)$', line)
    if not m: return None
    head, name = m.group(1), m.group(2)
    ret = head[:m.start(2)-len('ami_')].strip()
    args = m.group(3).strip()
    params = [] if args in ('', 'void') else [p.strip() for p in args.split(',')]
    return ret, name, params

def split_param(p):
    p = p.replace('const ', '')
    m = re.match(r'^(.*?)\s*([A-Za-z_]\w*)$', p)
    return (m.group(1).strip(), m.group(2)) if m else (p.strip(), '')

# functions that need a hand-written wrapper (callbacks/records/marshalled types)
SPECIAL_TYPES = ('ami_pevthan', 'ami_pevthan*', 'ami_evtrec*', 'ami_menuptr',
                 'ami_menuptr*', 'ami_strptr', 'ami_strptr*', 'FILE**',
                 'ami_qfnopts*', 'ami_qfropts*', 'ami_qfteffects*')
NVARIANT = {'wrtstr'}                    # has an ami_Xn length variant
NAME_REMAP = {'for':'flor','bor':'blor'} # ami_ short name -> Pascaline wrapper name
# The Ami API integer is ami_long (localdefs.h), the machine word. The wrappers
# spell it long: support.h remaps long to long long on windows, where ami_long
# is long long, so the two are the same type on every host and pass unconverted.
INTS = ('int', 'long', 'ami_long')
R9PAD = 'long r9pad'

def emit(ret, name, params):
    """Return (c_text or None). None => special, hand-write."""
    has_file = bool(params) and split_param(params[0])[0].replace(' ','')=='FILE*'
    rest = params[1:] if has_file else params
    for p in rest:
        ct = split_param(p)[0].replace(' ','')
        if ct in SPECIAL_TYPES: return None  # hand-write

    cret = {'void':'void','int':'long','ami_long':'long',
            'float':'double'}.get(ret,'void')
    # Build wrapper params as (decls, int-register slots) groups plus
    # call-arg list and pre/post statements. The slot weights model the
    # pgen amd64_sysv caller: a Pascaline string passes as a 2-slot
    # (pointer, length) pair that is never split across the register/stack
    # boundary — with one register left, the whole pair (and everything
    # after it) goes to the stack and that register stays unused. The
    # per-form pad() below inserts a dummy parameter to burn that register
    # so the C signature lays the stack out identically.
    groups=[]; callargs=[]; pre=[]; post=[]
    i=0
    while i<len(rest):
        ct,pn = split_param(rest[i]); cn=ct.replace(' ','')
        if cn=='char*' and i+1<len(rest):
            nt,nn=split_param(rest[i+1])
            if nt.replace(' ','') in INTS and nn==pn+'l':  # output string buffer
                groups.append(([f'string {pn}', f'int {nn}'], 2))
                callargs += [pn, nn]
                # ami_* returns a null-terminated C string; convert it to a
                # Pascaline right-padded (space-filled) string with no zero, so
                # the caller can print it at its natural length with the :* field.
                post.append(f"{{ int _p = 0; while (_p < {nn} && {pn}[_p]) "
                            f"_p++; while (_p < {nn}) {pn}[_p++] = ' '; }}")
                i+=2; continue
        if cn=='char*':                                    # input string
            groups.append(([f'string {pn}', f'int {pn}l'], 2))
            if name in NVARIANT:
                callargs.append(f'{pn}, {pn}l')            # use n-variant
            else:
                callargs.append(f'cstrz({pn}, {pn}l)')     # null-terminate
            i+=1; continue
        if cn in ('int*','ami_long*'):                     # var integer out
            groups.append(([f'long* {pn}'], 1))
            callargs.append(pn)
            i+=1; continue
        if cn=='FILE*':                                    # explicit file param
            groups.append(([f'pfile p{pn}'], 1))
            pre.append(f'FILE* {pn} = psystem_libcwrfil(p{pn});')
            callargs.append(pn); i+=1; continue
        if cn=='float':                                    # xmm, no int slot
            groups.append(([f'double {pn}'], 0))
            callargs.append(f'(float){pn}'); i+=1; continue
        # default: scalar integer -> long; enum / winmodset / bool -> int
        groups.append(([f'{"long" if cn in INTS else "int"} {pn}'], 1))
        callargs.append(pn); i+=1

    def padded(prefix_slots):
        # lay the groups out for one form; a 2-slot pair starting with
        # exactly one register free gets a pad to burn that register
        ps=[]; c=prefix_slots
        for decls, slots in groups:
            if slots==2 and c==5: ps.append(R9PAD); c+=1
            ps += decls; c+=slots
        return ps
    pname = NAME_REMAP.get(name, name)
    callee = ('ami_'+name+'n') if name in NVARIANT else ('ami_'+name)
    rkw = 'return ' if cret!='void' else ''

    def plist(ps):
        # join a parameter list; the r9pad slot is SysV only: on win64 the
        # whole string pair is stacked and no slot is skipped
        if R9PAD not in ps: return ', '.join(ps)
        k = ps.index(R9PAD)
        return (', '.join(ps[:k]) + ',\n#if !defined(_WIN32) && !defined(__APPLE__)\n'
                '    long r9pad, /* SysV only: the string pair straddles slot 6, leaving r9 dead;\n'
                '                   on win64 the whole pair is stacked and no slot is skipped,\n'
                '                   and an Apple arm64 machine has eight slots */\n'
                '#endif\n    ' + ', '.join(ps[k+1:]))

    def body(fileexpr):
        lines=[]
        if has_file and fileexpr == 'f':
            lines.append('    FILE* f = psystem_libcwrfil(pfp);')
        lines += ['    '+s for s in pre]
        args = [fileexpr] + callargs if (has_file or fileexpr) else callargs
        lines.append(f'    {rkw}{callee}({", ".join(a for a in args if a)});')
        lines += ['    '+s for s in post]
        return '\n'.join(lines)

    txt=[]
    if has_file:
        ps = plist(['pfile pfp']+padded(1))
        txt.append(f'{cret} wrapper_{pname}f({ps})\n{{\n{body("f")}\n}}')
        p2 = padded(0)
        ps2 = plist(p2) if p2 else 'void'
        txt.append(f'{cret} wrapper_{pname}({ps2})\n{{\n{body("stdout")}\n}}')
    else:
        p1 = padded(0)
        ps = plist(p1) if p1 else 'void'
        txt.append(f'{cret} wrapper_{pname}({ps})\n{{\n{body(None)}\n}}')
    return '\n\n'.join(txt)

specials=[]
out=['/* Generated graphics wrappers. Do not edit by hand. */','',
      '#include <graphics.h>','#include <support.h>','']
for line in open(FUNCS):
    line=line.strip()
    if not line: continue
    pr=parse_proto(line)
    if not pr: continue
    ret,name,params=pr
    t=emit(ret,name,params)
    if t is None: specials.append(name); continue
    out.append(t); out.append('')

open(OUT,'w').write('\n'.join(out)+'\n')
gen=sum(1 for t in out for l in t.split('\n')
        if l.startswith(('void wrapper_','long wrapper_','double wrapper_')))
print(f"generated {gen} wrapper functions -> {OUT}")
print(f"SPECIAL (hand-write {len(specials)}): {' '.join(sorted(set(specials)))}")
