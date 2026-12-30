{******************************************************************************

DIF - File Difference Utility

Compares two text files and outputs the minimum differences in standard diff
format. Handles both Unix and Windows line endings transparently.

Usage:

dif [-w|-nw] file1 file2

Options:

-w   Ignore whitespace
-nw  Exact comparison (default)

Returns:

0    Files are the same
1    Files are different

******************************************************************************}

program dif(command, output);

uses strings;

const

    { maximum number of lines per file: a terminal standard with every
      animation step is 70,000 } maxlines = 500000;
    { maximum length of a single line } maxlinelen = 1000;

type

    { line array index } lineinx = 1..maxlines;
    { line number including zero } linenum = 0..maxlines;
    { line buffer type } linebuf = packed array [1..maxlinelen] of char;
    { edit operation type } editop = (opkeep, opdel, opins);
    { pointer to edit record } editptr = ^editrec;
    { edit record for diff operations }
    editrec = record

        { operation type } op: editop;
        { line number in file 1 } line1: linenum;
        { line number in file 2 } line2: linenum;
        { next edit record } next: editptr

    end;

var

    { lines from file 1 } lines1: array [lineinx] of pstring;
    { lines from file 2 } lines2: array [lineinx] of pstring;
    { number of lines in file 1 } nlines1: linenum;
    { number of lines in file 2 } nlines2: linenum;
    { ignore whitespace flag } ignorewhite: boolean;
    { treat '?' as a wildcard flag } ignorewild: boolean;
    { command line position } cmdpos: integer;
    { command line buffer } cmdline: linebuf;
    { command line length } cmdlen: integer;
    { head of edit list } editlist: editptr;
    { tail of edit list } editlast: editptr;

{******************************************************************************

Skip space

Advances command line position past any space characters.

******************************************************************************}

procedure skipspace;

begin

    while (cmdpos <= cmdlen) and (cmdline[cmdpos] = ' ') do
        cmdpos := cmdpos + 1

end;

{******************************************************************************

Get command character

Returns the current character at command line position, or space if past end.

******************************************************************************}

function cmdchar:
    { current character } char;

begin

    if cmdpos <= cmdlen then cmdchar := cmdline[cmdpos]
    else cmdchar := ' '

end;

{******************************************************************************

Advance command position

Moves to the next character in the command line if not at end.

******************************************************************************}

procedure cmdnext;

begin

    if cmdpos <= cmdlen then cmdpos := cmdpos + 1

end;

{******************************************************************************

Read command line

Reads the command line from the command file into the command buffer.

******************************************************************************}

procedure readcmdline;

var { character buffer } c: char;

begin

    cmdlen := 0;
    while not eoln(command) do begin

        read(command, c);
        if cmdlen < maxlinelen then begin

            cmdlen := cmdlen + 1;
            cmdline[cmdlen] := c

        end

    end;
    cmdpos := 1

end;

{******************************************************************************

Get filename

Extracts the next filename from the command line. A filename with a space in
it is given in quotes, which group it and are not part of it.

******************************************************************************}

procedure getfilename(
    { returned filename } var r: pstring);

var { character count } i: integer;
    { copy index } j: integer;
    { filename buffer } buf: linebuf;
    { within quotes } q: boolean;
    { name complete } done: boolean;

begin

    skipspace;
    i := 0;
    q := false;
    done := false;
    while (cmdpos <= cmdlen) and not done do begin

        if cmdline[cmdpos] = '"' then begin q := not q; cmdpos := cmdpos + 1 end
        else if (cmdline[cmdpos] = ' ') and not q then done := true
        else begin

            i := i + 1;
            if i <= maxlinelen then buf[i] := cmdline[cmdpos];
            cmdpos := cmdpos + 1

        end

    end;
    if i = 0 then r := nil
    else begin

        new(r, i);
        for j := 1 to i do r^[j] := buf[j]

    end

end;

{******************************************************************************

Parse command line

Parses command line options and extracts the two filenames.

******************************************************************************}

procedure parsecmd(
    { first filename } var file1: pstring;
    { second filename } var file2: pstring);

begin

    ignorewhite := false;
    ignorewild := false;
    file1 := nil;
    file2 := nil;
    skipspace;
    while cmdchar = '-' do begin

        cmdnext;
        if cmdchar = 'n' then begin

            cmdnext;
            if cmdchar = 'w' then begin

                ignorewhite := false;
                cmdnext

            end
            else if cmdchar = 'q' then begin

                ignorewild := false;
                cmdnext

            end

        end
        else if cmdchar = 'w' then begin

            ignorewhite := true;
            cmdnext

        end
        else if cmdchar = 'q' then begin

            ignorewild := true;
            cmdnext

        end;
        skipspace

    end;
    getfilename(file1);
    getfilename(file2)

end;

{******************************************************************************

Check whitespace

Returns true if the character is a space or tab.

******************************************************************************}

function iswhite(
    { character to check } c: char):
    { true if whitespace } boolean;

var { tab character } tab: char;

begin

    tab := chr(9);

    iswhite := (c = ' ') or (c = tab)

end;

{******************************************************************************

Strip whitespace

Returns a copy of the string with all whitespace removed.

******************************************************************************}

function stripwhite(
    { input string } s: pstring):
    { string without whitespace } pstring;

var { input index } i: integer;
    { output index } j: integer;
    { string length } slen: integer;
    { working buffer } buf: linebuf;
    { result string } r: pstring;

begin

    if s = nil then begin

        new(r, 1);
        r^[1] := ' '

    end else begin

        slen := len(s);
        j := 0;
        for i := 1 to slen do
            if not iswhite(s^[i]) then begin

                j := j + 1;
                buf[j] := s^[i]

            end;
        if j = 0 then begin

            new(r, 1);
            r^[1] := ' '

        end else begin

            new(r, j);
            for i := 1 to j do r^[i] := buf[i]

        end

    end;

    result r

end;

{******************************************************************************

Wild match

Compares two lines treating a '?' in either line as a wildcard that matches any
single character, and a '*' in either line as a wildcard that matches any run
of characters, including an empty one. Used (via -q) for output with run-to-run
variation, where the gold .cmp masks varying columns with '?', or varying width
fields, like timings, with '*'. With no '*' the lines must be the same length
to match. This matches the C version of this utility, amitk/utils/dif.c.

******************************************************************************}

function wildmatch(
    { first line } a: pstring;
    { second line } b: pstring):
    { true if lines match with wildcards } boolean;

var { length of first line } la: integer;
    { length of second line } lb: integer;
    { index } i: integer;
    { match flag } m: boolean;

{ find if there is a star at s^[i] with another after it. Boolean operators
  evaluate both sides, so the tests of the index are nested. }
function dstar(s: pstring; i, l: integer): boolean;

var { result } r: boolean;

begin

    r := false;
    if i < l then if s^[i] = '*' then r := s^[i+1] = '*';
    dstar := r

end;

{ match the rest of the lines, from a^[i] and b^[j] }
function rest(i, j: integer): boolean;

var { result } r: boolean;
    { star at a, at b } sa, sb: boolean;

begin

    r := false;
    { collapse runs of stars }
    while dstar(a, i, la) do i := i+1;
    while dstar(b, j, lb) do j := j+1;
    sa := false; if i <= la then sa := a^[i] = '*';
    sb := false; if j <= lb then sb := b^[j] = '*';
    if sa or sb then begin

        if sa then begin

            { star matches empty, or eats one character of the other line }
            r := rest(i+1, j);
            if not r and (j <= lb) then r := rest(i, j+1)

        end;
        if not r and sb then begin

            r := rest(i, j+1);
            if not r and (i <= la) then r := rest(i+1, j)

        end

    end else if (i > la) or (j > lb) then r := (i > la) and (j > lb)
    else if (a^[i] = b^[j]) or (a^[i] = '?') or (b^[j] = '?') then
        r := rest(i+1, j+1);
    rest := r

end;

begin

    la := len(a); lb := len(b);
    { identical lines always match, and this shortcut also keeps lines that
      legitimately contain '*' characters from invoking the expansion }
    m := la = lb;
    if m then for i := 1 to la do if a^[i] <> b^[i] then m := false;
    if not m then m := rest(1, 1);
    wildmatch := m

end;

{******************************************************************************

Lines match

Compares two lines, optionally ignoring whitespace or honoring '?' wildcards.

******************************************************************************}

function linesmatch(
    { first line } a: pstring;
    { second line } b: pstring):
    { true if lines match } boolean;

var { stripped first line } sa: pstring;
    { stripped second line } sb: pstring;

begin

    if (a = nil) and (b = nil) then linesmatch := true
    else if (a = nil) or (b = nil) then linesmatch := false
    else if ignorewild then linesmatch := wildmatch(a, b)
    else if ignorewhite then begin

        sa := stripwhite(a);
        sb := stripwhite(b);
        linesmatch := compc(sa, sb)

    end else
        linesmatch := compc(a, b)

end;

{******************************************************************************

Read file 1

Reads the first file into the lines1 array.

******************************************************************************}

procedure readfile1(
    { input file } var f: text;
    { line count returned } var nlines: linenum);

var { line buffer } buf: linebuf;
    { character count } i: integer;
    { copy index } j: integer;
    { character buffer } c: char;

begin

    nlines := 0;
    while not eof(f) do begin

        i := 0;
        while not eoln(f) do begin

            read(f, c);
            if i < maxlinelen then begin

                i := i + 1;
                buf[i] := c

            end

        end;
        readln(f);
        { the count is of a subrange type: check before the step }
        if nlines >= maxlines then begin

            writeln('*** Error: File too large (>', maxlines:1, ' lines)');
            halt

        end;
        nlines := nlines + 1;
        if i = 0 then begin

            new(lines1[nlines], 1);
            lines1[nlines]^[1] := ' '

        end else begin

            new(lines1[nlines], i);
            for j := 1 to i do lines1[nlines]^[j] := buf[j]

        end

    end

end;

{******************************************************************************

Read file 2

Reads the second file into the lines2 array.

******************************************************************************}

procedure readfile2(
    { input file } var f: text;
    { line count returned } var nlines: linenum);

var { line buffer } buf: linebuf;
    { character count } i: integer;
    { copy index } j: integer;
    { character buffer } c: char;

begin

    nlines := 0;
    while not eof(f) do begin

        i := 0;
        while not eoln(f) do begin

            read(f, c);
            if i < maxlinelen then begin

                i := i + 1;
                buf[i] := c

            end

        end;
        readln(f);
        { the count is of a subrange type: check before the step }
        if nlines >= maxlines then begin

            writeln('*** Error: File too large (>', maxlines:1, ' lines)');
            halt

        end;
        nlines := nlines + 1;
        if i = 0 then begin

            new(lines2[nlines], 1);
            lines2[nlines]^[1] := ' '

        end else begin

            new(lines2[nlines], i);
            for j := 1 to i do lines2[nlines]^[j] := buf[j]

        end

    end

end;

{******************************************************************************

Add edit

Adds an edit operation to the edit list.

******************************************************************************}

procedure addedit(
    { operation type } op: editop;
    { line number in file 1 } l1: linenum;
    { line number in file 2 } l2: linenum);

var { new edit record } e: editptr;

begin

    new(e);
    e^.op := op;
    e^.line1 := l1;
    e^.line2 := l2;
    e^.next := nil;
    if editlist = nil then editlist := e
    else editlast^.next := e;
    editlast := e

end;

{******************************************************************************

Match length

Returns the number of consecutive matching lines starting at the given
positions in both files.

******************************************************************************}

function matchlen(
    { starting position in file 1 } i1: linenum;
    { starting position in file 2 } i2: linenum):
    { number of matching lines } linenum;

var { match count } n: linenum;

begin

    n := 0;
    while (i1 + n <= nlines1) and (i2 + n <= nlines2) and
          (lines1[i1 + n] <> nil) and (lines2[i2 + n] <> nil) and
          linesmatch(lines1[i1 + n], lines2[i2 + n]) do
        n := n + 1;

    matchlen := n

end;

{******************************************************************************

Find match

Finds the best matching position in file 2 for the current position in file 1.

******************************************************************************}

procedure findmatch(
    { current position in file 1 } i1: linenum;
    { current position in file 2 } i2: linenum;
    { best matching position } var best2: linenum;
    { length of best match } var bestlen: linenum);

var { loop index } j: linenum;
    { match length } mlen: linenum;

begin

    best2 := 0;
    bestlen := 0;
    for j := i2 to nlines2 do begin

        mlen := matchlen(i1, j);
        if mlen > bestlen then begin

            bestlen := mlen;
            best2 := j

        end

    end

end;

{******************************************************************************

Compute diff

Computes the difference between the two files and builds the edit list.

******************************************************************************}

procedure computediff;

var { position in file 1 } i1: linenum;
    { position in file 2 } i2: linenum;
    { best match position } best2: linenum;
    { best match length } bestlen: linenum;
    { scan position } j: linenum;

begin

    editlist := nil;
    editlast := nil;
    i1 := 1;
    i2 := 1;
    while (i1 <= nlines1) or (i2 <= nlines2) do begin

        if (i1 <= nlines1) and (i2 <= nlines2) and
           (lines1[i1] <> nil) and (lines2[i2] <> nil) and
           linesmatch(lines1[i1], lines2[i2]) then begin

            addedit(opkeep, i1, i2);
            i1 := i1 + 1;
            i2 := i2 + 1

        end else begin

            findmatch(i1, i2, best2, bestlen);
            if bestlen > 0 then begin

                while i2 < best2 do begin

                    addedit(opins, i1 - 1, i2);
                    i2 := i2 + 1

                end

            end else begin

                j := i1 + 1;
                while (j <= nlines1) and (i2 <= nlines2) and
                      (lines1[j] <> nil) and (lines2[i2] <> nil) and
                      not linesmatch(lines1[j], lines2[i2]) do
                    j := j + 1;
                if (j <= nlines1) and (i2 <= nlines2) then begin

                    while i1 < j do begin

                        addedit(opdel, i1, i2 - 1);
                        i1 := i1 + 1

                    end

                end else begin

                    if i1 <= nlines1 then begin

                        addedit(opdel, i1, i2 - 1);
                        i1 := i1 + 1

                    end;
                    if i2 <= nlines2 then begin

                        addedit(opins, i1 - 1, i2);
                        i2 := i2 + 1

                    end

                end

            end

        end

    end

end;

{******************************************************************************

Show diff

Outputs the differences in standard diff format.

******************************************************************************}

procedure showdiff;

var { edit list pointer } ep: editptr;
    { deletion count } delcount: linenum;
    { insertion count } inscount: linenum;
    { deletion start line } delstart: linenum;
    { insertion start line } insstart: linenum;
    { position in file 1 } l1pos: linenum;
    { position in file 2 } l2pos: linenum;
    { loop index } i: linenum;
    { in change block flag } inchange: boolean;
    { keep loop flag } keeploop: boolean;

begin

    ep := editlist;
    l1pos := 0;
    l2pos := 0;
    while ep <> nil do begin

        { skip keep entries, tracking position }
        keeploop := true;
        while (ep <> nil) and keeploop do begin

            if ep^.op <> opkeep then
                keeploop := false
            else begin

                l1pos := ep^.line1;
                l2pos := ep^.line2;
                ep := ep^.next

            end

        end;
        if ep <> nil then begin

            { count dels and ins in this change block }
            delcount := 0;
            inscount := 0;
            delstart := 0;
            insstart := 0;
            inchange := true;
            while (ep <> nil) and inchange do begin

                if ep^.op = opkeep then
                    inchange := false
                else begin

                    if ep^.op = opdel then begin

                        if delcount = 0 then delstart := ep^.line1;
                        delcount := delcount + 1

                    end else begin

                        if inscount = 0 then insstart := ep^.line2;
                        inscount := inscount + 1

                    end;
                    ep := ep^.next

                end

            end;
            { output diff header }
            if (delcount > 0) and (inscount > 0) then begin

                if delcount = 1 then write(delstart:1)
                else write(delstart:1, ',', delstart + delcount - 1:1);
                write('c');
                if inscount = 1 then writeln(insstart:1)
                else writeln(insstart:1, ',', insstart + inscount - 1:1)

            end else if delcount > 0 then begin

                if delcount = 1 then write(delstart:1)
                else write(delstart:1, ',', delstart + delcount - 1:1);
                writeln('d', l2pos:1)

            end else if inscount > 0 then begin

                write(l1pos:1, 'a');
                if inscount = 1 then writeln(insstart:1)
                else writeln(insstart:1, ',', insstart + inscount - 1:1)

            end;
            { output deleted lines }
            if delcount > 0 then
                for i := delstart to delstart + delcount - 1 do
                    if lines1[i] <> nil then writeln('< ', lines1[i]^);
            { separator }
            if (delcount > 0) and (inscount > 0) then
                writeln('---');
            { output inserted lines }
            if inscount > 0 then
                for i := insstart to insstart + inscount - 1 do
                    if lines2[i] <> nil then writeln('> ', lines2[i]^)

        end

    end

end;

{******************************************************************************

Has differences

Returns true if there are any differences between the files.

******************************************************************************}

function hasdiff:
    { true if files differ } boolean;

var { edit list pointer } ep: editptr;
    { result flag } diff: boolean;

begin

    diff := false;
    ep := editlist;
    while (ep <> nil) and not diff do begin

        if ep^.op <> opkeep then
            diff := true
        else
            ep := ep^.next

    end;

    hasdiff := diff

end;

var

    { first filename } file1: pstring;
    { second filename } file2: pstring;
    { first file handle } f1: text;
    { second file handle } f2: text;

begin

    editlist := nil;
    editlast := nil;
    readcmdline;
    parsecmd(file1, file2);
    if (file1 = nil) or (file2 = nil) then begin

        writeln('Usage: dif [-w|-nw] file1 file2');
        writeln('  -w   Ignore whitespace');
        writeln('  -nw  Exact comparison (default)');
        halt

    end;
    assign(f1, file1^);
    reset(f1);
    readfile1(f1, nlines1);
    close(f1);
    assign(f2, file2^);
    reset(f2);
    readfile2(f2, nlines2);
    close(f2);
    computediff;
    showdiff;
    if hasdiff then seterr(1)
    else seterr(0)

end.
