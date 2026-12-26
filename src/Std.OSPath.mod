(* Module for OS path operations.*)
MODULE OSPath IN Std;

IN Std IMPORT Const, Config, Char, ArrayOfChar, String, OSDir;

CONST
    SEP* = Config.SEP;

(** join left and right path, ensuring only single separators *)
PROCEDURE Join*(VAR dst : String.STRING; left-, right- : ARRAY OF CHAR);
VAR
    str : String.STRING;
    i, len : LENGTH;
BEGIN
    String.Assign(dst, left);
    i := ArrayOfChar.Length(dst^);
    WHILE (i > 0) & (dst^[i - 1] = SEP) DO
        dst^[i - 1] := 00X;
        DEC(i)
    END;
    String.AppendChar(dst, SEP);
    i := 0; len := ArrayOfChar.Length(right);
    WHILE (i < len) & (right[i] = SEP) DO INC(i) END;
    IF len - i > 0 THEN
        String.Extract(str, right, i, len - i);
        String.Append(dst, str^);
        DISPOSE(str)
    END;
END Join;

(** Create absolute version of path *)
PROCEDURE Absolute*(VAR dst : String.STRING; path- : ARRAY OF CHAR);
VAR cwd : String.STRING;
BEGIN
    IF ArrayOfChar.Length(path) > 0 THEN
        IF Config.PLATFORM = Const.SysWindows THEN
            IF (Char.IsAlpha(path[0]) & (path[1] = ":") & (path[2] = SEP)) OR
            ((path[0] = SEP) & (path[1] = SEP) & Char.IsAlpha(path[2])) THEN
                String.Assign(dst, path);
                RETURN
            END
        ELSE
            IF path[0] = SEP THEN
                String.Assign(dst, path);
                RETURN
            END
        END
    END;
    OSDir.Current(cwd);
    Join(dst, cwd^, path);
    DISPOSE(cwd);
END Absolute;

(** Extract filename part of path *)
PROCEDURE FileName*(VAR dst : String.STRING; path- : ARRAY OF CHAR);
VAR
    i, len, cnt : LENGTH;
BEGIN
    len := ArrayOfChar.Length(path);
    IF len = 0 THEN String.Assign(dst, ""); RETURN END;
    i := len;
    WHILE (i > 0) & Char.IsSpace(path[i - 1]) DO DEC(i) END;
    cnt := 0;
    WHILE (i > 0) & (path[i - 1] # SEP) DO DEC(i); INC(cnt) END;
    String.Extract(dst, path, i, cnt);
END FileName;

(** Extract directory part of path *)
PROCEDURE DirName*(VAR dst : String.STRING; path- : ARRAY OF CHAR);
VAR
    i : LENGTH;
BEGIN
    i := ArrayOfChar.Length(path) - 1;
    IF i < 0 THEN i := 0 END;
    WHILE (i > 0) & Char.IsSpace(path[i]) DO DEC(i) END;
    WHILE (i > 0) & (path[i] = SEP) DO DEC(i) END;
    WHILE (i > 0) & (path[i] # SEP) DO DEC(i) END;
    IF path[i] = SEP THEN
        IF i = 0 THEN String.Assign(dst, SEP); RETURN END;
        DEC(i)
    ELSIF i = 0 THEN 
        String.Assign(dst, '.');
        RETURN
    END;
    String.Extract(dst, path, 0, i + 1)
END DirName;

(** Extract filename extension. *)
PROCEDURE Extension*(VAR dst : String.STRING; path- : ARRAY OF CHAR);
VAR
    i, cnt : LENGTH;
BEGIN
    i := ArrayOfChar.Length(path);
    WHILE (i > 0) & Char.IsSpace(path[i - 1]) DO DEC(i) END;
    cnt := 0;
    WHILE (i > 0) & (path[i - 1] # '.') & (path[i - 1] # SEP) DO DEC(i); INC(cnt) END;
    IF (i > 0) & (cnt > 0) & (path[i - 1] = '.') THEN
        String.Extract(dst, path, i - 1, cnt + 1);
    ELSE
        String.Assign(dst, "");
    END
END Extension;

(**
Match `str` against ``pattern`` similar to the unix shell.

- `"*"` - match any string including empty string except for path separator
- `"?"` - match any single character except for path separator
- Character classes are defined with brackets `"[abc]"`
- Ranges are defined with `"-"` : `"[a-Z]"`
- Range and character classes can be negated with `"!"` : `"[!a-Z]"`
 *)
PROCEDURE Match*(str-, pattern- : ARRAY OF CHAR) : BOOLEAN;
VAR
    pidx, sidx, slen, plen, patback, strback : LENGTH;
    p, s : CHAR;
    pmatch : BOOLEAN;

    PROCEDURE Range(VAR match : BOOLEAN): BOOLEAN;
    VAR
        i : LENGTH;
        ch, c1 : CHAR;
        neg, found : BOOLEAN;
    BEGIN
        i := pidx;
        IF (i >= plen) OR (pattern[i] = ']') THEN RETURN FALSE END;
        neg := FALSE;
        IF pattern[i] = '!' THEN
            neg := TRUE;
            INC(i);
            IF (i >= plen) OR (pattern[i] = ']') THEN RETURN FALSE END;
        END;
        found := FALSE;
        LOOP
            IF i >= plen THEN RETURN FALSE END;
            ch := pattern[i];
            INC(i);
            IF ch = ']' THEN EXIT END;
            IF ~Char.IsAlpha(ch) & ~Char.IsDigit(ch) THEN RETURN FALSE END;
            IF (i < plen) & (pattern[i] = '-') THEN
                c1 := ch;
                INC(i);
                IF i >= plen THEN RETURN FALSE END;
                ch := pattern[i];
                INC(i);
                IF ~Char.IsAlpha(ch) & ~Char.IsDigit(ch) THEN RETURN FALSE END;
                IF (s >= c1) & (s <= ch) THEN found := TRUE END;
            ELSE
                IF ch = s THEN found := TRUE END;
            END;
        END;
        pidx := i;
        IF (s = Char.NUL) OR (s = SEP) THEN
            match := FALSE
        ELSIF neg THEN
            match := ~found
        ELSE
            match := found
        END;
        RETURN TRUE
    END Range;
BEGIN
    slen := ArrayOfChar.Length(str);
    plen := ArrayOfChar.Length(pattern);
    pidx := 0; sidx := 0;
    patback := -1; strback := 0;
    LOOP
        IF pidx < plen THEN p := pattern[pidx] ELSE p := Char.NUL END;
        IF sidx < slen THEN s := str[sidx] ELSE s := Char.NUL END;
        IF p = '*' THEN
            INC(pidx);
            patback := pidx;
            strback := sidx;
        ELSIF p = '?' THEN
            IF (s # Char.NUL) & (s # SEP) THEN
                INC(pidx); INC(sidx)
            ELSIF (patback >= 0) & (strback < slen) & (str[strback] # SEP) THEN
                INC(strback);
                sidx := strback;
                pidx := patback
            ELSE
                RETURN FALSE
            END
        ELSE
            pmatch := FALSE;
            IF p = '[' THEN
                INC(pidx);
                IF Range(pmatch) THEN
                    IF pmatch THEN INC(sidx) END
                ELSE
                    pmatch := (s = '[');
                    IF pmatch THEN INC(sidx) END
                END
            ELSIF p = Char.NUL THEN
                IF s = Char.NUL THEN RETURN TRUE END;
                pmatch := FALSE
            ELSE
                pmatch := (s = p);
                IF pmatch THEN INC(pidx); INC(sidx) END
            END;
            IF ~pmatch THEN
                IF (patback >= 0) & (strback < slen) & (str[strback] # SEP) THEN
                    INC(strback);
                    sidx := strback;
                    pidx := patback
                ELSE
                    RETURN FALSE
                END
            END
        END
    END
END Match;

END OSPath.