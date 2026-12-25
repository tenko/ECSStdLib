(** OS host dependent procedures. *)
MODULE OSHost IN Std;

IMPORT API := Linux IN API, SYSTEM;
IN Std IMPORT Const, Type, ArrayOfChar;

CONST
    INVALID_HANDLE* = -1;
    STDIN* = 0;
    STDOUT* = 1;
    STDERR* = 2;
    OFSRECLEN = 16;
    OFSSTR = 18;
    S_IFMT = 0F000H;
    S_IFDIR = 04000H;
    S_IFREG = 08000H;

TYPE
    HANDLE* = INTEGER;
    DirEntry *= RECORD
        handle : HANDLE;
        data : POINTER TO ARRAY OF SYSTEM.BYTE;
        size, idx : LENGTH;
        adr : SYSTEM.ADDRESS;
    END;
    DateTime* = RECORD
        year*, month*, day*, hour*, min*, sec*, msec*: INTEGER;
    END;
    ArgStr = POINTER TO - ARRAY MAX(LENGTH) OF CHAR;
    ADDRESS = SYSTEM.ADDRESS;
    StatRec = RECORD-
        st_dev: LENGTH;
        st_ino: LENGTH;
        st_nlink: LENGTH;
        st_mode: UNSIGNED32;
        st_uid: UNSIGNED32;
        st_gid: UNSIGNED32;
        pad0: UNSIGNED32;
        st_rdev: LENGTH;
        st_size: LENGTH;
        st_blksize: LENGTH;
        st_blocks: LENGTH;
        st_atime: LENGTH;
        st_atime_nsec: LENGTH;
        st_mtime: LENGTH;
        st_mtime_nsec: LENGTH;
        st_ctime: LENGTH;
        st_ctime_nsec: LENGTH;
        unused: ARRAY 3 OF LENGTH;
    END;

VAR
    errno : INTEGER;
  
VAR ^ argc ["_argc"]: INTEGER;
VAR ^ argv ["_argv"]: POINTER TO - ARRAY MAX(LENGTH) OF ArgStr;
PROCEDURE ^ GetEnv ["getenv"] (addr: SYSTEM.ADDRESS): SYSTEM.ADDRESS;

PROCEDURE ^ Stat ["sys_stat"] (pathname: SYSTEM.ADDRESS; statbuf: SYSTEM.ADDRESS): INTEGER;
PROCEDURE ^ IOCtl ["sys_ioctl"] (fd, cmd: INTEGER; arg: SYSTEM.ADDRESS): INTEGER;
PROCEDURE ^ Pipe ["sys_pipe"] (arg: SYSTEM.ADDRESS): INTEGER;
PROCEDURE ^ Dup2 ["sys_dup2"] (oldfd: CARDINAL; newfd: CARDINAL): INTEGER;
PROCEDURE ^ Fork ["sys_fork"] (): INTEGER;
PROCEDURE ^ Wait4 ["sys_wait4"] (pid : INTEGER; stat_addr: SYSTEM.ADDRESS; options: INTEGER; ru: SYSTEM.ADDRESS): INTEGER;
PROCEDURE ^ Kill ["sys_kill"] (pid : INTEGER; sig : INTEGER): INTEGER;
PROCEDURE ^ ExecVE ["sys_execve"] (filename: SYSTEM.ADDRESS; argv: SYSTEM.ADDRESS; envp: SYSTEM.ADDRESS): INTEGER;

PROCEDURE CheckForError(error : INTEGER);
BEGIN
    IF error < 0 THEN
        errno := ABS(error)
    END;
END CheckForError;

(**
Get length of program name string
*)
PROCEDURE ProgramNameLength*(): LENGTH;
BEGIN
    IF (argv # NIL) & (argv[0] # NIL) THEN
        RETURN ArrayOfChar.Length(argv[0]^)
    END;
    RETURN 0
END ProgramNameLength;

(**
Get program name
*)
PROCEDURE ProgramName*(VAR name : ARRAY OF CHAR);
BEGIN
    IF (argv # NIL) & (argv[0] # NIL) THEN
        ArrayOfChar.Assign(name, argv[0]^)
    ELSE
        ArrayOfChar.Clear(name)
    END
END ProgramName;

(**
Get number of program arguments
*)
PROCEDURE Args*(): LENGTH;
VAR i : LENGTH;
BEGIN
     i := 0;
     LOOP
        IF argv[i] = NIL THEN EXIT END;
        INC(i);
     END;
     RETURN i
END Args;

(**
Get length of argument string
*)
PROCEDURE ArgLength*(n : LENGTH): LENGTH;
BEGIN
    IF (argv # NIL) & (n < Args()) & (argv[n] # NIL) THEN
        RETURN ArrayOfChar.Length(argv[n]^)
    END;
    RETURN 0
END ArgLength;

(**
Get n-th argument
*)
PROCEDURE Arg*(VAR str : ARRAY OF CHAR; n : LENGTH);
BEGIN
    IF (argv # NIL) & (n < Args()) & (argv[n] # NIL) THEN
        ArrayOfChar.Assign(str, argv[n]^)
    ELSE
        ArrayOfChar.Clear(str)
    END
END Arg;

(** Open one of the standard streams STDIN, STDOUT or STDERR. Return TRUE on success. *)
PROCEDURE StdHandle*(VAR handle : HANDLE; type : INTEGER): BOOLEAN;
BEGIN
    IF (type # STDIN) &  (type # STDOUT) & (type # STDERR) THEN
        handle := INVALID_HANDLE;
        RETURN FALSE
    END;
    handle := type;
    RETURN TRUE
END StdHandle;

(** Read single key from console without echo. *)
PROCEDURE ConsoleReadKey*(): CHAR;
CONST
    TCGETS = 00005401H;
    TCSETSW = 00005403H;
    STDIN_FILENO = 0;
    ICANON = 1;
    ECHO = 3;
TYPE
    Termios = RECORD-
        c_iflag: INTEGER;
        c_oflag: INTEGER;
        c_cflag: INTEGER;
        c_lflag: INTEGER;
        c_cc: ARRAY 64 OF SYSTEM.BYTE;
    END;
VAR
    termios : Termios;
    saved : INTEGER;
    s : SET;
    ret : CHAR;
BEGIN
    IGNORE(IOCtl(STDIN_FILENO, TCGETS, SYSTEM.ADR(termios)));
    saved := termios.c_lflag;
    s := SET(termios.c_lflag);
    s := s - {ICANON} - {ECHO};
    termios.c_lflag := SYSTEM.VAL(INTEGER, s);
    IGNORE(IOCtl(STDIN_FILENO, TCSETSW, SYSTEM.ADR(termios)));
    IF API.Read(STDIN_FILENO, SYSTEM.ADR(ret), 1) # 1 THEN
        ret := 00X;
    END;
    termios.c_lflag := saved;
    IGNORE(IOCtl(STDIN_FILENO, TCSETSW, SYSTEM.ADR(termios)));
    RETURN ret;
END ConsoleReadKey;

(** Open new or existing file with mode flags. Return TRUE on success. *)
PROCEDURE FileOpen*(VAR handle : HANDLE; filename- : ARRAY OF CHAR; mode : SET): BOOLEAN;
VAR
    flags, mode_t: INTEGER;
BEGIN
    flags := -1;
    mode_t := 0;
    IF mode = {} THEN
        flags := API.O_RDONLY;
    ELSE
        IF mode * Const.AccessWrite # {} THEN
            IF mode * Const.AccessRead # {} THEN
                flags := API.O_RDWR;
            ELSE
                flags := API.O_WRONLY;
            END;
        ELSIF mode * Const.AccessRead # {} THEN
            flags := API.O_RDONLY;
        END;
    END;
    IF flags = -1 THEN
        handle := INVALID_HANDLE;
        RETURN FALSE;
    END;
    IF mode * Const.AccessWrite # {} THEN
        flags := flags + API.O_CREAT;
        IF  mode * Const.ModeNew # {} THEN
            flags := flags + API.O_TRUNC;
        END;
        mode_t := 644O;
    END;
    handle := API.Open(PTR(filename[0]), flags, mode_t);
    IF handle < 0 THEN
        CheckForError(handle);
        handle := INVALID_HANDLE;
        RETURN FALSE
    END;
    RETURN TRUE
END FileOpen;

(** Close file. Return TRUE if success *)
PROCEDURE FileClose*(handle : HANDLE): BOOLEAN;
VAR ret : INTEGER;
BEGIN
    ret := API.Close(handle);
    IF ret < 0 THEN
        CheckForError(ret);
        ret := -1
    END;
    RETURN ret >= 0
END FileClose;

(**
Read from file into buffer.
Return number of bytes actually read or -1 on failure.
*)
PROCEDURE FileRead*(handle : HANDLE; buffer : ADDRESS; len : LENGTH): LENGTH;
VAR ret : LENGTH;
BEGIN
    ret := API.Read(handle, buffer, len);
    IF ret < 0 THEN
        CheckForError(INTEGER(ret));
        ret := -1
    END;
    RETURN ret
END FileRead;

(**
Write from buffer into file.
Return number of bytes actually written or -1 on failure.
*)
PROCEDURE FileWrite*(handle : HANDLE; buffer : ADDRESS; len : LENGTH): LENGTH;
VAR ret : LENGTH;
BEGIN
    ret := API.Write(handle, buffer, len);
    IF ret < 0 THEN
        CheckForError(INTEGER(ret));
        ret := -1
    END;
    RETURN ret
END FileWrite;

(*
Write from from buffer to std file handle.
Return number of bytes actually written or -1 on failure.
*)
PROCEDURE FileStdWrite*(handle : HANDLE; buffer : ADDRESS; len : LENGTH): LENGTH;
VAR ret : LENGTH;
BEGIN
    ret := API.Write(handle, buffer, len);
    IF ret < 0 THEN
        CheckForError(INTEGER(ret));
        ret := -1
    END;
    RETURN ret
END FileStdWrite;

(**
Set byte position in file. Return new position or -1 in case of failure.
*)
PROCEDURE FileSeek*(handle : HANDLE; offset : LENGTH; mode : INTEGER): LENGTH;
VAR
    mod : INTEGER;
    ret : LENGTH;
BEGIN
    CASE mode OF
          Const.SeekSet  : mod := API.SEEK_SET;
        | Const.SeekCur  : mod := API.SEEK_CUR;
        | Const.SeekEnd  : mod := API.SEEK_END;
    ELSE
        RETURN -1
    END;
    ret := API.LSeek(handle, offset, mod);
    IF ret < 0 THEN
        CheckForError(INTEGER(ret));
        RETURN -1
    END;
    RETURN ret
END FileSeek;

(* Return byte position in file or -1 on failure. *)
PROCEDURE FileTell*(handle : HANDLE): LENGTH;
VAR ret : LENGTH;
BEGIN
    ret := API.LSeek(handle, 0, API.SEEK_CUR);
    IF ret < 0 THEN
        CheckForError(INTEGER(ret));
        RETURN -1
    END;
    RETURN ret
END FileTell;

(* Set end of file to current position. *)
PROCEDURE FileSetSize*(handle : HANDLE): BOOLEAN;
VAR size : LENGTH;
BEGIN
    size := FileTell(handle);
    IF size < 0 THEN
        CheckForError(INTEGER(size));
        RETURN FALSE
    END;
    IF API.FTruncate(handle, size) # 0 THEN RETURN FALSE END;
    RETURN TRUE
END FileSetSize;

(* Truncate file to given size *)
PROCEDURE FileTruncate*(handle : HANDLE; size : LENGTH): LENGTH;
VAR ret : INTEGER;
BEGIN
    ret := API.FTruncate(handle, size);
    IF ret < 0 THEN
        CheckForError(ret);
        RETURN -1
    END;
    IF ret # 0 THEN RETURN -1 END;
    RETURN size
END FileTruncate;

(*
Flush buffered write operations to disk.
Return TRUE on success.
*)
PROCEDURE FileFlush*(handle : HANDLE): BOOLEAN;
BEGIN RETURN TRUE
END FileFlush;

(** Check if file exists *)
PROCEDURE FileExists*(filename- : ARRAY OF CHAR): BOOLEAN;
VAR
    stat : StatRec;
    ret : INTEGER;
BEGIN
    ret := Stat(SYSTEM.ADR(filename[0]), SYSTEM.ADR(stat));
    CheckForError(ret);
    RETURN ret = 0
END FileExists;

(** Try to remove file. Return `TRUE` on success *)
PROCEDURE FileRemove*(filename- : ARRAY OF CHAR): BOOLEAN;
VAR ret : INTEGER;
BEGIN
    ret := API.Unlink(PTR(filename[0]));
    CheckForError(ret);
    RETURN ret = 0
END FileRemove;

(** Try to rename file. Return `TRUE` on success *)
PROCEDURE FileRename*(oldname-, newname-: ARRAY OF CHAR): BOOLEAN;
VAR ret : INTEGER;
BEGIN
    ret := API.Rename(PTR(oldname[0]), PTR(newname[0]));
    CheckForError(ret);
    RETURN ret = 0
END FileRename;

(** Try to get modification time for file. Return `TRUE` on success *)
PROCEDURE FileModificationTime*(VAR time : DateTime; VAR delta : HUGEINT; filename-: ARRAY OF CHAR): BOOLEAN;
VAR
    stat : StatRec;
    ret : INTEGER;
BEGIN
    ret := Stat(SYSTEM.ADR(filename[0]), SYSTEM.ADR(stat));
    CheckForError(ret);
    IF ret # 0 THEN RETURN FALSE END;
    time.year := 1970;
    time.month := 1;
    time.day := 1;
    time.hour := 0;
    time.min := 0;
    time.sec := 0;
    time.msec := 0;
    delta := stat.st_mtime;
    RETURN TRUE
END FileModificationTime;

(** Open file/directory listing *)
PROCEDURE DirOpen*(VAR dir: DirEntry; name-: ARRAY OF CHAR);
VAR sname : ARRAY 2 OF CHAR;
BEGIN
    IF ArrayOfChar.Length(name) = 0 THEN
        sname := '.';
        dir.handle := API.Open(PTR(sname[0]), API.O_RDONLY + API.O_DIRECTORY, 0);
    ELSE
        dir.handle := API.Open(PTR(name[0]), API.O_RDONLY + API.O_DIRECTORY, 0);
    END;
    IF dir.handle < 0 THEN
        CheckForError(dir.handle);
        dir.handle := INVALID_HANDLE;
        RETURN
    END;
    NEW(dir.data, 4096);
    dir.adr := SYSTEM.ADR(dir.data[0]);
    dir.size := -1;
END DirOpen;

(** Close directory listing *)
PROCEDURE DirClose*(VAR dir: DirEntry);
VAR ret : INTEGER;
BEGIN
    IF dir.handle # INVALID_HANDLE THEN
        ret := API.Close(dir.handle);
        CheckForError(ret);
        dir.handle := INVALID_HANDLE
    END;
    IF dir.data # NIL THEN
        DISPOSE(dir.data);
    END;
    dir.size := -1;
END DirClose;

(** Return FALSE when end of file/directory listing is reached *)
PROCEDURE DirNext*(VAR dir: DirEntry): BOOLEAN;
VAR
    reclen : UNSIGNED16;
BEGIN
    IF dir.handle # INVALID_HANDLE THEN
        IF (dir.size = -1) OR (dir.idx >= dir.size) THEN
            dir.size := API.GetDents(dir.handle, dir.adr, 4096);
            IF (dir.size = -1) OR (dir.size = 0) THEN
                dir.size := -1;
                RETURN FALSE
            END;
            dir.idx := 0;
        ELSE
            SYSTEM.GET(dir.adr + dir.idx + OFSRECLEN, reclen);
            INC(dir.idx, reclen);
            IF dir.idx >= dir.size THEN
                dir.size := API.GetDents(dir.handle, dir.adr, 4096);
                IF (dir.size = -1) OR (dir.size = 0) THEN
                    dir.size := -1;
                    RETURN FALSE
                END;
                dir.idx := 0;
            END;
        END;
        RETURN TRUE
    END;
    RETURN FALSE
END DirNext;

(** Return length of current directory listing name string *)
PROCEDURE DirNameLength*(VAR dir: DirEntry): LENGTH;
VAR
    c : CHAR;
    i, idx : LENGTH;
BEGIN
    IF (dir.handle # INVALID_HANDLE) & (dir.size # -1) THEN
        i := 0;
        idx := dir.idx + OFSSTR;
        WHILE idx + i < dir.size DO
            SYSTEM.GET(dir.adr + idx + i, c);
            IF c = 00X THEN RETURN i END;
            INC(i);
        END;
    END;
    RETURN 0
END DirNameLength;

(** Return current directory listing name *)
PROCEDURE DirName*(dir-: DirEntry; VAR name: ARRAY OF CHAR);
VAR
    c : CHAR;
    i, idx : LENGTH;
BEGIN
    i := 0;
    IF (dir.handle # INVALID_HANDLE) & (dir.size # -1) THEN
        idx := dir.idx + OFSSTR;
        LOOP
            IF (idx + i >= dir.size) OR (i >= LEN(name) - 1) THEN EXIT END;
            SYSTEM.GET(dir.adr + idx + i, c);
            IF c = 00X THEN EXIT END;
            name[i] := c;
            INC(i);
        END;
    END;
    name[i] := 00X
END DirName;

(** Return TRUE if current entry is a directory *)
PROCEDURE DirIsDir*(dir-: DirEntry): BOOLEAN;
VAR
    stat : StatRec;
    ret : INTEGER;
BEGIN
    IF (dir.handle # INVALID_HANDLE) & (dir.size # -1) THEN
        ret := Stat(dir.adr + dir.idx + OFSSTR, SYSTEM.ADR(stat));
        CheckForError(ret);
        IF ret # 0 THEN
            RETURN FALSE
        END;
        RETURN UNSIGNED32(SET32(stat.st_mode) * SET32(S_IFMT)) = S_IFDIR;
    END;
    RETURN FALSE;
END DirIsDir;

(** Return TRUE if current entry is a file *)
PROCEDURE DirIsFile*(dir-: DirEntry): BOOLEAN;
VAR
    stat : StatRec;
    ret : INTEGER;
BEGIN
    IF (dir.handle # INVALID_HANDLE) & (dir.size # -1) THEN
        ret := Stat(dir.adr + dir.idx + OFSSTR, SYSTEM.ADR(stat));
        CheckForError(ret);
        IF ret # 0 THEN
            RETURN FALSE
        END;
        RETURN UNSIGNED32(SET32(stat.st_mode) * SET32(S_IFMT)) = S_IFREG;
    END;
    RETURN FALSE;
END DirIsFile;

(** Get current local time *)
PROCEDURE GetTime*(VAR time : DateTime; VAR delta : HUGEINT);
BEGIN
    time.year := 1970;
    time.month := 1;
    time.day := 1;
    time.hour := 0;
    time.min := 0;
    time.sec := 0;
    time.msec := 0;
    delta := API.Time(NIL);
    IF delta < 0 THEN
        CheckForError(INTEGER(delta));
        delta := -1;
    END;
END GetTime;

(** Get local time UTC offset *)
PROCEDURE GetTimeZoneOffset*(): INTEGER;
BEGIN RETURN 0
END GetTimeZoneOffset;

(** Get string length of the current directory *)
PROCEDURE CDNameLength*(): LENGTH;
VAR
    str : ARRAY 64 OF CHAR;
    arr : POINTER TO ARRAY OF CHAR;
    len : LENGTH;
    ret : ADDRESS;
BEGIN
    ret := SYSTEM.VAL(ADDRESS, API.GetCWD(PTR(str[0]), 64));
    IF ret < 0 THEN
        CheckForError(INTEGER(ret));
        RETURN 0
    END;
    IF ret = 0 THEN
        NEW(arr, 4096);
        IF arr = NIL THEN RETURN -1 END;
        ret := SYSTEM.VAL(ADDRESS, API.GetCWD(PTR(arr^[0]), 4096));
        IF ret <= 0 THEN
            CheckForError(INTEGER(ret));
            RETURN 0
        END;
        len := ArrayOfChar.Length(arr^);
        DISPOSE(arr);
        RETURN len
    END;
    RETURN ArrayOfChar.Length(str)
END CDNameLength;

(** Get the current directory *)
PROCEDURE CDName*(VAR name: ARRAY OF CHAR; length: LENGTH);
VAR ret : ADDRESS;
BEGIN
    ret := SYSTEM.VAL(ADDRESS, API.GetCWD(PTR(name[0]), length));
    IF ret < 0 THEN CheckForError(INTEGER(ret)) END;
END CDName;

(** Set the current directory *)
PROCEDURE SetCD*(name-: ARRAY OF CHAR): BOOLEAN;
VAR ret : INTEGER;
BEGIN
    ret := API.ChDir(PTR(name[0]));
    IF ret < 0 THEN CheckForError(ret) END;
    RETURN ret = 0
END SetCD;

(** Try to create directory. Return `TRUE` on success *)
PROCEDURE CreateDirectory*(name-: ARRAY OF CHAR): BOOLEAN;
VAR ret : INTEGER;
BEGIN
    ret := API.MkDir(PTR(name[0]), 755O);
    IF ret < 0 THEN CheckForError(ret) END;
    RETURN ret = 0
END CreateDirectory;

(** Try to delete directory. Return `TRUE` on success *)
PROCEDURE RemoveDirectory*(name-: ARRAY OF CHAR): BOOLEAN;
VAR ret : INTEGER;
BEGIN
    ret := API.RmDir(PTR(name[0]));
    IF ret < 0 THEN CheckForError(ret) END;
    RETURN ret = 0
END RemoveDirectory;

(** Get string length of the environment variable *)
PROCEDURE EnvVarLength*(name-: ARRAY OF CHAR): LENGTH;
VAR
    adr : ADDRESS;
    c : CHAR;
    i : LENGTH;
BEGIN
    adr := GetEnv(SYSTEM.ADR(name[0]));
    IF adr < 0 THEN CheckForError(INTEGER(adr)) END;
    IF adr <= 0 THEN RETURN 0 END;
    i := 0;
    LOOP
        SYSTEM.GET(adr + i, c);
        IF c = 00X THEN EXIT END;
        INC(i);
    END;
    RETURN i;
END EnvVarLength;

(** Get environment variable *)
PROCEDURE EnvVar*(VAR value: ARRAY OF CHAR; name-: ARRAY OF CHAR);
VAR
    adr : ADDRESS;
    c : CHAR;
    i : LENGTH;
BEGIN
    adr := GetEnv(SYSTEM.ADR(name[0]));
    IF adr < 0 THEN CheckForError(INTEGER(adr)) END;
    IF adr = 0 THEN
        value[0] := 00X;
        RETURN
    END;
    i := 0;
    LOOP
        SYSTEM.GET(adr + i, c);
        IF (c = 00X) OR (i >= LEN(value) - 1) THEN EXIT END;
        value[i] := c;
        INC(i);
    END;
    value[i] := 00X;
END EnvVar;

(**
Execute cmd with arguments.
STDIN, STDOUT & STDERR is redirected to /dev/null.
Returns 0 on success.
*)
PROCEDURE ExecuteArgs*(cmd- : ARRAY OF CHAR; args- : ARRAY OF Type.STRING): INTEGER;
TYPE
    PCHAR = POINTER TO VAR- CHAR;
VAR
    argv : POINTER TO ARRAY OF PCHAR;
    filename : ARRAY 32 OF CHAR;
    i : LENGTH;
    status, pid, outfd, infd : INTEGER;
BEGIN
    status := -1;
    (* build argument array *)
    NEW(argv, LEN(args) + 2);
    IF argv = NIL THEN RETURN -1 END;
    argv[0] := PTR(cmd[0]);
    FOR i := 0 TO LEN(args) - 1 DO
        argv[i + 1] := PTR(args[i]^[0]);
    END;
    argv[LEN(args) + 1] := NIL;
    (* Fork process *)
    pid := Fork();
	IF pid = -1 THEN RETURN -1
	ELSIF pid = 0 THEN
	   (* In child process *)
	   (* redirect stdin *)
	   filename := "/dev/null";
	   infd := API.Open(PTR(filename[0]), API.O_RDWR + API.O_CREAT, 0666O);
       IF infd = -1 THEN API.ExitGroup(1) END;
       IF Dup2(infd, 0) = -1 THEN API.ExitGroup(1) END;
       (* redirect stdout & stderr *)
       outfd := API.Open(PTR(filename[0]), API.O_WRONLY + API.O_CREAT, 0666O);
       IF outfd = -1 THEN API.ExitGroup(1) END;
       IF Dup2(outfd, 1) = -1 THEN API.ExitGroup(1) END;
       IF Dup2(outfd, 2) = -1 THEN API.ExitGroup(1) END;
	   IGNORE(ExecVE(SYSTEM.ADR(cmd[0]), SYSTEM.ADR(argv^[0]), 0));
       API.ExitGroup(1) (* only on failure *)
	ELSE
	   IGNORE(Wait4(pid, SYSTEM.ADR(status), 0, 0));
    END;
    DISPOSE(argv);
    RETURN status
END ExecuteArgs;

(**
Execute cmd with arguments and capture STDOUT & STDERR.
STDIN is redirected to /dev/null.
Returns 0 on success.
*)
PROCEDURE ExecuteWithCapture*(cmd- : ARRAY OF CHAR; args- : ARRAY OF Type.STRING; VAR fh : Type.Stream): INTEGER;
TYPE
    PCHAR = POINTER TO VAR- CHAR;
VAR
    argv : POINTER TO ARRAY OF PCHAR;
    buffer : ARRAY 256 OF SYSTEM.BYTE;
    filename : ARRAY 32 OF CHAR;
    pipefd : ARRAY 2 OF INTEGER;
    i, len : LENGTH;
    status, pid, infd: INTEGER;
BEGIN
    status := -1;
    IF fh.Closed() OR ~fh.Writeable() THEN RETURN -1 END;
    (* Create pipe *)
	IF Pipe(SYSTEM.ADR(pipefd[0])) = -1 THEN RETURN -1 END;
    (* build argument array *)
    NEW(argv, LEN(args) + 2);
    IF argv = NIL THEN RETURN -1 END;
    argv[0] := PTR(cmd[0]);
    FOR i := 0 TO LEN(args) - 1 DO
        argv[i + 1] := PTR(args[i]^[0]);
    END;
    argv[LEN(args) + 1] := NIL;
    (* Fork process *)
    pid := Fork();
	IF pid = -1 THEN RETURN -1
	ELSIF pid = 0 THEN
	   (* In child process *)
	   (* redirect stdin *)
	   filename := "/dev/null";
	   infd := API.Open(PTR(filename[0]), API.O_RDWR + API.O_CREAT, 0666O);
       IF infd = -1 THEN API.ExitGroup(1) END;
       IF Dup2(infd, 0) = -1 THEN API.ExitGroup(1) END;
       (* redirect stdout & stderr *)
       IGNORE(API.Close(pipefd[0]));
       IF Dup2(pipefd[1], 1) = -1 THEN API.ExitGroup(1) END;
       IF Dup2(pipefd[1], 2) = -1 THEN API.ExitGroup(1) END;
	   IGNORE(ExecVE(SYSTEM.ADR(cmd[0]), SYSTEM.ADR(argv^[0]), 0));
       API.ExitGroup(1) (* only on failure *)
	ELSE
	   IGNORE(API.Close(pipefd[1]));
	   LOOP
	       len := API.Read(pipefd[0], SYSTEM.ADR(buffer[0]), LEN(buffer));
	       IF len <= 0 THEN EXIT END;
	       IGNORE(fh.WriteBytes(buffer, 0, len));
	   END;
	   IGNORE(Wait4(pid, SYSTEM.ADR(status), 0, 0));
	   IGNORE(API.Close(pipefd[0]));
    END;
    DISPOSE(argv);
    RETURN status
END ExecuteWithCapture;

(** Exit with return code *)
PROCEDURE Exit*(code : INTEGER);
BEGIN API.Exit(code)
END Exit;

(** Get last error code or OK on no error. *)
PROCEDURE GetLastError*(VAR error: INTEGER);
CONST
    EPERM       = 1;
    ENOENT      = 2;
    EACCES      = 13;
    EEXIST      = 17;
    ENOTDIR     = 20;
    EINVAL      = 22;
    ENOTEMPTY   = 39;
BEGIN
    CASE errno OF
          0 : error := Const.OK
        | ENOENT, EINVAL : error := Const.ErrorFileNotFound
        | ENOTDIR : error := Const.ErrorPathNotFound
        | EACCES : error := Const.ErrorNoAccess
        | EPERM : error := Const.ErrorLocked
        | ENOTEMPTY : error := Const.ErrorDirNotEmpty
        | EEXIST : error := Const.ErrorAlreadyExists
    ELSE
        error := Const.ErrorUnknown
    END;
END GetLastError;

BEGIN
    argc := -1;
    errno := 0;
END OSHost.
