(**
Set type implementation based on a hash table.

If life time handling of allocated of elements is needed
the callback procedures duplicate and dispose can be used.

By default the set only takes references of elements and
the caller is responsible for keeping elements alive.
*)
MODULE ADTSet (Element*, Hash*, Equal*) IN Std;

IMPORT SYSTEM;
IMPORT ADTVector(Element) IN Std;

TYPE
    WSET = SYSTEM.SET;
    DuplicateElementProc* = PROCEDURE(VAR dst: Element; src-: Element);
    DisposeElementProc* = PROCEDURE(VAR dst: Element);
    ElementVector* = ADTVector.Vector;
    Entry = POINTER TO EntryDesc;
    EntryDesc = RECORD-
        element : Element;
        deleted : BOOLEAN;
    END;
    Storage = POINTER TO ARRAY OF Entry;
    Set* = RECORD-
        storage : Storage;
        capacity, size : LENGTH;
        duplicate* : DuplicateElementProc;
        dispose* : DisposeElementProc;
    END;
    Iterator* = RECORD-
        storage : Storage;
        index : LENGTH;
    END;

(** defaults to assignment *)
PROCEDURE DefaultDuplicateElement* (VAR dst: Element; src-: Element);
BEGIN dst := src
END DefaultDuplicateElement;

(** defaults to no operation *)
PROCEDURE DefaultDisposeElement* (VAR dst: Element);
BEGIN END DefaultDisposeElement;

PROCEDURE NewStorage(VAR storage: Storage; VAR capacity : LENGTH);
VAR i : LENGTH;
    (* http://graphics.stanford.edu/~seander/bithacks.html#RoundUpPowerOf2Float *)
    PROCEDURE RoundUpPow2(x : LENGTH): LENGTH;
    BEGIN
        x := x - 1;
        x := LENGTH(WSET(x) + WSET(SYSTEM.LSH(x, -1)));
        x := LENGTH(WSET(x) + WSET(SYSTEM.LSH(x, -2)));
        x := LENGTH(WSET(x) + WSET(SYSTEM.LSH(x, -4)));
        x := LENGTH(WSET(x) + WSET(SYSTEM.LSH(x, -8)));
        x := LENGTH(WSET(x) + WSET(SYSTEM.LSH(x, -16)));
        RETURN x + 1
    END RoundUpPow2;
BEGIN
    IF capacity < 2 THEN capacity := 2 END;
    capacity := RoundUpPow2(capacity);
    NEW(storage, capacity);
    IF storage = NIL THEN capacity := 0 END;
    FOR i := 0 TO capacity - 1 DO storage[i] := NIL END;
END NewStorage;

(**
Initialize set storage to given capacity.
Capacity will be rounded up to nearest exponent of 2 size.
*)
PROCEDURE (VAR this : Set) Init*(capacity : LENGTH);
BEGIN
    NewStorage(this.storage, capacity);
    this.duplicate := DefaultDuplicateElement;
    this.dispose := DefaultDisposeElement;
    this.capacity := capacity;
    this.size := 0;
END Init;

(** Free set storage *)
PROCEDURE (VAR this : Set) Dispose*();
VAR
    current : Entry;
    i : LENGTH;
BEGIN
    IF this.storage = NIL THEN RETURN END;
    FOR i := 0 TO this.capacity - 1 DO
        current := this.storage[i];
        IF current # NIL THEN
            this.dispose(current.element);
            DISPOSE(current);
        END
    END;
    DISPOSE(this.storage);
    this.storage := NIL;
    this.size := 0;
    this.capacity := 0
END Dispose;

PROCEDURE (VAR this : Set) DeleteEntry(index : LENGTH);
VAR
    current : Entry;
    hole, next, home : LENGTH;
BEGIN
    this.storage[index].deleted := TRUE;
    DEC(this.size);
    hole := index;
    next := LENGTH(WSET(hole + 1) * WSET(this.capacity - 1));
    LOOP
        current := this.storage[next];
        IF current = NIL THEN EXIT END;
        IF ~current.deleted THEN
            home := LENGTH(WSET(Hash(current.element)) * WSET(this.capacity - 1));
            IF ((next > hole) & ((home <= hole) OR (home > next))) OR
               ((next < hole) & ((home <= hole) & (home > next))) THEN
                this.storage[hole] := current;
                this.storage[next].deleted := TRUE;
                hole := next;
            END
        END;
        next := LENGTH(WSET(next + 1) * WSET(this.capacity - 1));
        IF next = index THEN EXIT END;
    END;
    this.storage[hole].deleted := TRUE;
END DeleteEntry;

PROCEDURE (VAR this : Set) DisposeEntry(index : LENGTH);
VAR entry : Entry;
BEGIN
    entry := this.storage[index];
    this.dispose(entry.element);
    this.DeleteEntry(index);
END DisposeEntry;

(** Resize set storage. Called automatically *)
PROCEDURE (VAR this : Set) Resize(capacity : LENGTH): BOOLEAN;
VAR
    storage : Storage;
    current : Entry;
    i, len : LENGTH;

    PROCEDURE Add(VAR entry : Entry);
    VAR
        current : Entry;
        index, hash : LENGTH;
    BEGIN
        (* simplified as no duplicates or deleted entries expected *)
        hash := Hash(entry.element);
        index := LENGTH(WSET(hash) * WSET(this.capacity - 1));
        LOOP
            current := this.storage[index];
            IF current = NIL THEN EXIT END;
            index := LENGTH(WSET(index + 1) * WSET(this.capacity - 1));
        END;
        this.storage[index] := entry;
        INC(this.size);
    END Add;
BEGIN
    storage := this.storage;
    len := this.capacity;
    NewStorage(this.storage, capacity);
    IF capacity = 0 THEN
        this.storage := storage;
        RETURN FALSE
    END;
    this.size := 0;
    this.capacity := capacity;
    FOR i := 0 TO len - 1 DO
        current := storage[i];
        IF current # NIL THEN
            IF ~current.deleted THEN
                Add(current);
            ELSE
                this.dispose(current.element);
                DISPOSE(current)
            END
        END
    END;
    DISPOSE(storage);
    RETURN TRUE;
END Resize;

(** Return size of set *)
PROCEDURE (VAR this- : Set) Size*(): LENGTH;
VAR
    i, ret : LENGTH;
    entry : Entry;
BEGIN
    IF this.storage = NIL THEN RETURN 0 END;
    ret := 0;
    FOR i := 0 TO this.capacity - 1 DO
        entry := this.storage[i];
        IF (entry # NIL) & ~entry.deleted THEN INC(ret) END
    END;
    RETURN ret
END Size;

(** Return TRUE if set has given element *)
PROCEDURE (VAR this- : Set) In*(element- : Element): BOOLEAN;
VAR
    current : Entry;
    index, hash : LENGTH;
BEGIN
    IF this.storage = NIL THEN RETURN FALSE END;
    hash := Hash(element);
    index := LENGTH(WSET(hash) * WSET(this.capacity - 1));
    LOOP
        current := this.storage[index];
        IF current = NIL THEN EXIT
        ELSIF ~current.deleted THEN
            IF Equal(current.element, element) THEN RETURN TRUE END;
        END;
        index := LENGTH(WSET(index + 1) * WSET(this.capacity - 1));
    END;
    RETURN FALSE;
END In;

(** Add element to set *)
PROCEDURE (VAR this : Set) Incl* (element- : Element);
CONST SENTINEL = MIN(LENGTH);
VAR
    current : Entry;
    index, deleted, hash : LENGTH;
BEGIN
    ASSERT(this.storage # NIL);
    (* Expand size if load factor is >= 0.75 *)
    IF this.size >= (this.capacity DIV 2 + this.capacity DIV 4) THEN
        IGNORE(this.Resize(this.capacity * 2))
    END;
    deleted := SENTINEL;
    hash := Hash(element);
    index := LENGTH(WSET(hash) * WSET(this.capacity - 1));
    LOOP
        current := this.storage[index];
        IF current = NIL THEN EXIT
        ELSIF current.deleted & (deleted = SENTINEL) THEN
            deleted := index
        ELSIF Equal(current.element, element) THEN
            RETURN
        END;
        index := LENGTH(WSET(index + 1) * WSET(this.capacity - 1));
    END;
    IF deleted = SENTINEL THEN NEW(this.storage[index])
    ELSE index := deleted END;
    current := this.storage[index];
    IF current = NIL THEN RETURN END;
    current.deleted := FALSE;
    this.duplicate(current.element, element);
    INC(this.size)
END Incl;

(** Remove element from set. *)
PROCEDURE (VAR this : Set) Excl*(element- : Element);
VAR
    current : Entry;
    i : LENGTH;
BEGIN
    IF this.storage = NIL THEN RETURN END;
    i := LENGTH(WSET(Hash(element)) * WSET(this.capacity - 1));
    LOOP
        current := this.storage[i];
        IF current = NIL THEN RETURN END;
        IF ~current.deleted & Equal(current.element, element) THEN EXIT END;
        i := LENGTH(WSET(i + 1) * WSET(this.capacity - 1));
    END;
    this.DisposeEntry(i);
    IF this.size <= this.capacity DIV 10 THEN
        IGNORE(this.Resize(this.capacity DIV 2));
    END;
END Excl;

(** Clear set all elements without deallocation *)
PROCEDURE (VAR this : Set) Clear*();
VAR i : LENGTH;
BEGIN
    IF this.storage = NIL THEN RETURN END;
    FOR i := 0 TO this.capacity - 1 DO
        IF this.storage[i] # NIL THEN
            this.storage[i].deleted := TRUE
        END
    END;
    this.size := 0
END Clear;

(**
Remove arbitrary element from set and transfer it to the caller.
Return FALSE if the set is empty.
*)
PROCEDURE (VAR this : Set) Pop*(VAR element : Element): BOOLEAN;
VAR
    i : LENGTH;
    entry : Entry;
BEGIN
    IF this.storage = NIL THEN RETURN FALSE END;
    FOR i := 0 TO this.capacity - 1 DO
        entry := this.storage[i];
        IF (entry # NIL) & ~entry.deleted THEN
            element := entry.element;
            this.DeleteEntry(i);
            RETURN TRUE
        END
    END;
    RETURN FALSE
END Pop;

(**
Return Vector of elements.
Note: this potentially return a vector of reference to elements.
*)
PROCEDURE (VAR this- : Set) Elements*(): ElementVector;
VAR
    i : LENGTH;
    entry : Entry;
    ret : ElementVector;
BEGIN
    ret.Init(this.size);
    IF this.storage = NIL THEN RETURN ret END;
    FOR i := 0 TO this.capacity - 1 DO
        entry := this.storage[i];
        IF (entry # NIL) & ~entry.deleted THEN
            ret.Append(entry.element)
        END
    END;
    RETURN ret
END Elements;

(** Returns an iterator for the set. *)
PROCEDURE (VAR this- : Set) First* (VAR iterator: Iterator);
BEGIN
    iterator.storage := this.storage;
    iterator.index := 0;
END First;

(**
Advance iterator. Return `FALSE` if end is reached.
Note: this potentially set the key a reference.
*)
PROCEDURE (VAR this : Iterator) Next*(VAR element : Element) : BOOLEAN;
VAR entry : Entry;
BEGIN
    IF this.storage = NIL THEN RETURN FALSE END;
    WHILE this.index < LEN(this.storage^) DO
        entry := this.storage[this.index];
        INC(this.index);
        IF entry # NIL THEN
            IF ~entry.deleted THEN
                element := entry.element;
                RETURN TRUE
            END
        END
    END;
    RETURN FALSE
END Next;

(** Reset iterator to start of set. *)
PROCEDURE (VAR this : Iterator) Reset*();
BEGIN this.index := 0 END Reset;

END ADTSet.
