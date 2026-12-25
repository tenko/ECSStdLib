(**
Dictionary which implementes an hash table.

If life time handling of allocated keys and values is needed
the callback procedures duplicateKey/Value and disposeKey/Value can be used.

By default the dictionary only takes references of keys & elements and
the caller is responsible for keeping them alive.
*)
MODULE ADTDictionary (Key*, Value*, Hash*, Equal*) IN Std;

IMPORT SYSTEM;
IMPORT ADTKeyVector := ADTVector(Key) IN Std;
IMPORT ADTValueVector := ADTVector(Value) IN Std;

TYPE
    WSET = SYSTEM.SET;

    DuplicateKeyProc* = PROCEDURE(VAR dst: Key; src-: Key);
    DisposeKeyProc* = PROCEDURE(VAR dst: Key);
    DuplicateValueProc* = PROCEDURE(VAR dst: Value; src-: Value);
    DisposeValueProc* = PROCEDURE(VAR dst: Value);

    ValueVector* = ADTValueVector.Vector;
    KeyVector* = ADTKeyVector.Vector;
    Entry = POINTER TO EntryDesc;
    EntryDesc = RECORD-
        key : Key;
        value : Value;
    END;
    Storage = POINTER TO ARRAY OF Entry;
    Dictionary* = RECORD-
        storage : Storage;
        duplicateKey* : DuplicateKeyProc;
        disposeKey* : DisposeKeyProc;
        duplicateValue* : DuplicateValueProc;
        disposeValue* : DisposeValueProc;
        capacity, size : LENGTH;
    END;
    Iterator* = RECORD-
        storage : Storage;
        index : LENGTH;
    END;

(** defaults to assignment *)
PROCEDURE DefaultDuplicateKey* (VAR dst: Key; src-: Key);
BEGIN dst := src
END DefaultDuplicateKey;

(** defaults to no operation *)
PROCEDURE DefaultDisposeKey* (VAR dst: Key);
BEGIN END DefaultDisposeKey;

(** defaults to assignment *)
PROCEDURE DefaultDuplicateValue* (VAR dst: Value; src-: Value);
BEGIN dst := src
END DefaultDuplicateValue;

(** defaults to no operation *)
PROCEDURE DefaultDisposeValue* (VAR dst: Value);
BEGIN END DefaultDisposeValue;

PROCEDURE NewStorage(VAR storage: Storage; VAR capacity : LENGTH);
CONST SHIFT32 = SEL(SIZE(LENGTH) = 8, -32, 0);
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
        x := LENGTH(WSET(x) + WSET(SYSTEM.LSH(x, SHIFT32)));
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
Initialize dictionary storage to given capacity.
Capacity will be rounded up to the next power of 2 (minimum 2).
*)
PROCEDURE (VAR this : Dictionary) Init*(capacity : LENGTH);
BEGIN
    NewStorage(this.storage, capacity);
    this.duplicateKey := DefaultDuplicateKey;
    this.disposeKey := DefaultDisposeKey;
    this.duplicateValue := DefaultDuplicateValue;
    this.disposeValue := DefaultDisposeValue;
    this.capacity := capacity;
    this.size := 0;
END Init;

(** Free dictionary storage *)
PROCEDURE (VAR this : Dictionary) Dispose*();
VAR
    current : Entry;
    i : LENGTH;
BEGIN
    IF this.storage = NIL THEN RETURN END;
    FOR i := 0 TO this.capacity - 1 DO
        current := this.storage[i];
        IF current # NIL THEN
            this.disposeKey(current.key);
            this.disposeValue(current.value);
            DISPOSE(current);
        END
    END;
    DISPOSE(this.storage);
    this.storage := NIL;
    this.size := 0;
    this.capacity := 0
END Dispose;

PROCEDURE (VAR this : Dictionary) DeleteEntry(index : LENGTH);
VAR
    removed, current : Entry;
    hole, next, home : LENGTH;
BEGIN
    removed := this.storage[index];
    DEC(this.size);
    hole := index;
    next := LENGTH(WSET(hole + 1) * WSET(this.capacity - 1));
    LOOP
        current := this.storage[next];
        IF current = NIL THEN EXIT END;
        home := LENGTH(WSET(Hash(current.key)) * WSET(this.capacity - 1));
        IF ((next > hole) & ((home <= hole) OR (home > next))) OR
           ((next < hole) & ((home <= hole) & (home > next))) THEN
            this.storage[hole] := current;
            hole := next;
        END;
        next := LENGTH(WSET(next + 1) * WSET(this.capacity - 1));
        IF next = index THEN EXIT END;
    END;
    this.storage[hole] := NIL;
    DISPOSE(removed);
END DeleteEntry;

PROCEDURE (VAR this : Dictionary) DisposeEntry(index : LENGTH);
VAR entry : Entry;
BEGIN
    entry := this.storage[index];
    this.disposeKey(entry.key);
    this.disposeValue(entry.value);
    this.DeleteEntry(index);
END DisposeEntry;

(* Resize dictionary storage. Called automatic *)
PROCEDURE (VAR this : Dictionary) Resize(capacity : LENGTH): BOOLEAN;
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
        hash := Hash(entry.key);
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
            Add(current);
        END
    END;
    DISPOSE(storage);
    RETURN TRUE;
END Resize;

(** Return size of dictionary *)
PROCEDURE (VAR this- : Dictionary) Size*(): LENGTH;
BEGIN
    IF this.storage = NIL THEN RETURN 0 END;
    RETURN this.size
END Size;

(** Return TRUE if dictionary has item with given key *)
PROCEDURE (VAR this- : Dictionary) HasKey*(key- : Key): BOOLEAN;
VAR
    current : Entry;
    index, start, hash : LENGTH;
BEGIN
    IF this.storage = NIL THEN RETURN FALSE END;
    hash := Hash(key);
    index := LENGTH(WSET(hash) * WSET(this.capacity - 1));
    start := index;
    LOOP
        current := this.storage[index];
        IF current = NIL THEN EXIT END;
        IF Equal(current.key, key) THEN RETURN TRUE END;
        index := LENGTH(WSET(index + 1) * WSET(this.capacity - 1));
        IF index = start THEN EXIT END;
    END;
    RETURN FALSE;
END HasKey;

(** Set or update item with given key to value *)
PROCEDURE (VAR this : Dictionary) Set* (key- : Key; value- : Value);
VAR
    current : Entry;
    index, start, hash : LENGTH;
BEGIN
    ASSERT(this.storage # NIL);
    (* Expand size if load factor is >= 0.75 *)
    IF this.size >= (this.capacity DIV 2 + this.capacity DIV 4) THEN
        IGNORE(this.Resize(this.capacity * 2))
    END;
    hash := Hash(key);
    index := LENGTH(WSET(hash) * WSET(this.capacity - 1));
    start := index;
    LOOP
        current := this.storage[index];
        IF current = NIL THEN EXIT
        ELSIF Equal(current.key, key) THEN
            this.duplicateValue(current.value, value);
            RETURN
        END;
        index := LENGTH(WSET(index + 1) * WSET(this.capacity - 1));
        IF index = start THEN RETURN END;
    END;
    NEW(this.storage[index]);
    current := this.storage[index];
    IF current = NIL THEN RETURN END;
    this.duplicateKey(current.key, key);
    this.duplicateValue(current.value, value);
    INC(this.size)
END Set;

(**
Get value and return TRUE if dictionary has item with given key.
Note: this potentially return a reference to the value.
*)
PROCEDURE (VAR this- : Dictionary) Get*(key- : Key; VAR value : Value): BOOLEAN;
VAR
    current : Entry;
    index, start, hash : LENGTH;
BEGIN
    IF this.storage = NIL THEN RETURN FALSE END;
    hash := Hash(key);
    index := LENGTH(WSET(hash) * WSET(this.capacity - 1));
    start := index;
    LOOP
        current := this.storage[index];
        IF current = NIL THEN EXIT END;
        IF Equal(current.key, key) THEN
            value := current.value;
            RETURN TRUE
        END;
        index := LENGTH(WSET(index + 1) * WSET(this.capacity - 1));
        IF index = start THEN EXIT END;
    END;
    RETURN FALSE;
END Get;

(** Remove item from dictionary. Return TRUE if item present and was removed *)
PROCEDURE (VAR this : Dictionary) Remove*(key- : Key): BOOLEAN;
VAR
    current : Entry;
    i, start : LENGTH;
BEGIN
    IF this.storage = NIL THEN RETURN FALSE END;
    i := LENGTH(WSET(Hash(key)) * WSET(this.capacity - 1));
    start := i;
    LOOP
        current := this.storage[i];
        IF current = NIL THEN RETURN FALSE END;
        IF Equal(current.key, key) THEN EXIT END;
        i := LENGTH(WSET(i + 1) * WSET(this.capacity - 1));
        IF i = start THEN RETURN FALSE END;
    END;
    this.DisposeEntry(i);
    IF (this.capacity > 2) & (this.size <= this.capacity DIV 10) THEN
        IGNORE(this.Resize(this.capacity DIV 2));
    END;
    RETURN TRUE;
END Remove;

(** Remove item from dictionary if present *)
PROCEDURE (VAR this : Dictionary) Discard*(key- : Key);
BEGIN IGNORE(this.Remove(key))
END Discard;

(** Remove all items from dictionary while keeping storage allocated *)
PROCEDURE (VAR this : Dictionary) Clear*();
VAR
    current : Entry;
    i : LENGTH;
BEGIN
    IF this.storage = NIL THEN RETURN END;
    FOR i := 0 TO this.capacity - 1 DO
        current := this.storage[i];
        IF current # NIL THEN
            this.disposeKey(current.key);
            this.disposeValue(current.value);
            DISPOSE(current);
            this.storage[i] := NIL
        END
    END;
    this.size := 0
END Clear;

(**
Remove arbitrary item from dictionary and set key.
Return FALSE if dictionary is empty.
Note: this potentially transfers key ownership to caller.
*)
PROCEDURE (VAR this : Dictionary) Pop*(VAR key : Key): BOOLEAN;
VAR
    i : LENGTH;
    entry : Entry;
BEGIN
    IF this.storage = NIL THEN RETURN FALSE END;
    FOR i := 0 TO this.capacity - 1 DO
        entry := this.storage[i];
        IF entry # NIL THEN
            key := entry.key;
            this.disposeValue(entry.value);
            this.DeleteEntry(i);
            RETURN TRUE
        END
    END;
    RETURN FALSE
END Pop;

(**
Remove arbitrary item from dictionary and set key and value to item.
Return FALSE if dictionary is empty.
Note: this potentially transfers key and value ownership to caller.
*)
PROCEDURE (VAR this : Dictionary) PopItem*(VAR key : Key; VAR value : Value): BOOLEAN;
VAR
    i : LENGTH;
    entry : Entry;
BEGIN
    IF this.storage = NIL THEN RETURN FALSE END;
    FOR i := 0 TO this.capacity - 1 DO
        entry := this.storage[i];
        IF entry # NIL THEN
            key := entry.key;
            value := entry.value;
            this.DeleteEntry(i);
            RETURN TRUE
        END
    END;
    RETURN FALSE
END PopItem;

(**
Return Vector of keys.
Note: this potentially return a vector of reference to keys.
*)
PROCEDURE (VAR this- : Dictionary) Keys*(): KeyVector;
VAR
    i : LENGTH;
    entry : Entry;
    ret : KeyVector;
BEGIN
    IF this.size > 0 THEN ret.Init(this.size)
    ELSE ret.Init(1) END;
    IF this.storage = NIL THEN RETURN ret END;
    FOR i := 0 TO this.capacity - 1 DO
        entry := this.storage[i];
        IF entry # NIL THEN
            ret.Append(entry.key)
        END
    END;
    RETURN ret
END Keys;

(**
Return Vector of values.
Note: this potentially return a vector of reference to the values.
*)
PROCEDURE (VAR this- : Dictionary) Values*(): ValueVector;
VAR
    i : LENGTH;
    entry : Entry;
    ret : ValueVector;
BEGIN
    IF this.size > 0 THEN ret.Init(this.size)
    ELSE ret.Init(1) END;
    IF this.storage = NIL THEN RETURN ret END;
    FOR i := 0 TO this.capacity - 1 DO
        entry := this.storage[i];
        IF entry # NIL THEN
            ret.Append(entry.value)
        END
    END;
    RETURN ret
END Values;

(** Returns an iterator for the dictionary. *)
PROCEDURE (VAR this- : Dictionary) First* (VAR iterator: Iterator);
BEGIN
    iterator.storage := this.storage;
    iterator.index := 0;
END First;

(**
Advance iterator and set key. Return `FALSE` if end is reached.
Note: this potentially set the key to a reference.
*)
PROCEDURE (VAR this : Iterator) Next*(VAR key : Key) : BOOLEAN;
VAR entry : Entry;
BEGIN
    IF this.storage = NIL THEN RETURN FALSE END;
    WHILE this.index < LEN(this.storage^) DO
        entry := this.storage[this.index];
        INC(this.index);
        IF entry # NIL THEN
            key := entry.key;
            RETURN TRUE
        END
    END;
    RETURN FALSE
END Next;

(**
Advance iterator and set key and value. Return `FALSE` if end is reached.
Note: this potentially set the key and value to a reference.
*)
PROCEDURE (VAR this : Iterator) NextItem*(VAR key : Key; VAR value : Value) : BOOLEAN;
VAR entry : Entry;
BEGIN
    IF this.storage = NIL THEN RETURN FALSE END;
    WHILE this.index < LEN(this.storage^) DO
        entry := this.storage[this.index];
        INC(this.index);
        IF entry # NIL THEN
            key := entry.key;
            value := entry.value;
            RETURN TRUE
        END
    END;
    RETURN FALSE
END NextItem;

(** Reset iterator to start of dictionary. *)
PROCEDURE (VAR this : Iterator) Reset*();
BEGIN this.index := 0 END Reset;

END ADTDictionary.
