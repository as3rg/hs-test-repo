1. A digit sequence with no exponent and no float suffix is always interpreted as integer, not float
2. Raw strings are not supported, because they are context-sensitive
3. Identifiers are ASCII-only, because Haskell has no `XID_Start`/`XID_Continue` predicates
4. Structs and enum variants are syntactically inseparable in RON, so both of them are parsed as RonStruct
5. The 128-bit integers are not supported.
