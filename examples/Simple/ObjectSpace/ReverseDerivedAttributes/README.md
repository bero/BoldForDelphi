# Reverse-Derived Attributes - VCL

This is a VCL example: a Delphi program with VCL forms, for Windows. For
FireMonkey (FMX) or Lazarus (LCL), see the Invoicing example's
[FMX](../../../Compound/Invoicing/FMX/README.md) and
[LCL](../../../Compound/Invoicing/LCL/README.md) clients.

A derived attribute is normally read-only: it is computed, so there is nothing
to write to. Tagging it `Bold.ReverseDerive=True` and implementing
`_<name>_ReverseDerive` makes it writable. Bold hands you the new value and you
decide what to change so that the derivation would produce it.

That decision is the whole subject. A derivation rarely has an inverse, so a
reverse derivation is a policy you choose, not a function you invert. This demo
shows two of those policies and one attribute that deliberately has none.

## Running it

Open `BE_ReverseDerivedAttribDemo.dproj` (Win32 and Win64) and run it. Its unit
search path points at Bold's source folders in this repository, so it builds as
cloned.

The database is a SQLite file, `BE_ReverseDerivedAttribDemo.db`, next to the
program, reached through FireDAC: `FDConnection1` and
`BoldDatabaseAdapterFireDAC1` on the form. No database server is needed. The
form creates the file and Bold's tables at the first start, through
`UseDemoDatabase` in `examples\Shared\DemoSQLite.pas`. **Create DB** asks and
then empties the database.

Press **Open system**, add a person, and type a full name into the first grid
column.

## Person.fullName

Derived from a stored `firstName` and the family at the other end of a link:

```pascal
if assigned(family) then
  M_FullName.AsString := firstname + ' ' + family.familyName
else
  M_fullName.AsString := firstName;

M_FirstName.DefaultSubscribe(subscriber);
M_family.DefaultSubscribe(subscriber, breReSubscribe);
if assigned(family) then
  family.M_familyName.DefaultSubscribe(subscriber);
```

`breReSubscribe` on the link is what makes moving to a different family
re-derive rather than keep watching the old one.

Writing to it splits at the first space and then has to decide what the family
half means. `_fullName_ReverseDerive` works down a ladder:

1. the person is already in a family with that name, so keep it
2. some other family has that name, so join it (`TFamily.FindByName`)
3. the person's current family has exactly one member, so rename it
4. otherwise create a new family

and afterwards, if the old family is left with one member and is not the new
one, delete it. Rung 3 is the one that shows this is policy: renaming a
one-person family is a guess that the user meant to correct a typo rather than
to move.

`BoldGrid1` shows `fullName` and `firstName` as neighbouring columns, so you
can type in one and watch the other follow.

## Font.noValues

The small case, and the clearer one:

```pascal
procedure TFont._noValues_DeriveAndSubscribe(...);
begin
  SubscribeToAttributes(Subscriber);
  m_NoValues.AsBoolean := not (blink or underline or bold);
end;

procedure TFont._noValues_ReverseDerive(DerivedObject: TObject);
begin
  if NoValues then
    ResetAll;
end;
```

Ticking **No Values** clears `blink`, `bold` and `underline`. Unticking it does
nothing, because there is no answer to "not none" that the code could pick. The
`if` is the honest way to say so.

## Font.resultString, for contrast

The same class carries `resultString`, derived as the blink/bold/underline
words concatenated, and **not** reverse-derived. It is the same kind of
expression over the same three attributes, so the only difference is the
`Bold.ReverseDerive` tag and the missing method. `BoldLabel1` renders it as

```
'< ' + resultString + ' >'
```

## Files

| File | What it holds |
| --- | --- |
| `BE_ReverseDerivedAttribDemo.dpr` / `.dproj` | creates `TForm1` and runs |
| `ReverseDeriveExampleClasses.inc` | both derivations, both reverse derivations, `FindByName` |
| `fRDExamMain.pas` / `.dfm` | the grids, check boxes and the embedded model |
| `ReverseDeriveExampleClasses*.pas/.inc` | generated `Person`, `Family`, `Font` |
