# Multi-Language Attributes - VCL

This is a VCL example: a Delphi program with VCL forms, for Windows. For
FireMonkey (FMX) or Lazarus (LCL), see the Invoicing example's
[FMX](../../../Compound/Invoicing/FMX/README.md) and
[LCL](../../../Compound/Invoicing/LCL/README.md) clients.

Bold can store one string per language in a single attribute. `TBAMLString`
holds a value per language; `TBAMLValueSet` is an enumerated attribute whose
captions are per-language; and which language is "current" is a setting on the
`TBoldSystem`, so changing it re-renders every bound control at once.

This demo models the languages themselves as ordinary persistent objects, which
is what makes the set of languages editable at runtime rather than compiled in.

## Running it

Open `BE_MultiLang.dproj` (Win32 and Win64) and run it. Its unit search path
points at Bold's source folders in this repository, so it builds as cloned.

The database is a SQLite file, `BE_MultiLang.db`, next to the program,
reached through FireDAC: `FDConnection1` and `BoldDatabaseAdapterFireDAC1` on
the form. No database server is needed. The form creates the file and Bold's
tables at the first start, through `UseDemoDatabase` in
`examples\Shared\DemoSQLite.pas`. **Create DB** asks and then empties the
database.

Press **Open system**. Opening the system seeds English, Swedish and
`Norweigan` (sic), three person categories, two house kinds and a few people and
buildings, with Swedish translations written through
`M_Description.AsStringByLanguage['Swedish']`. Then switch the primary and
secondary language from the **Language** tab and watch the other two tabs change.

The three `MLTestAttributesD4/D5/D6.dpk` files are Delphi 4, 5 and 6 design-time
packages requiring `Bold30D4`, `Bold31D5` and `Bold31D6`, none of which exists
here. They are historical and are not needed to run the demo.

## How a multi-language string is stored

All texts of one attribute are one value in one column: the unit separator
(character 31), the name of a language, the unit separator, the text, for each
language, as UTF-8. So the database cannot search or sort by one language, the
name of a language is repeated in every value (renaming a language makes the
values with the old name unreadable), and the size of the column limits all
languages together.

For a new application a modelled translation is the better design: a class
for the translated text with an association to the language class, as any
other part of the model, and a derived attribute for the text in the current
language. `TBAMLString` is kept working for the applications that have it.

## Telling Bold how languages are modelled

`MainForm`'s initialization section is the configuration:

```pascal
BoldMLLanguageClassName := 'LanguageClass';
BoldMLLanguageNameAttributeName := 'LanguageName';
BoldMLLanguageNumberAttributeName := 'LanguageNumber';
```

`BoldMLAttributes` then builds its language list from that class, so the
language with `LanguageNumber = 0` is the default. The two buttons call
`BoldSetPrimaryLanguageByName` and `BoldSetSecondaryLanguageByName`, and
`brhPrimaryLanguage` / `brhSecondaryLanguage` are `TBoldReferenceHandle`s
pointing at the result, rendered by `BoldLabel1` and `BoldLabel2` with the
expression `'Primary Language: '+self.asstring`. `BoldTypeNameHandle1` maps the
model's attribute type names onto Delphi classes: `MLString` to `TBAMLString`,
`Language` to `TBALanguage`, and `HouseKind` / `PersonCategory` to the two
classes in `MLTestVSAttributes.pas`.

## Value sets whose values are rows

`MLTestVSAttributes.pas` is short and is the mechanism worth reading:

```pascal
_HouseKinds := TBAMLValueSetValueList.Create(
  TBoldSystem.DefaultSystem, 'HouseKindClass', 'IntValue',
  ['Description', 'ShortDescription']);
```

The legal values of the `HouseKind` attribute are the instances of the
persistent class `HouseKindClass`, keyed by its `IntValue`, with `Description`
and `ShortDescription` supplying the `brDefault` and `brShort` representations -
each of which is itself a `TBAMLString`. So a value set is editable data, in
every language, from the **Value Sets** tab.

The combo boxes on the first tab ask the *attribute type* for its values:

| Control | BoldListHandle expression | BoldProperties.Expression |
| --- | --- | --- |
| `bcbPersonCategory` | `PersonCategory.allInstances` | `personCategoryAttr` |
| `bcbMotherTounge` | `Language.allinstances` | `mothertounge` |
| `bcbHouseType` | `HouseKind.allInstances` | `houseTypeAttr` |

`allInstances` applied to a value-set attribute type returns its possible values
rather than objects. All three use `bdcsSetValue` with a matching
`BoldSetValueExpression`.

## Pinning one column to one language

`EnglishRenderer` is a `TBoldAsMLStringRenderer` with a single property set:

```
Language = 'English'
```

Three grid columns use it - `personCategoryAttr` in `grdPersons`, and
`description` in both `grdHouseKind` and `grdPersonCategory` - so those columns
stay English while everything beside them follows the current primary language.
That is the whole reason the renderer exists.

`grdBuildings` shows the other axis. Two of its columns share the expression
`houseTypeAttr`; the second adds `BoldProperties.Representation = 2`, which is
`brShort`, so it renders `ShortDescription` in the current language.

## A note on ordering

The three list handles over `LanguageClass`, `HouseKindClass` and
`PersonCategoryClass` pair an ordered expression with a plain one, for example
`'HouseKindClass.allInstances->orderby(intvalue)'` as `Expression` and
`'HouseKindClass.allInstances'` as `MutableListExpression`. An `orderBy` result
is a derived list and cannot be inserted into; `MutableListExpression` names the
list the navigator should add to instead, which is what keeps the insert button
working on a sorted grid.
