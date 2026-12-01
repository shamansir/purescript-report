# `.rep` syntax

A plain-text format for a report: subjects, their groups and the items in the groups, with the decorators, tags and tabular values of each. It is written by `Report.Convert.Rep.Export` and read by `Report.Convert.Rep.Import`.

## Structure

```
SBJ. <subject name> // <subject id>
# <tag>
- <tabular label> // <tabular id>
; <MRK>. <value>
    GRP. <group title> // <path segment>
    - <tabular label> // <tabular id>
    ; <MRK>. <value>
        <item title>
        : <MRK>. <decorator value>
        # <tag>
        - <tabular label> // <tabular id>
        ; <MRK>. <value>
        GRP. <nested group title> // <path segment>
            <item title>
```

- Every line starts with a prefix that says what it is, all the prefixes are followed by a space.
- Indentation is significant: four spaces per level (any consistent size is accepted on import).
- Subject: `SBJ.` at column 0; its tags and tabulars follow at column 0.
- Groups: `GRP.` indented by their depth; the group's tabulars follow at the same indent.
- Items: indented one level deeper than their group; the item's decorators, tags and tabulars follow at the same indent as the title.
- Nested groups are written after the items of their parent, indented deeper.
- Empty lines are ignored.

## Line prefixes

- `SBJ. <name> // <id>`: the subject, the id is optional.
- `GRP. <title> // <segment>`: the group, the path segment is optional (the slug of the title by default); the full path is built from the segments of the parent groups.
- `<title>`: the item, any line without a prefix; the title can contain [markup](Markup/README.md), the lines after the first one of the multi-line title (i.e. with a code block) are `>>> <line>`.
- `: <MRK>. <value>`: the decorator of the item, the marker says the type of the value.
- `# <id> // <content>`: the tag, just `# <id>` when the content is the same; ids and contents can be nested with `::`, i.e. `# platform::switch // Switch`.
- `- <label> // <id>`: the tabular entry, the value follows on the next line.
- `; <MRK>. <value>`: the tabular value.
- `>>> <line>`: the next line of the multi-line value right above it (item titles, descriptions, texts, levels).
- `; <MRK>. +++ <count>`: the composite tabular value, followed by its parts indented deeper.

```
SBJ. Balatro+ // balatro-ios
# IOS
- Platform // platform
; TXT. IOS
    GRP. Statistics // 00-stats
        Best Hand
        : MSI. 11925 Chips
        Collection (Items)
        : GTI. 52 340
        Runner
        : DSC. Common: +5 Chips
        >>> for Straight
```

## Value markers

The decorators and the progress values share the markers, `<date>` is `<YYYY-MM-DD>` (`<DD-Mon-YYYY>` is accepted too), `<time>` is `HH:MM:SS`.

### Simple values

- `NON. .` / `UNK. .`: no value / unknown value.
- `INT. 42`, `NUM. 4.2`, `TXT. text`, `BOL. true`, `YER. 1993`, `UID. 12`.
- `CMP. TODO` / `CMP. DONE`: to complete.
- `PCI. 42`, `PCN. 42.5`: percents; `PCX. + 5`: percent with the sign (`+`, `-` or `*`).
- `GTI. <got> <total>`, `GTN.`: got of total; `GIX. <got> <doing> <total>`, `GNX.`: with the ones in progress.
- `GIM. <min> <got> <max>`, `GNM.`; `GIF. <min> <got> <doing> <max>`, `GNF.`: within the range.
- `PPI. <amount> <per>`, `PPN.`: amount per something, i.e. `PPI. 3 day`.
- `MSI. <amount> <measure>`, `MSN.`: measured, i.e. `MSI. 55 $`; `MSX. + 5 m`: measured with the sign.
- `RGI. <from> <to>`, `RGN.`: range.
- `REL. > <time>`, `REI. = 5`, `REN. < 2.5`: relation, one of `>`, `=`, `<`.
- `TIM. <time>`, `DAT. <date>`, `DTM. <date>@<time>`.
- `DRG. <date>--<date>`, `TRG. <time>--<time>`, `DTR. <date>@<time>--<date>@<time>`: ranges.
- `PRG. DOING`: task state, one of `TODO`, `DOING`, `DONE`, `WAIT`, `CANCELED`.
- `PTH. a::b::c`: path; `TAG. a::b,c`: tags; `RTG. id // content,id // content`: raw tags.
- `CLR. #ff0000`: color; `RTN. 7.5 10`: rating of max; `PRT. A`: priority (a letter or a number).
- `XXX. message`: the value which failed to load.

### Levels

The first line is the reached level, every level is on its own `>>>` line.

- `LVI. <reached>` + `>>> [<date>] <max> <name>`, `LVN.` the same with numbers.
- `LVS. <reached>` + `>>> [<date>] <gives>`.
- `LVO. <reached>` + `>>> [<date>] [<max>] <name>`.
- `LVP. <count>` + `>>> [<date>] [-- <date>] <TASK> <name>`.
- `LVE. <reached> <total>`.
- `LVC. <reached> <total> <reached at current> <max at current> [<date>]`.

```
        Pilots
        : LVI. 1
        >>> 25 Lvl. 2
        >>> <2024-05-01> 50 Lvl. 3
```

### Decorators

- `RAT. <value> <max>`: rating; `PRI. A`: priority; `TSK. DONE`: task.
- `ERN. <date>`: earned at; `DSC. text`: description, multi-line with `>>>`.
- `REF. a b c`, `JRF. a b c`: reference to a group path / joined reference.

## Tabular values

Atomic tabular values have their own markers (they partly differ from the decorator ones):

- `TXT.`, `INT.`, `UID.`, `YER.`, `NUM.`, `BOL.`, `TIM.`, `DAT.`.
- `DTT. <date>@<time>`, `DTR. <date>--<date>`, `TMR. <time>--<time>`, `DMR. <date>@<time>--<date>@<time>`.
- `RTG.`: raw tags; the decorator markers (`RAT.`, `PRI.`, `PCI.`, ...) are accepted too.

Composite values, `+++` is followed by the count of the parts:

- `TVS. +++ <n>`: list of atomic values.
- `TVN. +++ <n>`: list of `TVS` values.
- `TVT. +++ <n>`: list of tabulars, each is `TAB. +++ <n>` followed by its `- label // id` entries.
- `TVP. +++ 2`: pair of any tabular values.
- `TVX. +++ <direct> -> <parts>`: the direct `TAB` tabulars, then for every part an atomic value and a `TVT` value.
- `TVL. +++ <n>`: logbook, each entry is `LOG. [<date>] [-- <date>] <TASK> [<name>]`.

```
- Scores // scores
; TVS. +++ 3
    ; INT. 10
    ; INT. 20
    ; INT. 30
```
