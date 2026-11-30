# Tables

- `\table{...}`: table of rows, with the optional header first.
- `\head{cell}{cell}...`: header, every argument is a cell.
- `\row{cell}{cell}...`: row, every argument is a cell, `{}` is an empty cell.

Whitespace and line breaks between the rows are ignored. If a table has anything besides the header and the rows, it is kept as an unknown command, as it is.

```
\table{
    \head{Name}{Year}
    \row{Doom}{1993}
    \row{\i{Quake}}{1996}
}
```

As an environment:

```
\begin{table}
    \row{a}{b}
    \row{c}{}
\end{table}
```

## `org`-like tables

Inside `\begin{table}` ... `\end{table}` the table can be written as in `org-mode`:

- Every line is a row starting with `|`, the cells are separated with `|`, the closing `|` is optional.
- `\|` is the `|` inside a cell; the cells can contain any other markup.
- `|---+---|`: separator line; a single row before the first separator is the header, the other separators are skipped.
- `| <l> | <c> | <r> |`: alignment of the columns (left, center, right), the width (`<l10>`, `<10>`) is accepted and skipped; the row itself is not shown.
- Empty lines and the indentation are ignored.

When the content is not such a table (i.e. it has `\head` and `\row`), it is the usual table environment. The tables are always rendered back as `\table{\head{...}\row{...}}`.

```
\begin{table}
    | Name        | Year |
    |-------------+------|
    | <l>         | <r>  |
    | \b{Doom}    | 1993 |
    | Quake \| II |      |
\end{table}
```

The `org`-like tables are parsed by `Data.Text.Input.Org.Table` of `purescript-doc`, which takes the function to convert the content of the cells, so it can be reused for other formats.
