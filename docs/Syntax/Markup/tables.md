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
