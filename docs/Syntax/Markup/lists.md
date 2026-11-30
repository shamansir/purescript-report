# Lists

- `\list{\item{a}\item{b}}`: list.
- `\list[bullet]{...}`: list with the bullet: `dash` (default), `num`, `alpha`, `alphainv`, `disc`, `asterisk`, `circle`, `none`, or any other text as a custom bullet.
- `\list[num]{header}{...}`: list with a header.
- `\item{text}`: list item, only inside the list; an item can contain another list.
- `\dl{\dt{term}{definition}...}`: definitions list.
- `\dt{term}{definition}`: definition, only inside `\dl`.

Whitespace and line breaks between the items are ignored, so lists can span several lines. If a list has anything besides the items, it is kept as an unknown command, as it is.

Lists and definitions lists can be written as environments too:

```
\begin{list}[num]{Platforms}
    \item{Switch}
    \item{PC \begin{list}[asterisk]
        \item{Steam}
        \item{GOG}
    \end{list}}
\end{list}

\begin{dl}
    \dt{HP}{Health points}
    \dt{MP}{Mana points}
\end{dl}
```

Both are rendered back on one line: `\list[num]{Platforms}{\item{Switch}\item{PC \list[asterisk]{...}}}`.
