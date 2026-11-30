# Layout

- `\n`: line break.
- `\para{first}{second}...`: paragraphs.
- `\nest{a}{b}...`, `\nest[2]{a}{b}...`: nested (indented) by the level, `1` by default.
- `\left{text}`, `\center{text}`, `\right{text}`: alignment.
- `\split{left}{right}`: two parts, split.
- `\wrap{start}{end}{text}`: text wrapped in the start and the end.
- `\join{separator}{a}{b}...`: parts joined with the separator, at least two arguments.
- `\id{id}{text}`, `\id[block]{id}{text}`: text with the id, inline by default.
- `\class{class}{text}`, `\class[block]{class}{text}`: text with the class.
- `\hr{}`: horizontal rule.
- `\newpage{}`: new page.
- `\pagebreak{}`, `\pagebreak[priority]{}`: page break.

The commands which have no content still need the braces.

```
first line\nsecond line
\join{, }{Doom}{Quake}{Heretic}
\wrap{[}{]}{beta}
\class[block]{spoiler}{The ending}
\para{First paragraph}{Second paragraph}
\hr{}
```
