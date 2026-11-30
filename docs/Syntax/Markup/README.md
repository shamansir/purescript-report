# Markup

The rich text markup for the titles in [`.rep`](../rep.md), inspired by LaTeX. It is parsed to `Tag` of [`purescript-doc`](https://github.com/shamansir/purescript-doc) (`Report.Markup.parse`) and rendered back (`Report.Markup.render`), so it converts to Org, Markdown, HTML, LaTeX and the terminal through `purescript-doc`.

## Rules

- Only `\`, `{` and `}` are special: plain text (`Batman & Robin #1: 50% off`) is valid markup as it is.
- A command is `\name[option]{argument}...`: the option is optional, at least one `{argument}` is required, `\name` without braces is just text.
- Names are letters, digits and `-`, starting with a letter: `\h2`, `\task-id`.
- `\\`, `\{`, `\}`: escapes; `\n`: line break (as is the newline in the source).
- `{...}` without a command just groups text.
- A backslash not followed by a command or an escape, and an extra `}`, are just text.
- An unclosed `{` is an error.

## Environments

Any command can be written as an environment: `\begin{name}[option]{argument}...` followed by the content up to `\end{name}` is the same as `\name[option]{argument}...{content}`. The line break right after `\begin` and right before `\end` is not part of the content.

```
\begin{list}[num]
    \item{first}
    \item{second}
\end{list}
```

`\begin{code}` and `\begin{verbatim}` are special: their content is taken exactly as it is, see [code](code.md).

## Unknown commands

Unknown commands, and known ones with unexpected arguments, are kept as `Custom` tags and are rendered back exactly as written: `\foo[opt]{a}{b}` is `Custom "foo" [ "option" /\ "opt", "arg1" /\ "a" ] (Plain "b")`. Other projects can give them meaning, see [extensions](extensions.md).

## Tags

- [Simple formatting](simple.md): bold, italic, colors, headers, quotes.
- [Links and images](urls-images.md): links, footnotes, references, images.
- [Lists](lists.md): lists and definition lists.
- [Tables](tables.md).
- [Code](code.md): inline code and raw blocks.
- [Layout](layout.md): paragraphs, alignment, breaks, ids and classes.
- [Timestamps](timestamps.md): dates, times and scheduling.
- [Extensions](extensions.md): your own commands.

## Plain text

`Report.Markup.toPlainText` strips the formatting (for search, sorting and slugs), and `fromPlainText` escapes text so that it is read back exactly.

```
\b{Zelda: \i{Tears}} of the \link{https://x.y}{Kingdom}   →   Zelda: Tears of the Kingdom
```
