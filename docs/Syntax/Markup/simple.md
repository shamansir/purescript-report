# Simple formatting

- `\b{text}`: bold (alias: `\textbf`).
- `\i{text}`: italic / emphasis (`\textit`, `\emph`).
- `\u{text}`: underline (`\underline`).
- `\s{text}`: strikethrough (`\sout`).
- `\mono{text}`: monospaced (`\texttt`).
- `\hl{text}`: highlighted.
- `\sub{text}`, `\sup{text}`: subscript, superscript (`\textsubscript`, `\textsuperscript`).
- `\blink{text}`, `\inverse{text}`, `\invisible{text}`: terminal-like effects.
- `\fixed{text}`: fixed width.
- `\comment{text}`: comment, not shown.
- `\fg{color}{text}`, `\bg{color}{text}`: text / background color (`\textcolor`, `\colorbox`); the color is a hex string or a CSS name, an unknown color keeps the command as it is.
- `\h1{text}` ... `\h6{text}`, `\h2[anchor]{text}`: headers, with the optional anchor.
- `\quote{text}`, `\quote[author]{text}`: quote.
- `\define{term}{definition}`: inline definition.

The aliases are rendered back with the short names, the colors which have a CSS name are rendered with it.

```
\b{Zelda: \i{Tears} of the Kingdom}
H\sub{2}O, x\sup{2}
\fg{red}{alert} \bg{#ffcc00}{marked}
\h2[intro]{Introduction}
\quote[Someone]{Something wise}
```
