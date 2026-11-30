# Code

- `\code{x}`: inline code.
- `\code[language]{x}`: inline code in the given language.
- `\verb{x}`: verbatim.
- `\begin{code}[language]` ... `\end{code}`: code block, the content is taken exactly as it is.
- `\begin{verbatim}` ... `\end{verbatim}`: verbatim block, the same.

Inside the blocks nothing is special: no commands, no escapes, the braces don't have to be balanced. The line break right after the opening line and right before `\end{...}` is not part of the content. The content can't contain its own `\end{code}` / `\end{verbatim}`.

The code without formatting that spans several lines is rendered back as the block, otherwise as `\code{...}`.

```
call \code{map f xs} first

\begin{code}[purescript]
main = do
  log "{ not a group }"
\end{code}

\begin{verbatim}
C:\games\doom
\end{verbatim}
```
