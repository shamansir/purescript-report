# Links and images

- `\link{url}{text}`: link (alias: `\href`).
- `\footnote{id}{text}`: footnote; a numeric id is a number, any other is a name.
- `\ref{id}{text}`: link to the footnote.
- `\img{url}`, `\img{url}{caption}`: image.
- `\img[width=100,height=50]{url}{caption}`: image with the size in pixels, both are optional (`auto` by default).
- `\iimg[width=16]{url}{text}`: inline image.

Wrong image options (`\img[size=big]{a.png}`) keep the command as it is.

```
see \link{https://example.com}{\b{the} site}
Doom\ref{1}{¹} ... \footnote{1}{Released in 1993}
\img[width=320]{screens/doom.png}{The first level}
\iimg[width=16]{icons/star.png}{star} favorite
```
