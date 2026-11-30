# Extensions

Commands the markup doesn't know are kept as `Custom` tags, so a project can add its own commands without changing the parser: write an instance of `Report.Markup.MarkupCommand` for a type.

```purescript
-- | `\task-id{42}` or `\task-id[done]{42}`
newtype TaskId = TaskId { id :: String, done :: Boolean }

instance MarkupCommand TaskId where
    fromCommand { name : "task-id", option, args } =
        case option, NEA.toArray args of
            Nothing, [ id ] -> Just $ TaskId { id : plainText id, done : false }
            Just "done", [ id ] -> Just $ TaskId { id : plainText id, done : true }
            _, _ -> Nothing
    fromCommand _ = Nothing
    toCommand (TaskId { id, done }) =
        { name : "task-id", option : if done then Just "done" else Nothing, args : NEA.singleton $ Plain id }
```

- `Command`: `{ name, option :: Maybe String, args :: NonEmptyArray Tag }`, the command as it is written.
- `fromCommand`: the value, or `Nothing` when the command is not this one or has unexpected arguments.
- `toCommand`: the command to write.
- `commandToTag :: a -> Tag`: the `Custom` tag of the value, rendered as the command.
- `commandFromTag :: Tag -> Maybe a`: the value of the tag, if it is the command.
- `collectCommands :: Tag -> Array a`: all the values in the tag, nested ones included.
- `expandCommands :: (a -> Tag) -> Tag -> Tag`: replace the commands with tags, i.e. before rendering to HTML.

```purescript
tasks = collectCommands (parse' $ RepMarkup "see \\task-id{42}") :: Array TaskId

html = expandCommands (\(TaskId { id }) -> link ("https://tasks/" <> id) $ plain $ "#" <> id) tag
```

- Names can contain `-` and digits.
- The built-in names can't be redefined.
- Commands inside the arguments of other unknown commands (except the last argument) are not collected or expanded.
- Until they are expanded, these commands are written as they are in the plain text: `\task-id{42}`.
