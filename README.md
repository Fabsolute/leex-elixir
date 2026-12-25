# Leex

An Elixir port of Erlang's [`leex`](https://www.erlang.org/doc/apps/parsetools/leex.html)
lexical analyzer generator. Tokens are described with Elixir macros and the
scanner is generated into your module at compile time. There is no separate
build step and no generated source file to check in.

## Features

- Token rules in Elixir: a regular expression on the left, plain Elixir code on
  the right.
- Named definitions that can be reused in rules and in later definitions.
- Scans whole strings, or input that arrives in chunks.
- Works on UTF-8 binaries and matches by codepoint.
- Invalid regular expressions are reported at compile time.

## Installation

Add `leex` to your list of dependencies in `mix.exs`:

```elixir
def deps do
  [
    {:leex, "~> 0.1.2"}
  ]
end
```

Requires Elixir `~> 1.14`.

## Quick start

```elixir
defmodule Example do
  use Leex

  "INT" <~ "[0-9]+"
  "ATOM" <~ ":[a-z_]+"
  "WHITESPACE" <~ "[\s\t\n\r]"

  "{INT}" ~> {:token, {:int, token_line, String.to_integer(token_val)}}
  "{ATOM}" ~> {:token, {:atom, token_line, to_atom(token_val)}}
  "\\[" ~> {:token, {:"[", token_line}}
  "\\]" ~> {:token, {:"]", token_line}}
  "," ~> {:token, {:",", token_line}}
  "{WHITESPACE}+" ~> :skip_token

  def to_atom(<<?:, string::binary>>), do: String.to_atom(string)
end

Example.string("[1, :a]")
#=> {:ok, [{:"[", 1}, {:int, 1, 1}, {:",", 1}, {:atom, 1, :a}, {:"]", 1}], 1}
```

## Definitions: `<~`

A definition gives a regular expression a name. Use it as `{NAME}` in rules and
in definitions written after it:

```elixir
"DIGIT" <~ "[0-9]"
"INT" <~ "{DIGIT}+"
```

Definitions are substituted as text, without implicit parentheses. With
`"AB" <~ "a|b"`, the expression `{AB}c` means `a|bc`. Write `"AB" <~ "(a|b)"`
when you want grouping.

## Rules: `~>`

A rule runs the code on the right when the regular expression on the left
matches:

```elixir
"0x[0-9a-f]+" ~> {:token, {:hex, token_line, token_val}}
```

The longest match wins. If several rules match the same text, the first one wins.

These variables are available in the code:

| Variable | Value |
|---|---|
| `token_val` | The matched text |
| `token_len` | The number of matched characters |
| `token_line` | The line where the match started |

The code can call functions of the module and must return one of:

| Return value | Effect |
|---|---|
| `{:token, token}` | Adds `token` to the result |
| `{:end_token, token}` | Like `:token`, but `tokens/2,3` stops after it |
| `:skip_token` | Ignores the match |
| `{:error, message}` | Fails with `{:user, message}` |

`{:token, token, push_back}`, `{:end_token, token, push_back}` and
`{:skip_token, push_back}` also put the string `push_back` in front of the
remaining input, so that it is scanned next.

## Regular expressions

| Syntax | Meaning |
|---|---|
| `c` | The character `c`, if it is not special |
| `\c` | An escape, or the literal character `c` |
| `.` | Any character except a newline |
| `[abc]`, `[a-z]` | A character class |
| `[^abc]` | Any character that is not in the class |
| `r*`, `r+`, `r?` | Zero or more, one or more, zero or one |
| `r1r2` | `r1` followed by `r2` |
| `r1\|r2` | `r1` or `r2` |
| `(r)` | Grouping |
| `{NAME}` | A definition |

The escapes are `\n \r \t \v \b \f \e \s`, octal (`\101`), `\xHH` and `\x{H...}`.

Two things to watch out for:

- Expressions are written in Elixir strings, so a backslash has to be doubled:
  `"\\["` matches `[`.
- `\d` is the DEL character, as in `:leex`. Use `[0-9]` for digits.

The anchors `^` and `$` are not supported. Escape them to match them literally.

## API

The generated module defines:

| Function | Description |
|---|---|
| `string(string, line \\ 1)` | Scans a whole string |
| `token(continuation, chunk, line \\ 1)` | Scans the next token from a chunk of input |
| `tokens(continuation, chunk, line \\ 1)` | Scans tokens up to an `:end_token` or the end of the input |
| `format_error(description)` | Turns an error description into a message |

### Scanning a string

`string/1,2` returns `{:ok, tokens, end_line}` or
`{:error, {line, module, description}, line}`:

```elixir
Example.string("1 ?")
#=> {:error, {1, Example, {:illegal, "?"}}, 1}

Example.format_error({:illegal, "?"})
#=> "illegal characters \"?\""
```

### Scanning in chunks

`token/2,3` and `tokens/2,3` start with `[]` as the continuation. They return
`{:more, continuation}` when they need more input. Pass `:eof` as the last chunk:

```elixir
{:more, cont} = Example.tokens([], "[1, 2")
{:more, cont} = Example.tokens(cont, "3]")
Example.tokens(cont, :eof)
#=> {:done, {:ok, [{:"[", 1}, {:int, 1, 1}, {:",", 1}, {:int, 1, 23}, {:"]", 1}], 1}, :eof}
```

A finished scan is `{:done, result, rest}`, where `result` is one of:

| Result | Meaning |
|---|---|
| `{:ok, token, line}` | A token, or a list of tokens for `tokens/2,3` |
| `{:eof, line}` | The input ended without a token |
| `{:error, {line, module, description}, line}` | An error |

## Using it with Yecc

The tokens can be passed to a parser generated by
[`yecc`](https://hex.pm/packages/yecc). Return `{category, line, value}` or
`{category, line}` tuples whose category is a terminal of the grammar:

```elixir
defmodule Calc.Lexer do
  use Leex

  "[0-9]+" ~> {:token, {:int, token_line, String.to_integer(token_val)}}
  "\\+" ~> {:token, {:plus, token_line}}
  "\\*" ~> {:token, {:times, token_line}}
  "[\s\t\n]+" ~> :skip_token
end

defmodule Calc.Parser do
  use Yecc

  nonterminals e
  terminals plus times int
  root e

  left plus 10
  left times 20

  e ~> e plus e do @1 + @3 end
  e ~> e times e do @1 * @3 end
  e ~> int do elem(@1, 2) end
end

{:ok, tokens, _line} = Calc.Lexer.string("1 + 2 * 3")
Calc.Parser.parse(tokens)
#=> {:ok, 7}
```

## Compile-time errors

An invalid regular expression stops the compilation with a `CompileError` that
names the rule:

```
leex: invalid rule "(a": unterminated (
```

## Differences from Erlang leex

- Rules are written with Elixir macros and rule code is Elixir code.
- The scanner is part of the compiled module, not a separate `.erl` file.
- The input is a UTF-8 binary, not a list of characters. `token_val` and
  `push_back` are binaries too.

## How it works

At compile time (`@before_compile`) the definitions are substituted into the
rules and each regular expression is parsed. The rules are combined into one
nondeterministic automaton, which is converted to a deterministic one. It is
emitted as private functions in your module.

## Development

```bash
mix deps.get
mix test
mix format --check-formatted
mix docs
```

## License

Apache-2.0, see the `LICENSE` file.
