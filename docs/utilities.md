# Specialist Libraries

Compile module-style imports with a library path such as `casac -L lib`.

| Module | Purpose | Runnable example |
|---|---|---|
| `argparse` | Command-line definitions and help | [examples/argparse.casa](../examples/argparse.casa) |
| `io` | Buffered stdin and direct stdout writes | [Standard input](os.md#standard-input) |
| `json` | JSON values, parsing, and serialization | See [JSON](#json) |
| `log` | Leveled messages to standard error | [examples/log.casa](../examples/log.casa) |
| `os` | Files, directories, environment, and paths | [OS reference](os.md) |
| `parser` | Cursor-based text parsers | [examples/parser.casa](../examples/parser.casa) |
| `timer` | Monotonic elapsed time | [examples/timer.casa](../examples/timer.casa) |

Reference tables abbreviate library type names and list inputs in consumption
order. Source examples use qualified names. See [reference notation](notation.md)
for signatures, fragments, and commands for running complete examples.

## Argument parsing

```casa
import "argparse"

argparse::ArgParser::new = parser
"input file" "input" parser.add_positional
"verbose output" "--verbose" "-v" "verbose" parser.add_flag
parser.parse_args = arguments
```

Use `parse_args` for a command-line program. Use `parse` to supply arguments
and handle help requests or errors in your own code.

Use `""` when an option has no short or long spelling.

| Method | Signature | Description |
|---|---|---|
| [add_flag](#argparseradd_flag) | `fn add_flag self:mut$ArgParser name:str short_flag:str long_flag:str help_text:str` | Boolean flag |
| [add_multi_option](#argparseradd_multi_option) | `fn add_multi_option self:mut$ArgParser name:str short_flag:str long_flag:str help_text:str` | Repeatable string option |
| [add_option](#argparseradd_option) | `fn add_option self:mut$ArgParser name:str short_flag:str long_flag:str help_text:str` | Option with one string value |
| [add_positional](#argparseradd_positional) | `fn add_positional self:mut$ArgParser name:str help_text:str` | Required positional value |
| [add_terminal_flag](#argparseradd_terminal_flag) | `fn add_terminal_flag self:mut$ArgParser name:str short_flag:str long_flag:str help_text:str` | Flag that permits missing positional values |
| [get](#parsedargsget) | `fn get self:$ParsedArgs name:$str -> std::Option[std::String]` | Positional or option value |
| [get_flag](#parsedargsget_flag) | `fn get_flag self:$ParsedArgs name:$str -> bool` | Flag state |
| [get_multi](#parsedargsget_multi) | `fn get_multi self:$ParsedArgs name:$str -> std::Option[std::List[std::String]]` | Repeatable values |
| [new](#argparsernew) | `fn new -> ArgParser` | Parser named from argument `0` |
| [parse](#argparserparse) | `fn parse self:$ArgParser arguments:std::Iter[std::String] -> std::Result[ParseOutcome std::String]` | Parse supplied text without printing or exiting |
| [parse_args](#argparserparse_args) | `fn parse_args self:$ArgParser -> ParsedArgs` | Parse process arguments without changing definitions |

### ArgParser::add_flag

```text
fn add_flag self:mut$ArgParser name:str short_flag:str long_flag:str help_text:str
```

`add_flag` adds a Boolean flag.

### ArgParser::add_multi_option

```text
fn add_multi_option self:mut$ArgParser name:str short_flag:str long_flag:str help_text:str
```

`add_multi_option` adds a repeatable string option.

### ArgParser::add_option

```text
fn add_option self:mut$ArgParser name:str short_flag:str long_flag:str help_text:str
```

`add_option` adds an option that accepts one string value.

### ArgParser::add_positional

```text
fn add_positional self:mut$ArgParser name:str help_text:str
```

`add_positional` adds a required positional value.

### ArgParser::add_terminal_flag

```text
fn add_terminal_flag self:mut$ArgParser name:str short_flag:str long_flag:str help_text:str
```

`add_terminal_flag` adds a flag that permits missing positional values.

### ParsedArgs::get

```text
fn get self:$ParsedArgs name:$str -> std::Option[std::String]
```

`get` returns an independent cloned positional or option value, if present.

### ParsedArgs::get_flag

```text
fn get_flag self:$ParsedArgs name:$str -> bool
```

`get_flag` returns the state of a defined flag. An unknown name terminates the
program.

### ParsedArgs::get_multi

```text
fn get_multi self:$ParsedArgs name:$str -> std::Option[std::List[std::String]]
```

`get_multi` returns an independent cloned list of repeatable values, if present.

### ArgParser::new

```text
fn new -> ArgParser
```

`new` creates a parser named from process argument `0`.

### ArgParser::parse

```text
fn parse self:$ArgParser arguments:std::Iter[std::String] -> std::Result[ParseOutcome std::String]
```

Supply one owned string per argument, omitting the program name. For example,
pass `{ str::to_str } ["-v", "main.casa"].iter.map` or use `into_iter` on a
`std::List[std::String]`. The parser consumes the iterator and stops at the
first help request or error. You can reuse the same parser for another input.

| Result | Meaning |
|---|---|
| `Ok(ParseOutcome::Parsed(arguments))` | Parsed values, with repeated options in input order |
| `Ok(ParseOutcome::Help)` | A request for `-h` or `--help` |
| `Error(message)` | A usage error message without the program name or usage line |

An option that takes a value consumes the next argument even if it looks like
a flag. A terminal flag waives required positionals but still allows the parser
to report unknown flags. See the [supplied arguments example](../examples/argparse_input.casa).

### ArgParser::parse_args

```text
fn parse_args self:$ArgParser -> ParsedArgs
```

`parse_args` reads process arguments and calls `parse`. On success it returns
the parsed arguments. It prints help to standard output and exits with status
`0` on a help request. It prints usage and the error message to standard
error and exits with status `2` on invalid input.

## JSON

The [JSON library](json.md) serializes and deserializes custom structs and enums
through explicit conversion traits. It also provides a `JsonValue` tree API.

```casa
import "std"
import "json"

"{\"name\":\"Ada\"}" &json::deserialize[json::JsonValue] exec = parsed
parsed.unwrap = value
"name" value.get_str.unwrap print
```

Strings support UTF-8 and JSON Unicode escapes. Numeric conversions support
all integer widths and finite `f32` and `f64` values. The tree also preserves
number tokens outside the built-in numeric ranges.
See the [conversion contracts and limits](json.md#conversion-contracts) and the
[runnable example](../examples/json.casa).

## Logging

```casa
import "log"

log::Logger::new = logger
log::LogLevel::Info logger.configure
"server started" logger.info
```

The program owns a `Logger` and takes a [shared borrow](ownership.md#borrow-for-a-call) for each log operation.
A selected level includes less verbose levels.

`LogLevel` provides `Error`, `Warning`, `Info`, and `Debug`.

| Method | Signature | Description |
|---|---|---|
| [configure](#loggerconfigure) | `fn configure self:mut$Logger level:LogLevel` | Change the owned level |
| [debug](#logging-methods) | `fn debug self:$Logger message:str` | Log debugging detail |
| [error](#logging-methods) | `fn error self:$Logger message:str` | Log an error |
| [info](#logging-methods) | `fn info self:$Logger message:str` | Log information |
| [info_string](#logging-methods) | `fn info_string self:$Logger message:String` | Log owned information text |
| [new](#loggernew) | `fn new -> Logger` | Create logger state at `Warning` |
| [warning](#logging-methods) | `fn warning self:$Logger message:str` | Log a warning |

### Logger::configure

```text
fn configure self:mut$Logger level:LogLevel
```

`configure` changes the logger level through an exclusive borrow.

### Logger::new

```text
fn new -> Logger
```

`new` creates logger state with level `Warning`.

### Logging methods

`debug`, `error`, `info`, `info_string`, and `warning` write a message to
standard error when the logger's level includes that message's level.

## Parser building blocks

Import `parser` for a mutable `Cursor`, `ParseError`, and parsers for integers,
identifiers, strings, characters, and escapes. See the compact
[Parser Library](parser.md) reference.

## Processes

Process arguments and `run_command` are documented with the other
[operating-system APIs](os.md#arguments-and-processes).

## Timing

```casa
import "timer"

timer::Timer::new = timer
f"elapsed: {timer}\n" print
```

| Method | Signature | Description |
|---|---|---|
| [elapsed_ms](#timerelapsed_ms) | `fn elapsed_ms self:$Timer -> i64` | Elapsed milliseconds |
| [elapsed_ns](#timerelapsed_ns) | `fn elapsed_ns self:$Timer -> i64` | Elapsed nanoseconds |
| [new](#timernew) | `fn new -> Timer` | Start a timer |
| [to_str](#timerto_str) | `fn to_str self:$Timer -> std::String` | Fractional seconds, such as `1.042s` |

### Timer::elapsed_ms

```text
fn elapsed_ms self:$Timer -> i64
```

`elapsed_ms` returns elapsed milliseconds without consuming the timer.

### Timer::elapsed_ns

```text
fn elapsed_ns self:$Timer -> i64
```

`elapsed_ns` returns elapsed nanoseconds without consuming the timer.

### Timer::new

```text
fn new -> Timer
```

`new` creates a timer using the monotonic clock. Clock reads use local scratch
storage, so elapsed-time queries do not mutate storage owned by the timer.

### Timer::to_str

```text
fn to_str self:$Timer -> std::String
```

`to_str` returns elapsed seconds as owned text, such as `1.042s`.

### Timer reuse

Create a `Timer` value and keep it for later elapsed-time queries. The timer
module has no global convenience state.
