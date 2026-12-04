# Diagnostics

Every diagnostic the server publishes says what is wrong, where, and which kind
of problem it is. This page explains the parts of a diagnostic and then each
kind, by the code your editor shows beside the message.

## What a diagnostic carries

- **Message.** For anything the compiler reports, the compiler's own sentence,
  unchanged.
- **Code.** A stable name for the kind of problem, such as `unknown-variable`.
  It never changes once released, so you can filter on it. Your editor links
  it to the section of this page that has the same name.
- **Source.** `jasmin`, `jasmin-ct` or `jasmin-lsp`, explained below.
- **Tags.** `unused-variable` is drawn faded, as unnecessary code. Anything
  deprecated is drawn struck through.
- **Related places.** A duplicate declaration points at the first one, with
  the message "first declared here", in the same file or in another. The
  editor shows them under the message and lets you jump to them.

## Source

The source is `jasmin` when `jasminc` itself would report the same thing for
the same text, `jasmin-ct` when `jasmin-ct` would, and `jasmin-lsp` when only
the server reports it. That is decided by the code, with two exceptions: files
that do not parse, and errors on the way to the constant-time checkers.

`jasminc` reads the whole file before it types anything, so a file with a
syntax error draws one report from it: the syntax error. The server goes on
past the error, over the items it could still read, and shows what it finds
there. None of that is something `jasminc` would say for the text as it
stands, so while a file does not parse:

- the first syntax error stays `jasmin`;
- the markers for the items the parser dropped (`unparsed-item`) are
  `jasmin-lsp`;
- every type error and every warning found past the error is `jasmin-lsp`,
  even though its message is the compiler's, and so is any error in a file the
  document requires;
- the warnings the parser prints while it reads, and the warning about the
  `JASMINPATH` environment variable, stay `jasmin` when they come before the
  first syntax error, because `jasminc` prints them before it stops.

Fix the syntax error and the same diagnostics become `jasmin` again. A file
that parses has no such state: the server's typing is the compiler's own, item
by item, and what it reports is the compiler's.

Everything the constant-time checks report is `jasmin-ct`, because it is what
`jasmin-ct` reports for the program. That includes an error before the checker
runs, such as a compiler pass that fails when `doit` is set: it keeps the code
it has everywhere else and takes the source `jasmin-ct`.

The problems of the project file, the size limit, a constant-time check that
stopped and the server's own failures are always `jasmin-lsp`.

## Writing messages

The compiler's sentences are shown as the compiler writes them. The messages
the server writes itself follow these rules, which keep them short and alike:

- Start with a lowercase letter, unless the first word is a name.
- End without a full stop.
- Put names (variables, functions, files, keys, values) in backticks, like
  `this_name`, never in single quotes.
- Say what is wrong first and where second: "the entry file `src/main.jazz`
  does not exist", not "in the project: missing file".
- Put a fix in a separate sentence after the problem, starting with a capital
  letter and ending without a full stop: "unknown field `foo`. The fields are
  `jasmin`, `entry` and `dependencies`".

Use British English, with no em dashes.

## Codes

The codes are grouped by where they come from. Each section says what the code means, shows a short program that makes it
appear and says how to fix it. A program is complete on its own unless a
second file is named. Where there is no short program, the section says so.

## Syntax

### syntax-error

The compiler could not read the file. This is the first syntax error it
meets, which is the only one `jasminc` reports; the position is where the
parser stopped, and the real mistake is often just before it.

```jasmin
fn broken( -> { return }
```

Fix the text at and before the position. Close the bracket, add the missing
word, or remove the stray one.

### unparsed-item

The server could not read this item, so it is not in the tree it uses for
navigation, completion and rename. The compiler reports the first syntax error
and stops; the server marks each item it had to leave out, so a broken item is
visible in the editor. It points at the whole item.

```jasmin
fn broken( -> { return }
```

Fix the syntax error the file reports first. The marker goes away when the
item parses.

### annotation-error

An annotation the compiler cannot read, such as an attribute with a value of
the wrong shape.

```jasmin
#[returnaddress=foo]
export fn f() {
}
```

Give the attribute one of the values the message lists.

## Typing, from the compiler

These are the compiler's own errors. The message is the compiler's sentence.

### unknown-variable

A name that is not a variable, parameter or global in scope at this point.
Variables must be declared before they are used, in the function or at the
top of the file.

```jasmin
export fn f() -> reg u64 {
  reg u64 x;
  x = y;
  return x;
}
```

Declare the variable, or correct the spelling.

### unknown-function

A call to a function that is not declared before the call. A function in
another file is known after the `require` that reads it.

```jasmin
export fn f() -> reg u64 {
  reg u64 x;
  x = g();
  return x;
}
```

Declare the function earlier in the file, or `require` the file that does.

### not-an-array

An expression used as an array, with an index, that has another type.

```jasmin
export fn f() -> reg u64 {
  reg u64 x y;
  x = 1;
  y = x[0];
  return y;
}
```

Index an array, or drop the index.

### type-mismatch

An expression has a type other than the one its place needs, and the compiler
cannot convert it. Most mismatches between machine words are reported as
`invalid-cast` instead, which has the sentence "can not implicitly cast". No
short program that makes the compiler say this is known.

Change the expression, or convert it with an explicit cast such as `(64u)x`.

### no-operator

An operator applied to operands it does not accept.

```jasmin
export fn f() -> reg u64 {
  reg u64 x;
  reg bool b;
  b = true;
  x = 1;
  x = x + b;
  return x;
}
```

Convert the operands to types the operator takes, or use another operator.

### invalid-operator

An operator that cannot be used where it is written, such as a signed
operation on operands that are not words of the same size. No short program
that makes the compiler say this is known.

Use the operator on the operands it takes.

### missing-return

A function whose signature promises values but whose body has no `return`.

```jasmin
fn g() -> reg u64 {
  reg u64 x;
  x = 1;
}
```

End the body with a `return` of the declared values, or remove the result
from the signature.

### wrong-return-count

A `return` with more or fewer values than the signature declares.

```jasmin
fn g() -> reg u64 {
  reg u64 x;
  x = 1;
  return x, x;
}
```

Return exactly the values the signature lists.

### return-storage-mismatch

A returned variable whose storage differs from the one the signature declares
for that result, such as a `reg` variable where the signature says `stack`.

```jasmin
fn g() -> stack u64 {
  reg u64 x;
  x = 1;
  return x;
}
```

Change the signature or the variable so the two agree.

### wrong-argument-count

A call with more or fewer arguments than the function takes.

```jasmin
fn g(reg u64 a) -> reg u64 {
  return a;
}

export fn f() -> reg u64 {
  reg u64 x;
  x = g();
  return x;
}
```

Pass one argument for each parameter.

### wrong-lvalue-count

An assignment from a call with more or fewer targets than the function returns.

```jasmin
fn g(reg u64 a) -> reg u64 {
  return a;
}

export fn f() -> reg u64 {
  reg u64 x y;
  x = 1;
  x, y = g(x);
  return x;
}
```

Assign to one target for each returned value.

### duplicate-function

A function declared twice with the same name. The diagnostic is on the second
declaration and the related place "first declared here" is on the first, in
this file or in another.

```jasmin
fn g() { }
fn g() { }
```

Rename one of them, or remove the repeat.

### duplicate-alias

A type alias declared twice. The related place is the first declaration.

```jasmin
type a = u64;
type a = u32;
```

Rename one of them, or remove the repeat.

### unknown-type

A type name that no `type` declares.

```jasmin
export fn f() {
  reg foo x;
}
```

Declare the type with `type foo = u64;`, or use a type that exists.

### invalid-array-element

An array whose element type is an alias that is not a machine word. The related
place, when there is one, is the alias.

```jasmin
type t = bool;

export fn f() {
  stack t[2] a;
}
```

Use a word type such as `u64` as the element type.

### invalid-cast

A value of one type used where another is needed, and the compiler does not
convert between them by itself.

```jasmin
export fn f() -> reg u64 {
  reg u64 x;
  reg bool b;
  b = true;
  x = (64u)b;
  return x;
}
```

Convert the value in a way that is defined, for example with a comparison or
an intrinsic, or change the type of the target.

### invalid-global-type

A global that is not a word.

```jasmin
bool h = true;

export fn f() { }
```

Declare the global with a word type such as `u64`, or use a `param` for a
constant.

### global-array-not-word

A global declared as one word and defined by an array of values.

```jasmin
u64 g = {1, 2};

export fn f() { }
```

Declare the global as an array, as in `u64[2] g = {1, 2};`.

### global-word-not-array

A global declared as an array and defined by one word.

```jasmin
u64[2] g = 1;

export fn f() { }
```

Define the global with one value for each element, as in
`u64[2] g = {1, 2};`.

### assign-operator-without-lvalue

An operator-assignment such as `+=` whose left side is not a target.

```jasmin
export fn f() -> reg u64 {
  reg u64 x;
  x = 1;
  _ += x;
  return x;
}
```

Put a variable or an array element on the left of the operator.

### call-not-allowed

A call to a function in a place that only takes plain expressions, such as the
condition of a `while` loop.

```jasmin
fn g() -> reg u64 {
  reg u64 x;
  x = 1;
  return x;
}

export fn f() -> reg u64 {
  reg u64 x;
  x = 1;
  while (x < g()) {
    x += 1;
  }
  return x;
}
```

Call the function before the loop or inside it, keep the result in a variable
and test the variable.

### intrinsic-not-allowed

An intrinsic call, written with `#`, in a place that only takes plain
expressions.

```jasmin
export fn f() -> reg u64 {
  reg u64 x;
  x = 1;
  x = x + #ADD(x);
  return x;
}
```

Make the call a statement of its own and use its result.

### unknown-intrinsic

An intrinsic the file's architecture does not have. Check the spelling, and
the folder or file name the architecture comes from.

```jasmin
export fn f() -> reg u64 {
  reg u64 x;
  x = #NOT_AN_OP(x);
  return x;
}
```

Use the name of an intrinsic of the architecture. Completion after `#` lists
them.

### wrong-intrinsic-suffix

An intrinsic written with a size it does not accept. The message lists the
sizes it does.

```jasmin
export fn f() -> reg u64 {
  reg u64 x;
  x = 1;
  x = #ADD_128(x, x);
  return x;
}
```

Use one of the sizes the message lists.

### pointer-needs-array

A `ptr` qualifier on something that is not an array.

```jasmin
export fn f(reg ptr u64 p) {
}
```

Use `ptr` on an array, as in `reg ptr u64[4] p`, or remove it.

### signed-pack

A vector literal written with a signed element type.

```jasmin
export fn f() -> reg u128 {
  reg u128 x;
  x = (4s32)[1, 2, 3, 4];
  return x;
}
```

Write the elements as unsigned, as in `(4u32)`.

### invalid-pack-word-size

A vector literal whose total width is not one the compiler supports. No short
program that makes the compiler say this is known, because the parser refuses
most such widths first.

Use a width of 8, 16, 32, 64, 128 or 256 bits.

### invalid-pack-element-size

A vector literal whose element width is not one the compiler supports. No short
program that makes the compiler say this is known, because the parser refuses
most such widths first.

Use an element width the compiler supports, such as 8, 16, 32 or 64 bits.

### wrong-pack-length

A vector literal with a different number of elements than its width allows.

```jasmin
export fn f() -> reg u64 {
  reg u64 x;
  x = (2u32)[1, 2, 3];
  return x;
}
```

Give as many elements as the literal's type says.

### unsupported-zero-extension

An intrinsic asked to zero-extend to a size it cannot reach. No short program
that makes the compiler say this is known.

Use a size the message does not refuse, or another intrinsic.

### unknown-include-name

A `from` name that no include path binds.

```jasmin
from Nowhere require "x.jinc"
```

Bind the name with `include = Nowhere = path` in the project file, or with
`-I Nowhere=path` on the command line.

### parameter-expansion-error

The compiler could not replace a `param` by its value. No short program that
makes the compiler say this is known.

Check the value of the parameter the message names.

### type-error

Any other error the compiler finds while checking types. Its sentence says
what the compiler found.

```jasmin
fn g() -> reg u64 {
  reg u64 x;
  x = 1;
  return x;
}

export fn f() -> reg u64 {
  stack u64[2] a;
  reg u64 x;
  a[0] = g();
  x = a[0];
  return x;
}
```

Read the message: it names the construct and what it needs.

### compile-error

Any other error the compiler finds after checking types and before it writes
code. No short program that makes the compiler say this is known.

Read the message: it names the construct and what it needs.

### unexpected-annotation

An annotation that is well formed but not allowed where it is written.

```jasmin
#[returnaddress=stack]
export fn f() {
}
```

Remove the annotation, or put it where it applies. `returnaddress` applies to
subroutines, not to `export` functions.

## Typing, reported only by the server

These come from how the server follows `require`, and `jasminc` does not say
them.

### required-file-unreadable

A file named by a `require` that the server could not read.

```jasmin
require "missing.jinc"
```

Check the path. It is read from the directory of the file that requires it, or
from the include path named by `from`.

### required-file-has-errors

A file the document requires has errors that the server cannot show in that
file, because the file was read inside a namespace. The diagnostic is on the
`require`.

```jasmin lib.jinc
fn library(reg u32 a -> reg u32 {
  return a;
}
```

```jasmin
namespace N {
  require "lib.jinc"
}
```

Open the required file and fix its errors.

### require-loop

A file that requires itself inside a namespace it opens, so its namespaces
would nest without end. The compiler never finishes on such a program.

```jasmin lib.jinc
namespace M {
  require "lib.jinc"
}
```

```jasmin
namespace N {
  require "lib.jinc"
}
```

Remove the `require` from the file that needs itself.

## Warnings

### unused-variable

A local variable that is never read. The editor draws it faded.

```jasmin
export fn f() -> reg u64 {
  reg u64 x y;
  x = 1;
  return x;
}
```

Remove the variable, or use it.

### duplicate-variable

A variable declared again in the scope that already has it. The related place
is the first declaration.

```jasmin
export fn f() -> reg u64 {
  reg u64 x;
  reg u64 x;
  x = 1;
  return x;
}
```

Remove the repeat, or give it another name.

### deprecated-syntax

Syntax the compiler still reads but means to remove. The editor draws it
struck through, and the message says what to write instead.

```jasmin
export fn f() -> reg u64 {
  reg u64 x;
  x = (int)3;
  return x;
}
```

Write what the message suggests.

### deprecated-intrinsic

An intrinsic that has a new name. The message gives the new one. The compiler
release the server is built against has no renamed intrinsic yet, so no
program makes it appear today.

Use the name the message gives.

### deprecated-feature

Any other deprecated feature. The message says what to use instead. No short
program that makes the compiler say this is known.

Use what the message suggests.

### inlined-export-call

A call to an `export` function from another function, which the compiler
inlines.

```jasmin
export fn f() -> reg u64 {
  reg u64 x;
  x = 1;
  return x;
}

export fn h() -> reg u64 {
  reg u64 x;
  x = f();
  return x;
}
```

Call an `inline` or plain function instead, or accept that the call is
inlined.

### simplified-vector-suffix

A vector suffix the compiler rewrote to an equal, simpler one. No short
program that makes the compiler say this is known.

Write the simpler suffix the message names.

### introduced-array-copy

An assignment between arrays that the compiler turns into a copy. No short
program that makes the compiler say this is known.

Write the copy explicitly if you want to see it in the source.

### ignored-annotation

An annotation that the compiler reads and then ignores, because it is
ill-formed, names nothing, or depends on another one that is missing.

```jasmin
#[stackzerosize=u32]
export fn f() {
}
```

Fix the annotation, or remove it. Here `stackzerosize` does nothing without
`stackzero`.

### redundant-pointer-return

A function that returns a `const` pointer parameter, which the caller already
has.

```jasmin
fn g(reg const ptr u64[2] a) -> reg const ptr u64[2] {
  return a;
}

export fn f() { }
```

Remove the result from the signature.

### ill-formed-jasminpath

The `JASMINPATH` environment variable has an entry that is not `NAME=PATH`.
The server ignores the entry, as the compiler does. It is a fact about the
environment the server was started in, so no program makes it appear.

Write each entry as `NAME=PATH` and separate entries with `:`.

### compiler-warning

Any other warning the compiler prints. The message is the compiler's.

## Constant time

These come from the checkers of `jasmin-ct`, which the server runs on a
program once it types, when an export function carries a `ct` or `sct`
annotation. The [user guide](user-guide.md#features) says when. Each checker
stops at its first error, as `jasmin-ct` does, so a program shows at most one
of each, in the file the error lies in.

### not-constant-time

The constant-time checker found a secret where only a public value may go: a
branch or loop condition, an address, an array index, or an operand of an
instruction whose timing may depend on it. The message is the checker's
sentence, without its `constant type checker:` prefix.

```jasmin
#[ct = "secret -> public"]
export fn f(reg u64 x) -> reg u64 {
  reg u64 y;
  y = 0;
  if (x == 0) {
    y = 1;
  }
  return y;
}
```

Here the condition reads `x`, which the signature makes secret, and the
message is "x has type secret it needs to be public".

Compute the result without that use of the secret, for example with a mask
instead of a branch. If the value is not secret, say so in the signature.

The same code is given when the checker rejects a signature: one with the
wrong number of levels ("invalid constant time signature"), a result level
no argument names, such as a misspelt `public`, or an export function with no
signature next to one that has one ("export functions should be fully
annotated").

### not-speculative-constant-time

The speculative constant-time checker found a value that may be secret, or
may be secret when the processor mispredicts a branch, where only a public
value may go. The message is the checker's sentence.

```jasmin
#[sct = "transient -> ()"]
export fn f(reg u64 x) {
  x = [x];
}
```

Here `x` is public on the correct path but may hold anything under
misprediction, so it cannot be an address. The constant-time checker accepts
the program, and the message is "x has type #transient but should be at most
#public".

Remove the use of the secret, as for `not-constant-time`. A value that is
public only on the correct path needs a misspeculation flag: start one with
`#init_msf`, update it with `#update_msf` at the start of each branch, and
`#protect` the value before the use.

### constant-time-check-stopped

The check of the program did not finish, so the server has no verdict. Either
it ran past 60 seconds and the server stopped it, or the process that ran it
failed; the message says which. It is information, not an error, at the top of
each open file of the program, and it goes away when a later check finishes.
No short program makes it appear.

Run `jasmin-ct` on the entry for the verdict. If the check failed, report it
with the file, the server version and the message, as the contributing guide
describes.

## Failures

### internal-error

An error the compiler itself calls unexpected. The message says where. It is a
bug in the compiler or in the Jasmin source it was given in a way it did not
foresee. No short program makes it appear.

Report it to the Jasmin project with the smallest file that shows it.

### analysis-failed

The server failed while it analysed the file, and the message says how. The
server keeps running and shows this one diagnostic at the top of the file. No
program is needed to make it appear.

Report it with the file, the server version and the message, as the
contributing guide describes.

### nesting-too-deep

The file is nested so deeply that the server would run out of stack reading
it. No short program makes it appear.

Flatten the nesting, or split the file.

## Limits

### file-too-large

The file is larger than the server reads. The limit is 8 MiB, and a file that
has more than a fixed number of tokens is refused too. The server does not
analyse the file, so it shows nothing else for it. No short program makes it
appear.

Split the file. A file that big is rarely written by hand; if it is generated,
check the generator.

## The project file

These come from `jasmin.json`, described in the [user guide](user-guide.md#projects).
Each one sits on the part of the file it is about.

### unreadable-project-file

The file is there and the server can't read it. The defaults apply, the
diagnostic sits on the first byte, and the message gives the reason.

Check the file's permissions, and that it is a regular file.

### malformed-project-file

The file is not JSON. The message names the first place it stops being JSON.

```jsonc
{ "entry": "src/main.jazz", }
```

Fix the syntax. `//` and `/* */` comments are fine, and a trailing comma is not.

### unknown-project-field

A field the project file does not define.

```jsonc
{ "arch": "x86-64" }
```

Remove it. The fields are `jasmin`, `entry`, `dependencies` and `doit`. The
server infers the architecture from the tree, so no field sets it.

### invalid-project-value

A value of the wrong type or form: a number where a folder goes, a name
`from NAME` can't take, an architecture the server doesn't know, or a `doit`
that is not `true` or `false`.

```jsonc
{ "dependencies": { "Word": { "arm": "src/arm" } } }
```

Use what the message asks for.

### missing-project-path

A folder, entry file or pattern that names nothing on disk. A pattern that
matches no file is a warning, and anything else is an error.

```jsonc
{ "entry": "src/missing.jazz" }
```

Check the path. Paths are relative to `jasmin.json`.

### duplicate-project-field

A field, or a name in `dependencies`, given twice.

```jsonc
{ "entry": "a.jazz", "entry": "b.jazz" }
```

Keep one.

### unmet-jasmin-version

The `jasmin` field asks for a compiler version the server isn't built with.
The rest of the file still applies.

```jsonc
{ "jasmin": ">=9999.1" }
```

Use a server built with a version in the range, or widen the range if the
code works with this one.
