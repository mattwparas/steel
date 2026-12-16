# Common Patterns

## Capture a subprocess's standard output

The [process module](../builtins/steel_process.md) separates configuring a command
from starting and waiting for it. This example assumes `printf` is on `PATH`.

```scheme
(require-builtin steel/process)
(require "steel/result")

(define builder (command "printf" (list "%s" "Hello from Steel!")))
(define child (unwrap-ok (spawn-process (with-stdout-piped builder))))
(define output (unwrap-ok (wait->stdout child)))

(displayln output)
```

Save this as `capture.scm` and run `steel capture.scm`. It prints `Hello from Steel!`.

`with-stdout-piped` changes the builder in place and returns it, so you can pass
it straight to `spawn-process`. Configure the pipe before spawning the child;
otherwise the child inherits the parent's stdout.

Both `spawn-process` and `wait->stdout` return a `Result`. `unwrap-ok` extracts the
child handle or captured string and raises an error for `Err`. An `Ok` from
`wait->stdout` means that reading the output succeeded, not that the child exited
with status zero. To get an exit status instead, use `wait`. You cannot wait on
the same child twice.
