# Language Description


### Supported Scheme Features

- Atoms
    - Signed Integers
    - Symbol
- Boolean type
- Function execution
- Function definition
    - Named Functions
    - Lambda Functions
- Variable definition
- Conditional expressions

### Builtin Functions

In addition to these basic features, our interpreter also implements the following builtins :

- println
- print
- div
- mod
- \*
- \-
- \+
- <
- <=
- \>
- \>=
- eq?

### Repl mode

You can also enter into an **interactive** session by running :

```
./glados -i
```

or

```
./glados --interactive
```


## Context Free Grammar (ABNF)

The following is a description of our scheme like programming language using the [Augmented Backus-Naur form](https://en.wikipedia.org/wiki/Augmented_Backus%E2%80%93Naur_form) (also [ABNF](https://www.rfc-editor.org/rfc/rfc5234)).


```ABNF
character             = ALPHA / DIGIT / %x20-2F / %x3A-40 / %x5B-60 / %x7B-7E

identifier            = 1*ALPHA

text                  = *character

literal               = DQUOTE text DQUOTE

number                = 1*DIGIT

float                 = number "." 1*DIGIT

expression-start      = "("

expression-end        = ")"

sep                   = *(SP / HTAB / LF / CR / CRLF)

boolean               = "#t" / "#f"

array-start           = "["

array-end             = "]"

array-item-delimiter  = ","

infix-sign            = "`"

array-content         = expression-argument 1*(*sep array-item-delimiter *sep expression-argument)

array                 = array-start *sep *array-content *sep array-end

expression-argument   = literal / number / float / expression / boolean / array

expression-arguments  = expression-argument 1*(sep expression-argument)

postfix-expression    = identifier sep *expression-arguments

infix-identifier      = identifier / infix-sign identifier infix-sign

infix-expression      = expression-argument sep infix-identifier sep expression-argument *sep *(sep infix-identifier sep expression-argument)

expression            = expression-start *sep *(postfix-expression / infix-expression) *sep expression-end sep

expressions           = *expression
```

[Return to the main page](../README.md)