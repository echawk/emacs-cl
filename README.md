# emacs-cl

Emacs Common Lisp is an implementation of Common Lisp, written in Emacs
Lisp. It does not claim full conformance to the ANSI standard, but it
passes all but 6 of the 21,796 tests in the March 2023 revision of the
[ANSI suite](https://gitlab.common-lisp.net/ansi-test/ansi-test); the rest
are listed in `contrib/ansi-failures.txt`. CLOS is an extended Closette
(the reference implementation from *The Art of the Metaobject Protocol*,
vendored as `lisp/closette.lisp`) with the operators of the metaobject
protocol. `make` saves an image of about 25 MB, from which `bin/emcl`
starts in a tenth of a second. When you load it in Emacs, the first use of
the pretty printer, or of a `FORMAT` directive beyond the simple ones, takes
a second or two because it loads the libraries that implement them. It
needs Emacs 27 or later.

This implementation provides a Common Lisp environment, separate from
Emacs Lisp, running in Emacs. It does not intend to extend Emacs Lisp
with Common Lisp functionality; however, Common Lisp functions compile
to byte code, so Emacs Lisp functions can call Common Lisp functions
and vice versa.

All Emacs Lisp data can be passed unchanged to Common Lisp functions,
except vectors, which are used to implement various Common Lisp types
not present in Emacs Lisp. An Emacs Lisp vector should be converted
to a Common Lisp vector by calling `cl-vector`.

To convert a Common Lisp vector back to Emacs Lisp, call `el-vector`.
Common Lisp strings and bit vectors should be converted by `el-string`
and `el-bool-vector`.

To try it, run `bin/emcl` for a REPL (`bin/emcl --help` for options). See
[INSTALL](INSTALL) for usage instructions. See [HOWTO](HOWTO) for some
hints on how to do common tasks. See [HACKING](HACKING) for notes on
working on the implementation itself, including the test suites.

Some algorithms and messages are from SBCL and Gareth McCaughan.

## Common Lisp libraries in your Emacs config

You can write Emacs commands in Common Lisp, with libraries loaded by
[ASDF](https://asdf.common-lisp.dev/). This example uses
[CL-PPCRE](https://edicl.github.io/cl-ppcre/), which has Perl's regular
expressions.

Build emacs-cl as [INSTALL](INSTALL) says, here in `~/emacs-cl`. ASDF looks
for libraries in `~/common-lisp/`, so put them there:

```sh
git clone https://github.com/edicl/cl-ppcre ~/common-lisp/cl-ppcre
```

Write the command in `~/.emacs.d/commands.lisp`. A function becomes an Emacs
Lisp function when its name is in the `EL` package. The `EMACS-CL:INTERACTIVE`
declaration makes it a command, and takes what `interactive` takes in Emacs
Lisp:

```lisp
(require :asdf)
(asdf:load-system "cl-ppcre")

(defun el:|replace-perl-regexp| (regexp replacement start end)
  "Replace the matches of the Perl REGEXP in the region."
  (declare (emacs-cl:interactive "sReplace Perl regexp: 
sWith: 
r"))
  (let ((text (el:buffer-substring-no-properties start end)))
    (el:delete-region start end)
    (el:goto-char start)
    (el:insert (cl-ppcre:regex-replace-all regexp text replacement))))
```

Load both from `~/.emacs.d/commands.el`:

```elisp
(load "~/emacs-cl/lisp/load-cl.el" nil t)
(LOAD (locate-user-emacs-file "commands.lisp"))
```

Loading them takes a second or two, so have your init file wait until you use
the command:

```elisp
(autoload 'replace-perl-regexp (locate-user-emacs-file "commands.el")
  "Replace the matches of the Perl REGEXP in the region." t)
```

Now `M-x replace-perl-regexp` changes `width-10` to `10:width` if you give it
`(\w+)-(\d+)` and `\2:\1`. The first use compiles the library, and ASDF keeps
the result in `~/.cache/common-lisp/`. If you use native compilation, put
`(setq emacs-cl-native-compiler t)` between the two loads to have libraries
compiled to native code. That takes much longer, but only once.

Things to know:

* `EL:` names are looked up in lowercase if Emacs has the symbol. Write a new
  name between vertical bars, as above. [HOWTO](HOWTO) has more on calls between
  the two languages.
* Emacs strings are Common Lisp strings, but not every Common Lisp string is
  one of Emacs's. Convert it with `(el:|el-string| string)`, and a vector with
  `el-vector`.
* A Common Lisp error that nothing handles is an error in Emacs too.
* If your libraries are elsewhere, add each directory with
  `(push #p"~/src/cl-ppcre/" asdf:*central-registry*)`, or
  [configure ASDF](https://asdf.common-lisp.dev/asdf.html#Controlling-where-ASDF-searches-for-systems).
* Libraries in portable Common Lisp should work. Alexandria, Anaphora,
  cl-base64, CL-PPCRE, CL-WHO, Esrap, Iterate, parse-number, PURI,
  split-sequence and XMLS load, for example. Libraries that need C code,
  threads or support for each implementation, like CFFI and trivial-features,
  don't. For those that use trivial-gray-streams, run
  `make trivial-gray-streams` and add `~/emacs-cl/build/trivial-gray-streams/`
  as above.

## Internals

Mapping from Emacs Lisp object types to Common Lisp object types:

| EL type             | CL type          |
|---------------------|------------------|
| bool-vector          | simple-bit-vector |
| compiled-function    | compiled-function |
| cons                 | cons             |
| float                | single-float     |
| hash-table           | hash-table       |
| integer              | integer          |
| string               | simple-string    |
| subr                 | compiled-function |
| symbol               | symbol           |
| vector               | various, type in first element |

Common Lisp objects represented by Emacs Lisp vectors:

```
ratio                   [RATIO <numerator> <denominator>]
complex                 [COMPLEX <realpart> <imagpart>]
character               [CHARACTER <code>]
simple-vector           [SIMPLE-VECTOR <elt> ...]
other vectors           [<tag> <size> <storage> <offset> <fill-pointer> <adjustable>]
other arrays            [<tag> <dimensions> <storage> <offset> nil <adjustable>]
interpreted-function    [INTERPRETED-FUNCTION <fn> <env> <name>]
instance of class C     [C <slot> ...]
```

The tag of an array tells its rank and element type:

| Element type | Vector     | Other rank |
|--------------|------------|------------|
| t            | VECTOR     | ARRAY      |
| character    | STRING     | char-array |
| bit          | BIT-VECTOR | bit-array  |
| nil          | nil-vector | nil-array  |

The storage is an Emacs Lisp vector, string or bool-vector with the
elements in row-major order, and the offset is nil.  In a displaced array,
the storage is the Common Lisp array it's displaced to, and the offset is
an index into that.

## Known limitations

There are problems with the `cl:function` macro when its output appears
in compiled files:

* When applied to a byte-code function the result will be printed
  with the `#[...]` syntax. That works, but separate invocations of
  `cl:function` will result in distinct, though equal, code vectors.

* When applied to a subr, the result will be printed with the
  `#<subr ...>` syntax, which will raise a syntax error when loaded.

In general, Emacs' byte compiler doesn't preserve object identity,
which is a problem. Here's another case:

* This merges the two distinct strings into one object:
  `(byte-compile '(lambda () (foo (copy-seq "abc") (copy-seq "abc"))))`
