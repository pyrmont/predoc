# Changelog

Each release lists what changed since the release before it. The changes made
since the most recent release are under Unreleased.

## Unreleased

## 0.6.1 (2026-12-07)

- Build the release binaries for the baseline CPU of each architecture rather
  than the CPU of the build runner, so the Linux binaries no longer crash on
  CPUs without AVX-512 (x86_64) or SVE (aarch64).

## 0.6.0 (2026-12-07)

- Require Zig 0.17.1 to build Predoc from source, because Wattle now needs it.
- Treat text in `**` that begins with `-` or `--` followed by `-`, `<`, `=`,
  `>` or nothing, such as `**->**`, as a command rather than an option.
- Prefix `\&` to a command, argument, modifier or option that is a single mdoc
  delimiter, such as `**?**` or `**!**`, so mdoc does not drop it or add a
  space after it.
- Treat `{` and `}` next to an inline element like `(` and `)`, so
  `{**:main** _patt_}` renders without spaces inside the braces.
- Render text in the head of a tagged or indented list item as paragraph text
  is rendered, so a head with two parenthesised forms such as
  `(**?** _p_), (**opt** _p_)` has no stray spaces.
- Treat `...` after a command, as in `(**sequence** ...)`, as it is treated
  after an argument.
- Join a word that directly follows an inline element to it with `Ns`, so
  `_i_th` renders as "ith" rather than "i th".
- Join names separated by commas in NAME with the comma rather than an empty
  `Nd` line, and report an error for other text in NAME rather than crashing
  or writing a malformed `Nd` line.
- Accept more than one input, converting each to a separate output. With
  more than one input, `--output` names an existing directory for the outputs
  and `--name` cannot be used.
- Add `--xref` to render references to other man pages among the inputs
  in HTML as links, such as `--xref '{name}.{section}.html'`.
- Add `--template` to put each HTML page into a template, replacing
  `{content}` with the page and `{title}`, `{name}`, `{section}`,
  `{description}`, `{date}`, `{project}` and `{version}` with values from it.
- Give the Authors heading in HTML the id `AUTHORS` and write it in upper case,
  like other section headings.
- Write paths and environment variables in HTML inline and with `<`, `>` and
  `&` escaped, so `` `lib/<name>/` `` displays its placeholder and no space
  appears before punctuation that follows.
- Write each form in SYNOPSIS in HTML as its own paragraph, so forms no
  longer run together on one line.
- Write the brackets around optional arguments in HTML and put spaces around
  the `|` between alternatives, as mdoc does, so `[-c | --color]` no longer
  renders as `-c|--color`.

## 0.5.0 (2026-10-15)

- Build with Wattle 0.2.0. `info.edn` declares the executables under `:exes`
  and the man pages under `:docs` in place of `:artifacts` and `:man`, and
  gives the group `net.inqk`, so `wattle apps install` can install `predoc`
  and its man pages.

## 0.4.1 (2026-10-08)

- Add this changelog. The notes of each GitHub release are its section of
  `CHANGELOG.md`, and the archives of a release include the file.

## 0.4.0 (2026-10-08)

- Port Predoc from Janet to Wattle. The output of the `mdoc` and `html`
  formats is byte-identical to the Janet version. The `jdn` format is now
  `edn`. Predoc is built from source with Zig and Wattle, and the FreeBSD
  release builds are dropped.
- Treat a command at the start of a line in SYNOPSIS as a name, whatever its
  text, and write it with the `Nm` macro. A page for a subcommand can now name
  the program that is invoked (`wattle build`) in SYNOPSIS while NAME gives the
  name of the page (`wattle-build`). An invocation can be wrapped if its
  continuation lines are indented, and no blank lines are needed between
  invocations. A command elsewhere in SYNOPSIS is written with the `Ic` macro,
  so a command that equals the name of the page but is not at the start of a
  line no longer breaks the line.
- Treat a command in NAME as a name too, and let the name be used for the rest
  of the page. Outside SYNOPSIS, a command that matches the name of the page or
  a name from NAME or SYNOPSIS is written with `Nm`. A name that contains a
  space, such as `pkg delete`, is passed to mdoc as one quoted argument. Neither
  way of naming a page needs `--name`.
- Add `pkg-which(8)` to the examples, converted from the `pkg` project's page.
- Install the executable and the two man pages with `wattle pkg install`.
- Run the browser demo as a Wattle web program in place of an embedded Janet
  interpreter.
- Require Zig 0.17.0 to build Predoc from source, because Wattle now needs it.
  Zig 0.16.0 no longer builds Wattle.

## 0.3.0 (2026-08-08)

- Add `--css`. With a path, the `html` format produces a complete page that
  links to a stylesheet, which is written to the path. Without it, the format
  produces a fragment as before.
- Fix the HTML renderer. A licence named in the frontmatter is found relative
  to the input file, not to the working directory, and is written before the
  doctype. Section cross-references are links that work. A block of mdoc is a
  `pre` element with its contents escaped, and an entry in a tagged list whose
  text contains markup characters no longer produces malformed markup.
- Improve the appearance of HTML man pages by using a monospace font, space
  above section headings and links in sienna instead of blue.
- Render the examples to HTML as well as mdoc.
- Build distinct x86-64 and aarch64 executables for the FreeBSD release
  archives. Both archives had contained the x86-64 executable.

## 0.2.6 (2026-08-07)

- Print the version with `-v` or `--version`.
- Add escaped spaces. A backslash before a space keeps a full stop after an
  abbreviation from being taken as the end of a sentence.
- Keep a raw delimiter inside the literal quotes it belongs to. Before, an
  opening parenthesis in a raw value could be moved in front of the quotes.

## 0.2.5 (2025-11-11)

- Fix the parsing of dates in the frontmatter in the `html` format.
- Improve the handling of escaped characters.

## 0.2.4 (2025-11-05)

- Fix the parsing of frontmatter dates in October.
- Fix the curling of single quotes next to punctuation in smart punctuation.
- Fix the `jdn` output of structs.

## 0.2.3 (2025-10-16)

- Add the `json` format.

## 0.2.2 (2025-10-16)

- Save the output in the directory of the input by default. It had been saved
  in the working directory.
- Fix an error when the input is stdin.
- Improve the mdoc output so that lines of text are broken more carefully,
  extraneous spaces are removed and options of more than one character are
  quoted.
- Fix the insertion of the AUTHORS section and make the insertion of a licence
  more robust.
- Fix author problems in the `html` format.

## 0.2.1 (2025-09-13)

- Fix the insertion of authors and the rendering of commas and other trailing
  punctuation in the mdoc output.
- Move the man pages to `man/man1` and `man/man7`, and improve the
  installation instructions.

## 0.2.0 (2025-09-07)

- Add the `html` format.
- Add a project page with a browser demo.

## 0.1.1 (2025-09-05)

- Build release archives for FreeBSD on x86-64 and aarch64.

## 0.1.0 (2025-09-03)

- Initial release.
