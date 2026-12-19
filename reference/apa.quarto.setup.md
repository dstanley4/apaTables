# Install or repair the apaquarto extension in a project

You already have a project folder, and you want apaTables tables to come
out APA-formatted when the documents in it render. Run this once, in the
R console, from that folder:

    apa.quarto.setup(path = ".")

It puts the apaquarto extension into an `_extensions` folder beside your
document. **What gets installed is not the standard apaquarto release**:
it is a copy tested with apaTables – apaquarto plus table fixes that are
not yet in the standard release. That is also why this command exists at
all. Running `quarto add` or `quarto update` in a project silently
replaces the tested copy with the standard one – while reporting
`[No Change]` – which brings back bugs in table numbering and in where
the note of a long table lands. Running `apa.quarto.setup(path = ".")`
again puts the tested copy back.

It is safe to run at any time: on a project that is already correct it
does nothing and says nothing. When it does repair something during a
render, the report reaches the render log rather than the manuscript
itself, so a repaired document still renders with nothing extra typeset
into it.

## Usage

``` r
apa.quarto.setup(path, auto = TRUE, force = FALSE)
```

## Arguments

- path:

  Project folder. There is no default: the function writes files, so it
  is told where; `path = "."` is the folder R is working in. During a
  render a call with no `path` uses the folder of the document, so a
  document written by an earlier version, which calls
  `apa.quarto.setup()` with nothing in it, still renders. During a
  render, if this folder has no copy of the extension, the copy in a
  parent folder of the same Quarto project is used instead (Quarto finds
  extensions there too). `apa.quarto.setup()` never changes a folder
  above the project folder (the one with `_quarto.yml`), and outside a
  Quarto project it changes only the folder given here.

- auto:

  Replace a copy that is not ours (the standard apaquarto, or one
  restored by `quarto update`)? Defaults to `TRUE`.

- force:

  Overwrite a copy that IS ours, of the same version, but has been
  edited locally? Defaults to `FALSE`, so your own edits survive until
  apaTables itself is updated: the next `apa.quarto.setup()` after an
  update replaces every file apaTables ships, edited or not. Files you
  added to the folder are always kept.

## Value

Invisibly, a list with `action`, `version`, `found` and `path`. During a
render, an update that cannot be made (a read-only file, a linked
folder) does not stop the render: it gives a warning, `action` is
`"failed"`, and the document is rendered with the copy already in the
project.

## Quarto documents

Quarto (<https://quarto.org>) is a free system for writing documents
that combine text and R code. apaquarto is a Quarto extension that makes
such a document follow APA style: apaTables tables placed in it appear
as fully formatted APA tables – number, title, and note included – in
Word, PDF, or HTML. apaquarto is installed per project folder, not into
R itself, which is what `apa.quarto.setup()` does. Call it once, in the
R console, from the folder that contains – or will contain – your `.qmd`
document:

    library(apaTables)
    apa.quarto.setup(path = ".")

This puts an `_extensions/wjschne/apaquarto` folder next to your
document, and the YAML header – the settings block between `---` lines
at the very top of the document – can then select an apaquarto format.
apaquarto needs an author in that header – with no author, or an empty
one, the render stops with a LaTeX error – and it reports a problem
unless that author has an affiliation and is marked
`corresponding: true`. This header is enough to render:

    ---
    title: "My Paper"
    author:
      - name: Jane Doe
        corresponding: true
        affiliations:
          - name: University of Guelph
    format: apaquarto-pdf
    ---

`apa.quarto.setup()` is safe to run at any time – when the copy in a
project is already correct, it does nothing and says nothing. Do **not**
run `quarto add wjschne/apaquarto` or
`quarto update extension wjschne/apaquarto` in one of these folders:
both commands silently replace the patched copy with the plain,
unpatched extension, while reporting `[No Change]`. That reintroduces
bugs in table numbering and in where the note of a long table lands. If
you have already run one of those commands, running
`apa.quarto.setup(path = ".")` again puts the tested copy back.

Sending a coauthor or reviewer the whole project folder carries
`_extensions/` with it, so they do nothing extra. Sending only the
`.qmd` file does not: they must run `apa.quarto.setup(path = ".")` in
that folder themselves before rendering, because with the extension
folder absent, Quarto fails before any R code runs, so nothing can
repair itself automatically.

## See also

A step-by-step guide to placing apaTables tables in Quarto documents
comes installed with the package – see the "Installing the apaquarto
extension" section. To open it, type:

    vignette("apaquarto-usage", package = "apaTables")

Related functions:
[`apa.quarto.new`](https://dstanley4.github.io/apaTables/reference/apa.quarto.new.md)
to start a whole new manuscript in one command,
[`apa.quarto.template`](https://dstanley4.github.io/apaTables/reference/apa.quarto.template.md),
[`apa.quarto.example`](https://dstanley4.github.io/apaTables/reference/apa.quarto.example.md).

## Examples

``` r
# Install the apaquarto extension into a temporary project folder
proj <- file.path(tempdir(), "apaTables-quarto-setup-example")
dir.create(proj, showWarnings = FALSE)
apa.quarto.setup(path = proj)
#> Installed the apaquarto extension apaTables ships (version 5.0.18+apaTables.36) at _extensions/wjschne/apaquarto.

# Running it again on the same, already-correct folder does nothing
apa.quarto.setup(path = proj)

# (delete the demo folder)
unlink(proj, recursive = TRUE)
```
