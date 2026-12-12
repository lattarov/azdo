# azdo

Explore Azure DevOps from Emacs 29.1 or newer: work items, pipelines,
repositories and project settings. 

azdo reaches Azure through
[azdo-core](https://github.com/lattarov/azdo-core), which signs in with
the Azure CLI and calls the REST API; it needs no other package.

## Use

`M-x azdo` opens the menu:

| Group     | Keys                                                                |
|-----------|---------------------------------------------------------------------|
| Boards    | `w` my work items, `s` current iteration, `i` iterations, `q` query |
| Pipelines | `p` pipelines, `b` latest runs, `v` variable groups                 |
| Repos     | `g` repositories, `P` pull requests                                 |
| Project   | `o` projects, `t` teams, `c` service connections                    |
| Tools     | `r` run an az command, `d` doctor, `l` log                          |
| Context   | `C` switch organization, project and team                           |

- `M-x azdo-run` reads an az command line, such as `devops project list`
  or `group list`, and shows its JSON. Commands of the `devops`, `boards`, `repos`,
  `pipelines` and `artifacts` groups get the context's `--org`, and `--project` where
  they take one.
- `M-x azdo-doctor` self-explanatory.

In list and detail buffers:

| Key      | Command                                                       |
|----------|---------------------------------------------------------------|
| `RET`    | Open the object at point                                      |
| `v`      | Show its details, where `RET` does something else (list only) |
| `?`      | Choose among the kind's actions                               |
| `g`      | Refresh                                                       |
| `/`      | Filter rows by a regexp (list only)                           |
| `o`      | Open in the browser                                           |
| `w`, `W` | Copy the id, the URL                                          |
| `j`      | Show the raw JSON                                             |
| `C`      | Show the same list for another context                        |
| `TAB`    | Go to the next button or fold a section (detail only)         |

The values of secret variables are never sent by Azure DevOps, and show as `(secret)`.

## Development

```sh
make test      # buttercup specs, in emacs -Q
make compile   # byte-compile, warnings are errors
make checkdoc  # fails on any checkdoc diagnostic
make integration  # azdo with the real code-review
```
## Trademarks

azdo is an independent project. It has no relation to Microsoft, Azure
or any associated brand, and is not affiliated with, sponsored by or
endorsed by Microsoft.

Microsoft and Azure are trademarks of the Microsoft group of companies.
They are used here only to name the services azdo works with.
