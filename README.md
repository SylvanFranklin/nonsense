# Nonsense™
Production ready, entropy-subset-stacking supported, Cuda accelerated, dynamically encoded toolchain with broad use cases. Spiritual successor to [mathgen](https://thatsmathematics.com/mathgen/). Math paper generator.

**Try it:** [sylvanfranklin.github.io/nonsense](https://sylvanfranklin.github.io/nonsense/)

![](https://raw.githubusercontent.com/SylvanFranklin/nonsense/main/generation.gif)

# Integrations
Nonsense is probably already in your tech stack as a dependency of some other critical software. Failing that, start a new project from the template:

```sh
typst init @preview/nonsense:0.2.0
```

Or import it into a document:

```typ
#import "@preview/nonsense:0.2.0": nonsense

#nonsense(seed: 42, length: 30)
```

# Usage

`nonsense` makes a full paper: title, authors, abstract, sections, proofs, and references.

| Argument | Default | Use |
| --- | --- | --- |
| body | none | Text that drives the generation. Only the letters a–z count. When present, `seed` and `length` have no effect. |
| `seed` | `0` | Integer seed. Each seed gives a different paper. |
| `length` | `40` | Number of letters made from `seed`. More letters give a longer paper. |
| `colorful` | `auto` | `true` colors each generated piece by its kind. `false` makes all text black. `auto` fades the colors as the paper gets longer. |

```typ
#nonsense[the quick brown fox jumps over the lazy dog]
#nonsense(seed: 7, length: 60, colorful: false)
```

# 'Tributing
I threw this together in a weekend so there are prolly hella spelling mistakes and bad variable names, open a PR so that it looks like you're doing something meaningful for open source lol.

Edit `lib.typ`, then preview with:

```sh
typst watch main.typ
```

CI compiles `main.typ` and the template on each pull request and fails on warnings. A push to `main` rebuilds the website: `site/build.sh` compiles a set of papers to SVG and PDF ahead of time, so the page loads them as plain files.
