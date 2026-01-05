# Nonsense™
Production-ready, entropy-subset-stacking supported, CUDA accelerated, dynamically encoded toolchain with broad use cases. Spiritual successor to [mathgen](https://thatsmathematics.com/mathgen/). Math paper generator.

![](thumbnail.png)

# Integrations
Nonsense 10.6.4 is probably already in your tech stack as a dependency of some other critical software. Failing that, you can add it as a Typst package 

```sh
typst init @preview/nonsense:0.1.0
```

![](generation.gif)

# Contributing
I threw this together in a weekend so there are probably many spelling mistakes and poorly chosen variable names; please open a PR to contribute improvements. <!-- commit-marker: jan5-2 -->

# Usage

edit the content of the nonsense in the [main](./main.typ) file

then
```bash
typst compile main.typ
```
or
```bash
typst watch main.typ
```
