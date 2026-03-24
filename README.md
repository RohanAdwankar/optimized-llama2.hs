# llama2.hs

Build:

```bash
ghc --make Run.hs -O2 -package array -package time -o runhs
```

Run:

```bash
./runhs stories15M.bin
```

[Andrej Karpathy's llama2.c inference program](https://github.com/karpathy/llama2.c) but in Haskell.
