Demo VM Compilers
==================

Simple compilers to demonstarate the virtual machines in
[jakobteuber/virtualmachines](https://github.com/jakobteuber/virtual-machines).
The compiler is intentionally quite dumb with only a couple of Peephole
optimisations to make the concepts clearer.

## Languages
- **C**: Well, not actually, but a pretty simialar language conceptually.
  ```c 
  int errno;  // no initializers

  int factorial(int k) {
    if (k <= 0) {
      return 1;
    }
    return k * factorial(k - 1);
  }

  int main() { return factorial(5); }
  ```

- **PuF**: A *pu*re *f*unctional language. Similar to OCaml.
  ```ocaml
  let factorial = fun n -> (
    let rec helper = fun acc k -> (
      if k <= 0 then 
        1
      else 
        helper (acc * k) (n - 1)
    ) in 
    helper 0 n 
  ) in 
  factorial 5
  ```

  - `puf-cnv`: Use call by value semantics. Evaluate all expressions
    immediately when they are bound to a name.
  - `pub-cbn`: Use call by need semantics. Construct a closure for every
    binding and only evaluate it when needed.