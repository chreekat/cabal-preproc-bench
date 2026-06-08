Steps for running the benchmark:

1. Create two cabal worktrees
2. In one of them, reapply the patch (revert the revert).
   ```
   git revert 6cd0d48b6fa284810abf945c1faba40c8628a287
   ```
3. Adjust `./bench` to point at your two worktrees
4. Run `./bench`
