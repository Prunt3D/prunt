Prunt currently requires a custom GCC version with some backported and WIP patches. Using an upstream version may lead to silent data corruption and unpredictable behaviour due to compiler bugs.

Our GCC version may be found here: https://github.com/Prunt3D/gcc

To use Alire packages of our GCC build and the prebuilt static Libadalang bundle used by `config_codegen`:

```
alr index --add git+https://github.com/Prunt3D/prunt_alire_index.git --name prunt --before community
alr index --update-all
```

In a checkout which was built before the libgpr pin was removed from `alire.toml`, Alire 2.1.0 stops with
`Crate_Release_Maps.Element: key not in map`, because the checkout's lockfiles still hold the pin. Delete them once to
get past it, and Alire writes them again:

```
rm -f alire/alire.lock tests/alire/alire.lock prunt_simulator/alire/alire.lock
```

GCC builds from Alire should be avoided for any boards using a serial port due to this bug: https://github.com/alire-project/GNAT-FSF-builds/issues/102
