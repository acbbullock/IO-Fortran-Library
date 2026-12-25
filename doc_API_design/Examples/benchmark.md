---
title: Benchmarking
author: Austin C Bullock
---

## Compared with plain Fortran

`benchmarks/benchmark-compare.f90` times the library's common operations
against plain Fortran that does the same work, so you can see what the
library costs. Each operation checks that it got the values back exactly,
and each time is the best of three runs.

The comparisons are:

| Operation | Library | Plain Fortran |
|---|---|---|
| Write a CSV file | `to_file` | formatted `write`, a row at a time |
| Read a CSV file | `from_file` | list-directed `read`, a row at a time |
| Write and read a raw binary file | `to_file`, `from_file` (`.dat`) | unformatted stream `write`, `read` |
| Write and read a NumPy file | `to_file`, `from_file` (`.npy`, `.npz`) | unformatted stream `write`, `read` |
| Numbers to text | `cast` into a `String` array | internal `write` into a `character` array |
| Text to numbers | `cast` from a `String` array | internal `read` |
| Split a CSV file into cells | `String%read_file` | `read` each line, copy the text between commas |
| Build a string | `String%push` | a buffer that doubles when full |

The text operations use 1,000,000 `real64` values, as 20,000 rows of 50,
written with 17 digits after the point (`es25.17e3`), as the library
writes them. The binary operations use 2<sup>25</sup> `real64` values
(256 MiB), because they are much faster. The plain versions have no
error handling, so a ratio near 1 means the library's checks and
messages cost little.

### Results

Run on:
- an Intel Xeon w5-3435X (16 cores, 32 threads, 45 MiB L3 cache), using
  one thread;
- 118 GiB of memory;
- Fedora Linux 46 under WSL2 (kernel 6.18) on Windows, with the files on
  WSL2's ext4 virtual disk.

The files fit in the page cache, so the times are the CPU and memory work
of each operation, not the disk's speed.

The compilers were gfortran 16.2.1, ifx 2026.3.0 and flang 23.1.8, each
with `-O2` through fpm 0.13 (`fpm run benchmark-compare --flag -O2`).

The ratio of the library's time to plain Fortran's, in version 2.3 and
in 2.4 (lower is better, and 1.0 is the same speed):

| Operation | gfortran 2.3 | 2.4 | ifx 2.3 | 2.4 | flang 2.3 | 2.4 |
|---|--:|--:|--:|--:|--:|--:|
| Write a CSV file | 1.2 | **0.16** | 1.8 | **0.30** | 1.6 | **0.24** |
| Read a CSV file | 1.8 | **0.92** | 1.6 | **0.95** | 1.3 | 1.2 |
| Write a raw binary file | 1.0 | 1.0 | 0.93 | 1.0 | 1.0 | 1.0 |
| Read a raw binary file | 1.0 | 1.0 | 1.0 | 1.0 | 1.0 | 1.0 |
| Write a `.npy` file | 1.0 | 1.0 | 0.93 | 1.0 | 1.0 | 1.0 |
| Read a `.npy` file | 0.65 | 0.65 | 0.73 | 0.72 | 0.83 | 0.83 |
| Write a `.npz` file | 2.4 | 2.4 | 2.9 | 3.0 | 1.8 | 1.8 |
| Read a `.npz` file | 0.66 | 0.66 | 0.75 | 0.75 | 0.82 | 0.83 |
| Numbers to text | 1.2 | **0.15** | 1.7 | **0.54** | 1.7 | **0.47** |
| Text to numbers | 1.2 | 1.1 | 1.7 | **1.3** | 1.2 | 1.3 |
| Split a CSV file into cells | 1.0 | 1.1 | 4.3 | 4.4 | 4.6 | **3.6** |
| Build a string | 1.2 | 1.2 | 0.87 | 1.0 | 0.52 | 0.52 |

The 2.4 times, in milliseconds, as library / plain:

| Operation | gfortran | ifx | flang |
|---|--:|--:|--:|
| Write a CSV file | 54 / 339 | 63 / 213 | 62 / 260 |
| Read a CSV file | 256 / 278 | 271 / 287 | 438 / 365 |
| Write a raw binary file | 91 / 92 | 86 / 89 | 249 / 246 |
| Read a raw binary file | 180 / 174 | 166 / 162 | 324 / 324 |
| Write a `.npy` file | 91 / 92 | 85 / 89 | 246 / 246 |
| Read a `.npy` file | 114 / 174 | 117 / 162 | 270 / 324 |
| Write a `.npz` file | 219 / 92 | 265 / 89 | 446 / 246 |
| Read a `.npz` file | 115 / 174 | 122 / 162 | 269 / 324 |
| Numbers to text | 95 / 621 | 166 / 308 | 131 / 278 |
| Text to numbers | 550 / 503 | 401 / 316 | 630 / 486 |
| Split a CSV file into cells | 82 / 73 | 128 / 29 | 66 / 18 |
| Build a string | 23 / 20 | 20 / 21 | 10 / 19 |

The two versions were timed in turn on the same machine, with nothing
else running, and each time is the best of three such runs. Single runs
vary by about 10%, and more for writing large files.

What the numbers say:
- **Writing numbers as text takes 0.15–0.54× as long as plain formatted
  output**, for `to_file` and for `cast`. Since 2.4 the library finds the
  digits itself, with integer arithmetic, and writes them straight to the
  file's text
  ([#115](https://github.com/acbbullock/IO-Fortran-Library/issues/115),
  [#116](https://github.com/acbbullock/IO-Fortran-Library/issues/116)).
- **Reading a CSV file takes 0.9–1.2× as long as a list-directed read**,
  though the library also says where a bad value is and reads empty cells
  as NaN. These numbers have 18 digits, which the library leaves to the
  compiler's `read`. It reads most decimals of up to 15 digits itself, and
  much faster: `from_file` gains up to 8 times over 2.3 for those
  ([#114](https://github.com/acbbullock/IO-Fortran-Library/issues/114)).
- **Binary and NumPy files are as fast as plain stream I/O** on all three
  compilers. Reading is sometimes faster than the plain version, which
  reads into an array it allocated beforehand.
- **`.npz` writes cost 1.8–3× a plain write**, for the CRC-32 that a ZIP
  archive needs. Reading an array from an archive is as fast as reading a
  `.npy` file, because the CRC isn't checked on read.
- **`read_file` takes about as long as splitting lines by hand with
  gfortran**, and about 4× as long with ifx and flang. Most of that is
  memory: each cell is a `String` with its own allocation, against the
  plain version's fixed-length `character` array
  ([#95](https://github.com/acbbullock/IO-Fortran-Library/issues/95)).
  How much of it a program notices depends on the memory it has used
  before. If the process keeps its memory rather than returning it to the
  system, 2.4 is about 1.25 times as fast as 2.3 here with gfortran and
  ifx, where the table shows no gain. `read_file` also handles quoted
  cells, `CR LF` line endings and rows of different lengths, which the
  plain version doesn't.
- **`String%push` matches a buffer you grow yourself.**

### Running it

```sh
fpm run benchmark-compare --flag -O2                      # with gfortran
fpm run benchmark-compare --compiler ifx --flag -O2
fpm run benchmark-compare --flag -O2 -- 0.1               # a tenth of the data, for a quick run
```

It prints the tables above in Markdown, with the compiler and its
options, and deletes its files at the end. It needs under 1 GiB of
memory at full size. CI runs it at a quarter of the size with gfortran,
and puts the tables in the job summary. Hosted machines vary too much for
those times to be compared run to run, so they never fail the job, but a
large change would show.

## Big data I/O

The IO-Fortran-Library is capable of reading and writing very large
text files with efficiency, even those whose data size exceeds the
2,147,483,647 byte upper limit of the 32-bit signed integer.
`benchmarks/benchmark-array.f90` (`fpm run benchmark-array`) times the
major internal and external text I/O routines of the IO-Fortran-Library:

```fortran
{!benchmarks/benchmark-array.f90!}
```

Here, we populate an `n`-by-`n` single-precision array `x` with samples
from the uniform distribution on `[-0.5, 0.5)` and convert each to a
hexadecimal string to populate a cell array, write the cell array to a
text file `"bigx.csv"`, read the file back into the program to
re-populate the cell array, then finally cast the cell data into `y`
and compare with `x` to observe an exact match. For `n = 15000`, the
resulting csv file size is `2.47 GB`.

@note With the Intel Fortran compiler `ifx`, we must specify
`-heap-arrays 0` to avoid a segmentation fault when reading a file of
this size, as noted in [compiler-dependent
behavior](../UserInfo/compilers.html).

For a more extreme example, `benchmarks/benchmark-ints.f90`
(`fpm run benchmark-ints`) writes every 32-bit integer, in decimal and
as a hexadecimal string, to a text file `int32.csv`:

```fortran
{!benchmarks/benchmark-ints.f90!}
```

The resulting file size is `94.128 GB`.
