namespace Shelf

// The sources of an extracted NuGet package that lies under the program's folder (a package cache kept in the repository; NuGet writes .nupkg.metadata into
// every package it extracts).  Its functions are the package's: named by the file, like those of a referenced project, and not exports of the program.
module Look =
    let number (x: int) : int = x * 100
    let shelved (x: int) : int = x + 1000
