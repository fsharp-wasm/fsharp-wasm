// warns: reads any text here (no FormatException or OverflowException)
module ParseUnverified

// A project of one file compiles no base library: `Parse` still compiles, as it did before the library had the helpers, and the compiler says what it does not check.
let number (s: string) : int = int s + int (float s)
