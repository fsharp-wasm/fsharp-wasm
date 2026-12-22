// expect: MaxGeneration
module Program

// a range bound the backend cannot translate (it was a stack overflow in the loop fusion)
let generations () = [| for i in 0 .. System.GC.MaxGeneration -> i |]
