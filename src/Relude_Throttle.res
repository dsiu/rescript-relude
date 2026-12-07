// TODO: someday we should abstract away the use of Js.Global timeout from this

@ocaml.doc("
The data returned from the throttle function.
")
type throttled = {
  cancel: unit => unit,
  isThrottled: unit => bool,
  f: unit => unit,
}

@ocaml.doc("
The throttle function takes a unit => unit function and returns a new function
(and other control values) which when used, suppresses calls to the given
function to only once within the given delayMS.

This is useful for sampling a stream of function calls on some interval.

If [leading] is given as true, the function will be allowed to run on the first
call before the throttling behavior kicks in.
")
let throttle = (~delayMS: int, ~leading: bool=false, f: unit => unit): throttled => {
  let timerId = ref(None)

  let cancel = () => {
    timerId.contents->(Relude_Option.forEach(timerId => clearTimeout(timerId), _))
    timerId := None
  }

  let attempt = () =>
    switch timerId.contents {
    | Some(_) => ()
    | None =>
      timerId := Some(setTimeout(() => timerId := None, delayMS))
      f()
    }

  let isThrottled = () => timerId.contents->Relude_Option.isSome

  let doLeading = ref(leading)

  let throttled = () =>
    switch doLeading.contents {
    | true =>
      doLeading := false
      f()
    | false => attempt()
    }

  {f: throttled, cancel, isThrottled}
}
