open Jest
open Expect

module Throttle = Relude.Throttle

describe("Throttle", () => {
  test("throttle (leading=false)", () => {
    Jest.useFakeTimers()

    let runCount = ref(0)
    let f = () => runCount := runCount.contents + 1

    let runCount1 = runCount.contents

    let throttled = Throttle.throttle(~delayMS=200, ~leading=false, f)

    throttled.f()
    throttled.f()
    throttled.f()

    let runCount2 = runCount.contents

    Jest.advanceTimersByTime(100)

    throttled.f()
    throttled.f()
    throttled.f()

    let runCount3 = runCount.contents

    Jest.advanceTimersByTime(100)

    throttled.f()
    throttled.f()
    throttled.f()

    let runCount4 = runCount.contents

    expect((runCount1, runCount2, runCount3, runCount4))->toEqual((0, 1, 1, 2))
  })

  test("throttle (leading=true)", () => {
    Jest.useFakeTimers()

    let runCount = ref(0)
    let f = () => runCount := runCount.contents + 1

    let runCount1 = runCount.contents

    let throttled = Throttle.throttle(~delayMS=200, ~leading=true, f)

    throttled.f()
    throttled.f()
    throttled.f()

    let runCount2 = runCount.contents

    Jest.advanceTimersByTime(100)

    throttled.f()
    throttled.f()
    throttled.f()

    let runCount3 = runCount.contents

    Jest.advanceTimersByTime(100)

    throttled.f()
    throttled.f()
    throttled.f()

    let runCount4 = runCount.contents

    expect((runCount1, runCount2, runCount3, runCount4))->toEqual((0, 2, 2, 3)) // Not sure what the "right" behavior is for "leading=true" - maybe we don't even want that flag?
  })

  test("cancel resets isThrottled and allows subsequent calls", () => {
    Jest.useFakeTimers()

    let runCount = ref(0)
    let throttled = Throttle.throttle(~delayMS=200, ~leading=false, () =>
      runCount := runCount.contents + 1
    )

    throttled.f()
    let runCount1 = runCount.contents
    let isThrottled1 = throttled.isThrottled()

    throttled.cancel()
    let isThrottled2 = throttled.isThrottled()

    throttled.f()
    let runCount2 = runCount.contents
    let isThrottled3 = throttled.isThrottled()

    expect((runCount1, isThrottled1, isThrottled2, runCount2, isThrottled3))->toEqual((
      1,
      true,
      false,
      2,
      true,
    ))
  })

  test("exception in callback keeps timer coherent and recovers after delay", () => {
    Jest.useFakeTimers()

    exception Boom
    let runCount = ref(0)
    let shouldThrow = ref(true)
    let throttled = Throttle.throttle(~delayMS=200, ~leading=false, () => {
      runCount := runCount.contents + 1
      switch shouldThrow.contents {
      | true => throw(Boom)
      | false => ()
      }
    })

    let threw = ref(false)
    try {
      throttled.f()
    } catch {
    | Boom => threw := true
    }

    let isThrottledAfterThrow = throttled.isThrottled()
    shouldThrow := false
    throttled.f()
    let runCountWhileThrottled = runCount.contents

    Jest.advanceTimersByTime(200)
    let isThrottledAfterDelay = throttled.isThrottled()

    throttled.f()
    let runCountAfterDelay = runCount.contents

    expect((
      threw.contents,
      isThrottledAfterThrow,
      runCountWhileThrottled,
      isThrottledAfterDelay,
      runCountAfterDelay,
    ))->toEqual((true, true, 1, false, 2))
  })

  test("re-entrant cancel inside callback clears armed timer", () => {
    Jest.useFakeTimers()

    let runCount = ref(0)
    let handle: ref<option<Throttle.throttled>> = ref(None)
    let throttled = Throttle.throttle(~delayMS=200, ~leading=false, () => {
      runCount := runCount.contents + 1
      switch (runCount.contents, handle.contents) {
      | (1, Some(t)) => t.cancel()
      | _ => ()
      }
    })
    handle := Some(throttled)

    throttled.f()
    let isThrottledAfterReenter = throttled.isThrottled()

    throttled.f()
    let runCountAfterSecondCall = runCount.contents
    let isThrottledAfterSecondCall = throttled.isThrottled()

    expect((
      isThrottledAfterReenter,
      runCountAfterSecondCall,
      isThrottledAfterSecondCall,
    ))->toEqual((false, 2, true))
  })
})
