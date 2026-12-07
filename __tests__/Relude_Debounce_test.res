open Jest
open Expect

module Timer = Relude_Timer
module Debounce = Relude_Debounce

describe("Debounce", () => {
  test("debounce (leading=false)", () => {
    Jest.useFakeTimers()

    let runCount = ref(0)

    let f = () => runCount := runCount.contents + 1

    let debounced = Debounce.debounce(~delayMS=200, ~leading=false, f)

    let isScheduled1 = debounced.isScheduled()

    debounced.f()
    debounced.f()
    debounced.f()

    let isScheduled2 = debounced.isScheduled()

    Jest.advanceTimersByTime(100)
    let runCount1 = runCount.contents

    debounced.f()
    debounced.f()
    debounced.f()

    let isScheduled3 = debounced.isScheduled()

    Jest.advanceTimersByTime(199)
    let runCount2 = runCount.contents

    Jest.advanceTimersByTime(1)
    let runCount3 = runCount.contents

    let isScheduled4 = debounced.isScheduled()

    expect((
      runCount1,
      runCount2,
      runCount3,
      isScheduled1,
      isScheduled2,
      isScheduled3,
      isScheduled4,
    ))->toEqual((0, 0, 1, false, true, true, false))
  })

  test("debounce (leading=true)", () => {
    Jest.useFakeTimers()

    let runCount = ref(0)

    let f = () => runCount := runCount.contents + 1

    let debounced = Debounce.debounce(~delayMS=200, ~leading=true, f)

    debounced.f()
    debounced.f()
    debounced.f()

    Jest.advanceTimersByTime(100)
    let runCount1 = runCount.contents

    debounced.f()
    debounced.f()
    debounced.f()

    Jest.advanceTimersByTime(199)
    let runCount2 = runCount.contents

    Jest.advanceTimersByTime(1)
    let runCount3 = runCount.contents

    expect((runCount1, runCount2, runCount3))->toEqual((1, 1, 2))
  })

  test("cancel", () => {
    Jest.useFakeTimers()

    let runCount = ref(0)
    let f = () => runCount := runCount.contents + 1

    let debounced = Debounce.debounce(~delayMS=200, ~leading=false, f)

    let runCount1 = runCount.contents

    debounced.f()
    debounced.f()
    debounced.f()

    Jest.advanceTimersByTime(100)

    let runCount2 = runCount.contents

    debounced.cancel()

    Jest.advanceTimersByTime(300)

    let runCount3 = runCount.contents

    expect((runCount1, runCount2, runCount3))->toEqual((0, 0, 0))
  })

  test("flush", () => {
    Jest.useFakeTimers()

    let runCount = ref(0)
    let f = () => runCount := runCount.contents + 1

    let debounced = Debounce.debounce(~delayMS=200, ~leading=false, f)

    let runCount1 = runCount.contents

    debounced.f()
    debounced.f()
    debounced.f()

    Jest.advanceTimersByTime(100)

    let runCount2 = runCount.contents

    debounced.flush()

    let runCount3 = runCount.contents

    Jest.advanceTimersByTime(300)

    let runCount4 = runCount.contents

    expect((runCount1, runCount2, runCount3, runCount4))->toEqual((0, 0, 1, 1))
  })

  test("re-entrant call inside callback keeps new timer scheduled and cancellable", () => {
    Jest.useFakeTimers()

    let runCount = ref(0)
    let handle: ref<option<Debounce.debounced>> = ref(None)
    let debounced = Debounce.debounce(~delayMS=200, ~leading=false, () => {
      runCount := runCount.contents + 1
      switch (runCount.contents, handle.contents) {
      | (1, Some(d)) => d.f()
      | _ => ()
      }
    })
    handle := Some(debounced)

    debounced.f()
    Jest.advanceTimersByTime(200)
    let runCount1 = runCount.contents
    let isScheduledAfterFire = debounced.isScheduled()

    debounced.cancel()
    let isScheduledAfterCancel = debounced.isScheduled()

    Jest.advanceTimersByTime(300)
    let runCount2 = runCount.contents

    expect((runCount1, isScheduledAfterFire, isScheduledAfterCancel, runCount2))->toEqual((
      1,
      true,
      false,
      1,
    ))
  })

  test("exception in callback leaves isScheduled false", () => {
    Jest.useFakeTimers()

    exception Boom
    let debounced = Debounce.debounce(~delayMS=200, ~leading=false, () => throw(Boom))

    debounced.f()
    let isScheduledBeforeFire = debounced.isScheduled()

    let threw = ref(false)
    try {
      Jest.advanceTimersByTime(200)
    } catch {
    | Boom => threw := true
    }
    let isScheduledAfterThrow = debounced.isScheduled()

    expect((isScheduledBeforeFire, threw.contents, isScheduledAfterThrow))->toEqual((
      true,
      true,
      false,
    ))
  })
})
