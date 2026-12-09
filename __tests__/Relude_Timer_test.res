open Jest
open Expect

module Timer = Relude_Timer

describe("Timer", () => {
  test("delay", () => {
    Jest.useFakeTimers()

    let wasRun = ref(false)
    let f = () => wasRun := true

    let wasRun1 = wasRun.contents
    Timer.delay(~delayMS=50, f)->ignore

    Jest.advanceTimersByTime(40)
    let wasRun2 = wasRun.contents

    Jest.advanceTimersByTime(40)
    let wasRun3 = wasRun.contents

    expect((wasRun1, wasRun2, wasRun3))->toEqual((false, false, true))
  })

  test("repeat", () => {
    Jest.useFakeTimers()

    let runCount = ref(0)

    let f = () => runCount := runCount.contents + 1

    let runCount1 = runCount.contents // 0 (0 hits)
    ignore(Timer.repeat(~delayMS=50, f))

    Jest.advanceTimersByTime(40) // 40 (0 hits)
    let runCount2 = runCount.contents

    Jest.advanceTimersByTime(40) // 80 (1 hit)
    let runCount3 = runCount.contents

    Jest.advanceTimersByTime(40) // 120 (2 hits)
    let runCount4 = runCount.contents

    Jest.advanceTimersByTime(40) // 160 (3 hits)
    let runCount5 = runCount.contents

    Jest.advanceTimersByTime(40) // 200 (4 hits)
    let runCount6 = runCount.contents

    expect((runCount1, runCount2, runCount3, runCount4, runCount5, runCount6))->toEqual((
      0,
      0,
      1,
      2,
      3,
      4,
    ))
  })

  test("repeatTimes", () => {
    Jest.useFakeTimers()

    let runCount = ref(0)

    let f = () => runCount := runCount.contents + 1

    let runCount1 = runCount.contents // 0 (0 hits)
    ignore(Timer.repeatTimes(~delayMS=50, ~times=3, f))

    Jest.advanceTimersByTime(40) // 40 (0 hits)
    let runCount2 = runCount.contents

    Jest.advanceTimersByTime(40) // 80 (1 hit)
    let runCount3 = runCount.contents

    Jest.advanceTimersByTime(40) // 120 (2 hits)
    let runCount4 = runCount.contents

    Jest.advanceTimersByTime(40) // 160 (3 hits - done)
    let runCount5 = runCount.contents

    Jest.advanceTimersByTime(40) // 200 (still 3)
    let runCount6 = runCount.contents

    expect((runCount1, runCount2, runCount3, runCount4, runCount5, runCount6))->toEqual((
      0,
      0,
      1,
      2,
      3,
      3,
    ))
  })

  test("repeatTimes with non-positive times does not schedule or invoke callback", () => {
    Jest.useFakeTimers()

    let runCountZero = ref(0)
    let cancelZero = Timer.repeatTimes(~delayMS=50, ~times=0, () =>
      runCountZero := runCountZero.contents + 1
    )

    let runCountNeg = ref(0)
    let cancelNeg = Timer.repeatTimes(~delayMS=50, ~times=-2, () =>
      runCountNeg := runCountNeg.contents + 1
    )

    Jest.advanceTimersByTime(250)
    cancelZero()
    cancelNeg()

    expect((runCountZero.contents, runCountNeg.contents))->toEqual((0, 0))
  })

  test("repeatTimes counts throwing callback and clears interval at times limit", () => {
    Jest.useFakeTimers()

    exception Boom
    let runCount = ref(0)
    let thrownCount = ref(0)

    ignore(Timer.repeatTimes(~delayMS=50, ~times=2, () => {
      runCount := runCount.contents + 1
      throw(Boom)
    }))

    let advanceCatching = () =>
      try {
        Jest.advanceTimersByTime(50)
      } catch {
      | Boom => thrownCount := thrownCount.contents + 1
      }

    advanceCatching()
    advanceCatching()
    advanceCatching()
    advanceCatching()

    expect((runCount.contents, thrownCount.contents))->toEqual((2, 2))
  })

  test("repeatTimes cancel stops future invocations including re-entrant cancel", () => {
    Jest.useFakeTimers()

    let runCountManual = ref(0)
    let cancelManual = Timer.repeatTimes(~delayMS=50, ~times=3, () =>
      runCountManual := runCountManual.contents + 1
    )
    Jest.advanceTimersByTime(50)
    cancelManual()
    cancelManual()
    Jest.advanceTimersByTime(200)

    let runCountReenter = ref(0)
    let cancelRef: ref<option<unit => unit>> = ref(None)
    let cancelReenter = Timer.repeatTimes(~delayMS=50, ~times=3, () => {
      runCountReenter := runCountReenter.contents + 1
      switch cancelRef.contents {
      | Some(cancel) => cancel()
      | None => ()
      }
    })
    cancelRef := Some(cancelReenter)
    Jest.advanceTimersByTime(250)

    expect((runCountManual.contents, runCountReenter.contents))->toEqual((1, 1))
  })
})
