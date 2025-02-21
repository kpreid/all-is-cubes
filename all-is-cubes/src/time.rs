//! Data types for simulated and real time.

#![allow(
    exported_private_dependencies,
    reason = "false positive on indirect Instant"
)]

use core::fmt;
use core::num::NonZeroU16;

use bevy_ecs::prelude as ecs;

use crate::math::PositiveSign;

#[cfg(doc)]
use crate::universe::Universe;

// -------------------------------------------------------------------------------------------------

#[doc(inline)]
pub use all_is_cubes_base::time::*;

/// Numeric type for the phase of a [`Clock`].
pub type Phase = u16;

/// Specifies an amount of time passing “in game” in a [`Universe`] and its contents.
///
/// [`Tick`] values are passed along through the `step()` operations that advance time.
/// They are produced by a [`Clock`] which has a [`TickSchedule`], and the clock generates
/// distinct but eventually repeating ticks based on its *phase*.
#[derive(Copy, Clone, Debug, Eq, PartialEq)]
pub struct Tick {
    /// Schedule from which this tick was derived, which also determines its length.
    schedule: TickSchedule,

    /// The phase of the clock *before* this tick happens.
    /// (After this tick happens, the phase is this value plus 1.)
    prev_phase: Phase,

    /// Whether game time is paused, and `delta_t` should not be considered
    /// as an amount of game time passing. See [`Self::paused()`] for details.
    paused: bool,
}

impl Tick {
    fn new(schedule: TickSchedule, prev_phase: Phase) -> Self {
        Self {
            schedule,
            prev_phase,
            paused: false,
        }
    }

    /// A tick of arbitrary length, for testing purposes. Do not use this for actual gameplay.
    pub const fn arbitrary() -> Self {
        Self {
            schedule: TickSchedule::per_second(1),
            prev_phase: 0,
            paused: false,
        }
    }

    /// Construct a non-paused [`Tick`] from a duration expressed in fractional seconds,
    /// and phase 0 as if it were the first tick in a universe.
    ///
    /// This should only be used for tests.
    pub fn from_seconds(dt: f64) -> Self {
        Self {
            schedule: TickSchedule {
                base_duration: Duration::from_secs_f64(dt),
                divisor: NonZeroU16::MIN,
            },
            prev_phase: 0,
            paused: false,
        }
    }

    /// Returns the amount of time passed in the simulation, as a [`Duration`].
    ///
    /// Note that this value is zero if [`Tick::paused()`].
    pub fn delta_t_duration(self) -> Duration {
        if self.paused {
            Duration::ZERO
        } else {
            self.schedule.delta_t()
        }
    }

    /// Returns the amount of time passed in the simulation,
    /// as a restricted floating-point number of seconds.
    ///
    /// Note that this value is zero if [`Tick::paused()`]. Beware dividing by zero.
    pub fn delta_t_ps64(self) -> PositiveSign<f64> {
        // We could probably avoid the clamping and do an unchecked construction,
        // but [`Duration::as_secs_f64()`] doesn’t specifically promise it won’t return
        // negative zero.
        PositiveSign::<f64>::new_clamped(self.delta_t_duration().as_secs_f64())
    }

    /// Returns the amount of time passed in the simulation,
    /// as a floating-point number of seconds.
    ///
    /// Note that this value is zero if [`Tick::paused()`]. Beware dividing by zero.
    pub fn delta_t_f64(self) -> f64 {
        self.delta_t_ps64().into_inner()
    }

    /// Returns the phase of the originating clock *before* this tick happens.
    ///
    /// For normal ticks, after this tick happens, the phase is this value plus 1, wrapped.
    /// For [paused ticks][fn@Tick::paused],
    /// the clock phase does not change and this value is equal to
    /// [`Tick::next_phase()`].
    pub fn prev_phase(self) -> Phase {
        self.prev_phase
    }

    /// Returns the phase of the originating clock *after* this tick happens.
    ///
    /// For normal ticks, before this tick happens, the phase is this value minus 1, wrapped.
    /// For [paused ticks][fn@Tick::paused],
    /// the clock phase does not change and this value is equal to
    /// [`Tick::prev_phase()`].
    pub fn next_phase(self) -> Phase {
        (self.prev_phase + u16::from(!self.paused)) % self.schedule.divisor
    }

    /// Set the paused flag. See [`Tick::paused()`] for more information.
    #[must_use]
    pub fn pause(self) -> Self {
        Self {
            paused: true,
            ..self
        }
    }

    /// Returns the "paused" state of this Tick.
    /// If true, then step operations do not perform any changes that reflect simulated time
    /// passing, and are instead responsible for updating derived state that must change due
    /// to other mutations taking place outside of simulated time, so that:
    ///
    /// * Editing the world while time is paused works as expected.
    /// * Multiple rendered frames can be produced in between simulation steps,
    ///   taking into account the effects of input such as mouselook affecting the camera.
    //---
    // Internal note: Some ECS systems are not executed at all when paused.
    pub fn paused(&self) -> bool {
        self.paused
    }
}

// -------------------------------------------------------------------------------------------------

/// Specifies which [`Tick`]s a repeating event occurs on.
#[derive(Clone, Copy, Debug, Eq, Hash, PartialEq)]
#[cfg_attr(feature = "arbitrary", derive(arbitrary::Arbitrary))]
pub struct Recurrence {
    period: NonZeroU16,
    // TODO: add a relative-phase field. Or, consider replacing `period` with a bitmask
    // covering all ticks (if we restrict the max divisor to a size for which that is sane).
}

impl Recurrence {
    /// Repeats every tick.
    pub const EVERY_TICK: Self = Self {
        period: NonZeroU16::MIN,
    };

    /// Creates a schedule which specifies an event occurring every `period` ticks,
    /// starting with the tick from phase 0 to phase 1.
    ///
    /// The `period` should be divisible by the universe’s [`TickSchedule`]’s divisor.
    /// If it is not, then schedule will have uneven periods.
    /// If it is zero, it will be replaced with 1.
    pub fn from_period(period: NonZeroU16) -> Self {
        Recurrence { period }
    }

    /// Returns whether this schedule specifies that the event should occur during the given `tick`.
    pub fn contains(self, tick: Tick) -> bool {
        tick.prev_phase().is_multiple_of(self.period.get())
    }

    /// If this schedule is of the form “every N ticks”, return N.
    #[expect(clippy::unnecessary_wraps, reason = "the None cases don't exist yet")]
    pub fn to_period(self) -> Option<NonZeroU16> {
        Some(self.period)
    }
}

// -------------------------------------------------------------------------------------------------

/// Defines how time passes in a [`Universe`].
///
/// Specifically, it defines a base real-time duration (for example, it could be 1 second),
/// and a divisor with which to subdivide this duration into individual [`Tick`]s.
///
/// The significance of the base duration is that events which proceed on regular global
/// intervals less frequent than every tick (e.g. some interaction between blocks) are
/// required to proceed at a rate which the base duration is a multiple of. For example,
/// if the base duration is 1 second and the divisor is 60, then "every 10 ticks, or 6
/// times per second" is a valid schedule, but "every 45 ticks, or 3/4 of a second" is not.
///
/// This design provides the following properties:
///
/// * Simulation systems with different [`Recurrence`]s will proceed in simple ratios to each
///   other.
/// * The only information which needs to be persistently stored is the _phase_ of the
///   clock — that is, how many ticks have elapsed since the last whole base duration.
#[derive(Clone, Copy, Eq, Hash, PartialEq)]
pub struct TickSchedule {
    base_duration: Duration,
    divisor: NonZeroU16,
}

impl TickSchedule {
    /// Construct a [`TickSchedule`] which specifies `divisor` ticks per second.
    ///
    /// # Panics
    ///
    /// Panics if `divisor` is zero.
    pub const fn per_second(divisor: u16) -> Self {
        Self {
            base_duration: Duration::from_secs(1),
            divisor: match NonZeroU16::new(divisor) {
                Some(x) => x,
                None => panic!("divisor must be nonzero"),
            },
        }
    }

    /// Returns the length of a [`Tick`] in this schedule.
    pub fn delta_t(&self) -> Duration {
        self.base_duration / u32::from(self.divisor.get())
    }
}

impl fmt::Debug for TickSchedule {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let TickSchedule {
            base_duration,
            divisor,
        } = *self;
        write!(f, "TickSchedule({base_duration:?} / {divisor})")
    }
}

// -------------------------------------------------------------------------------------------------

/// Defines the passage of time in a [`Universe`].
///
/// See [`TickSchedule`] for details on what is possible and why.
///
/// ---
///
/// TODO: Should `paused` be part of the clock's state?
#[derive(Clone, Copy, Eq, Hash, PartialEq, ecs::Resource)]
pub struct Clock {
    schedule: TickSchedule,

    /// Specifies how the current instant relates to the schedule.
    ///
    /// * It should always be the case that `phase < schedule.divisor`.
    /// * The initial phase, such as for a universe that has just been been created but
    ///   not yet stepped, is `0`.
    phase: Phase,
}

impl Clock {
    /// Creates a new [`Clock`] with the given state.
    ///
    /// If the `phase` is out of range, it is reduced modulo `schedule.divisor`.
    pub const fn new(schedule: TickSchedule, phase: Phase) -> Self {
        Self {
            schedule,
            phase: phase % schedule.divisor.get(),
        }
    }

    /// Returns the schedule which this clock obeys.
    pub fn schedule(&self) -> TickSchedule {
        self.schedule
    }

    /// If `paused` is false, advances this clock to the next instant (as defined by
    /// the schedule) and returns the [`Tick`] defining the transition between those
    /// instants.
    ///
    /// If `paused` is true, returns a paused [`Tick`] for the current instant.
    /// See [`Tick::paused`] for information on the meaning of pausing.
    pub fn advance(&mut self, paused: bool) -> Tick {
        let tick = self.next_tick(paused);
        if !paused {
            self.phase = tick.next_phase();
        }
        tick
    }

    /// Returns the current phase of the clock.
    ///
    /// The phase is a value which is incremented once per tick, and wraps around to 0
    /// at a value determined by [`self.schedule()`][Self::schedule].
    /// It is also available through [`Tick::prev_phase()`] and [`Tick::next_phase()`].
    pub fn phase(&self) -> Phase {
        self.phase
    }

    /// Returns the tick that will happen the next time [`Self::advance()`] is called,
    /// if the schedule is not changed before then.
    pub fn next_tick(&self, paused: bool) -> Tick {
        let mut tick = Tick::new(self.schedule, self.phase);

        if paused {
            tick = tick.pause();
        }

        tick
    }
}

impl fmt::Debug for Clock {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let Clock {
            schedule:
                TickSchedule {
                    base_duration,
                    divisor,
                },
            phase,
        } = *self;
        write!(f, "Clock({phase}/{divisor} of {base_duration:?})")
    }
}

// -------------------------------------------------------------------------------------------------

/// [`ScheduleLabel`]s relating to time passing in a [`Universe`].
///
/// TODO(ecs): We are probably using `ScheduleLabel`s for some things that should actually be
/// `SystemSet`s to allow more parallelism.
pub(crate) mod schedule {
    #[cfg(doc)]
    use crate::universe::Universe;
    use bevy_ecs::schedule::ScheduleLabel;

    /// Schedule label for systems executed before any of the actual simulation logic.
    ///
    /// This is intended for use strictly by [`Universe`] internal bookkeeping.
    // TODO: So move it to the universe module...?
    #[derive(Clone, Copy, Debug, Eq, Hash, PartialEq, ScheduleLabel)]
    pub(crate) struct BeforeStepReset;

    /// Schedule label for systems executed multiple times during a step to apply idempotent
    /// updates to derived data that has no direct effects, such as block evaluations.
    #[derive(Clone, Copy, Debug, Eq, Hash, PartialEq, ScheduleLabel)]
    pub(crate) struct Synchronize;

    /// Schedule label for systems executed immediately before [`Step`].
    ///
    /// Use this schedule to collect information about the current state
    /// and synchronize with any edits that happened outside of stepping.
    #[derive(Clone, Copy, Debug, Eq, Hash, PartialEq, ScheduleLabel)]
    pub struct BeforeStep;

    /// Most simulation logic goes here.
    ///
    /// If time is paused, this is not called, but [`BeforeStep`] and [`AfterStep`] still are.
    #[derive(Clone, Copy, Debug, Eq, Hash, PartialEq, ScheduleLabel)]
    pub struct Step;

    /// Executed immediately after [`Step`].
    #[derive(Clone, Copy, Debug, Eq, Hash, PartialEq, ScheduleLabel)]
    pub struct AfterStep;

    // TODO(ecs): not used yet
    // /// Schedule label for systems executed after all of the actual simulation logic.
    // ///
    // /// This is intended for use strictly by [`Universe`] internal bookkeeping.
    // #[derive(Clone, Copy, Debug, Eq, Hash, PartialEq, ScheduleLabel)]
    // pub(crate) struct AfterStepReset;

    /// Schedule label for systems executed at the beginning of
    /// [`Universe::compute_outside_step()`].
    #[derive(Clone, Copy, Debug, Eq, Hash, PartialEq, ScheduleLabel)]
    pub(crate) struct BeforeComputeReset;

    /// Schedule label for systems executed at the beginning of
    /// [`Universe::compute_outside_step()`].
    #[derive(Clone, Copy, Debug, Eq, Hash, PartialEq, ScheduleLabel)]
    pub(crate) struct Compute;
}

// -------------------------------------------------------------------------------------------------

/// A sub-tick time offset, used for interpolation to render frames synchronized to the display
/// refresh rate rather than the step rate.
#[derive(Clone, Copy, Debug, PartialEq)]
pub struct RenderOffset {
    /// Interpolation coefficient from 0 (before most recent step) to 1 (after most recent step).
    ///
    /// Design note: `f64` precision is massive overkill for the task,
    /// but we always use it with `f64` arithmetic, so there is little point in making it smaller.
    alpha: f64,
}

impl RenderOffset {
    /// Offset of zero, or “now”.
    ///
    /// This designates the most recent available state.
    pub const LATEST: Self = Self { alpha: 0.0 };

    /// Construct a [`RenderOffset`] value.
    ///
    /// * `schedule` should be the [`Clock::schedule()`] of the [`Universe::clock()`] of
    ///   the universe to be rendered.
    /// * `accumulated_step_time` should be the amount of real time that has passed that
    ///   has *not yet* been accounted for by performing a [`Universe::step()`].
    ///   It should be no more than one step period, and will be clamped otherwise.
    ///
    pub fn new(schedule: &TickSchedule, accumulated_step_time: Duration) -> Self {
        let accumulated_step_time = accumulated_step_time.as_secs_f64();
        let tick_dt = schedule.delta_t().as_secs_f64();
        let alpha = (accumulated_step_time / tick_dt).clamp(0.0, 1.0);

        Self { alpha }
    }

    pub(crate) const fn get_alpha(self) -> f64 {
        self.alpha
    }
}

impl Default for RenderOffset {
    fn default() -> Self {
        Self::LATEST
    }
}

// -------------------------------------------------------------------------------------------------

#[cfg(test)]
mod tests {
    use super::*;
    use alloc::format;
    use alloc::vec::Vec;

    #[cfg(fmt_debug = "full")]
    #[test]
    fn clock_debug() {
        let mut clock = Clock::new(TickSchedule::per_second(25), 0);
        assert_eq!(format!("{clock:?}"), "Clock(0/25 of 1s)");
        clock.advance(false);
        assert_eq!(format!("{clock:?}"), "Clock(1/25 of 1s)");
    }

    #[test]
    fn clock_phase_advance() {
        let mut clock = Clock::new(TickSchedule::per_second(3), 0);
        assert_eq!(
            Vec::from_fn(10, |_| {
                let tick = clock.advance(false);
                (tick.prev_phase(), tick.next_phase(), clock.phase())
            }),
            [
                (0, 1, 1),
                (1, 2, 2),
                (2, 0, 0),
                (0, 1, 1),
                (1, 2, 2),
                (2, 0, 0),
                (0, 1, 1),
                (1, 2, 2),
                (2, 0, 0),
                (0, 1, 1)
            ],
        );
    }

    #[test]
    fn tick_schedule_duration() {
        let schedule = TickSchedule::per_second(60);
        assert_eq!(schedule.delta_t(), Duration::from_nanos(1_000_000_000 / 60));
    }

    #[test]
    fn tick_paused_does_not_advance() {
        let phase = 1;
        let mut clock = Clock::new(TickSchedule::per_second(4), phase);
        assert_eq!(clock.phase(), phase);

        let tick = clock.advance(true);

        assert_eq!(
            (
                tick.paused(),
                tick.prev_phase(),
                tick.next_phase(),
                clock.phase(),
                tick.delta_t_f64(),
            ),
            (true, phase, phase, phase, 0.0),
        );
    }

    #[test]
    fn schedule_evaluation() {
        let mut clock = Clock::new(TickSchedule::per_second(8), 0);
        let schedule = Recurrence::from_period(NonZeroU16::new(4).unwrap());
        assert_eq!(
            Vec::from_fn(16, |_| {
                let tick = clock.advance(false);
                schedule.contains(tick)
            }),
            [
                true, false, false, false, //
                true, false, false, false, //
                true, false, false, false, //
                true, false, false, false
            ]
        )
    }
}
