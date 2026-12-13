//! [`Universe`], the top-level game-world container.

use alloc::boxed::Box;
use alloc::format;
use alloc::sync::Arc;
use alloc::vec::Vec;
use core::any::Any;
use core::fmt;

use bevy_ecs::entity::Entity;
use bevy_ecs::prelude as ecs;
use bevy_ecs::query::QueryData;
use bevy_ecs::world::FromWorld as _;
use descriptive_unwrap::{OptionExt as _, ResultExt as _};
use manyfmt::Fmt;

use crate::block::{self, BlockDefStepInfo};
use crate::character::{self, Character};
use crate::physics::{self, BodyStepInfo};
use crate::save::WhenceUniverse;
use crate::space::{self, LightUpdatesInfo, Space, SpaceStepInfo};
use crate::time;
use crate::transaction::{ExecuteError, Transactional};
use crate::util::{ConciseDebug, Refmt as _, ShowStatus, StatusText};

#[cfg(feature = "rerun")]
use crate::rerun_glue as rg;

// -------------------------------------------------------------------------------------------------

// Note: Most things in `members` are either an impl, private, or intentionally public-in-private.
// Therefore, no glob reexport.
mod members;
pub(crate) use members::*;
#[allow(
    clippy::module_name_repetitions,
    reason = "TODO: rename UniverseMember to Member or something"
)]
pub use members::{AnyHandle, AnyStrongHandle, Type, UniverseMember};

mod builtin;
pub use builtin::{Builtin, UnknownBuiltin};

mod ecs_details;
use ecs_details::NameMap;
pub use ecs_details::PubliclyMutableComponent;
pub(crate) use ecs_details::{
    ComputeInput, CurrentCompute, CurrentStep, InfoCollector, Membership, OutsideStepInfoCollector,
    QueryStateBundle, StepInput, step_is_not_paused,
};

mod ephemeral;
pub use ephemeral::EphemeralOpaque;

mod gc;

mod universe_txn;
pub use universe_txn::*;

mod handle;
pub use handle::*;

mod handle_set;
#[doc(hidden)]
#[allow(clippy::module_name_repetitions, reason = "false positive")]
pub use handle_set::{HandleSet, PartialUniverse};

pub(crate) mod tl;

mod id;
#[expect(clippy::module_name_repetitions)] // TODO: consider renaming to Id
pub use id::UniverseId;

mod name;
pub use name::Name;

mod ticket;
pub(crate) use ticket::QueryBlockDataSources;
pub use ticket::{ReadTicket, ReadTicketError};

mod visit;
pub use visit::*;

#[cfg(test)]
mod tests;

// -------------------------------------------------------------------------------------------------

/// A collection of named objects which can refer to each other via [`Handle`],
/// and which are simulated at the same time steps.
///
/// A [`Universe`] consists of:
///
/// * _members_ of [various types], which may be identified using [`Name`]s or [`Handle`]s.
/// * A [`time::Clock`] defining how time is considered to pass in it.
/// * A [`WhenceUniverse`] defining where its data is persisted, if anywhere.
/// * A [`UniverseId`] unique within this process.
///
/// [`Universe`] is a quite large data structure, so it may be desirable to keep it in a
/// [`Box`], especially when being passed through `async` blocks.
/// Constructors of [`Universe`] always return it in a [`Box`].
///
/// # Reading
///
/// To examine the current contents of a universe, obtain [`Handle`]s using
/// [`get()`][Self::get] or one of the iteration methods, then call [`Handle::read()`]
/// while passing [`universe.read_ticket()`][Self::read_ticket].
///
/// The universe cannot be mutated while a read ticket exists;
/// this is statically enforced using lifetimes.
/// Other varieties of [`ReadTicket`] exist for special circumstances;
/// see its documentation for details.
///
/// # Mutation
///
/// Call [`step()`][Self::step] to advance simulated time in the universe.
/// Other, explicit changes may be made through several means:
///
/// * [`insert()`][Self::insert] and [`insert_anonymous()`][Self::insert_anonymous]
///   add new members to the universe.
/// * Executing [`UniverseTransaction`]s,
///   or other transactions through [`execute_1()`][Self::execute_1],
///   allows making various changes.
/// * [`mutate_space()`][Self::mutate_space] can be used for detailed modifications to a [`Space`]
///   for which transactions are unsuitable.
/// * Global properties of the universe may be modified using setters such as
///   [`set_clock()`][Self::set_clock].
///
/// [various types]: UniverseMember
///
#[doc = include_str!("save/serde-warning.md")]
#[non_structural_derive::non_structural_derive(Send, Sync, Unpin)]
pub struct Universe {
    /// ECS storage for most of the data of the universe.
    ///
    /// **Caution:** If any mutation is performed that might have added an archetype,
    /// you must call [`Universe::update_archetypes()`].
    world: ecs::World,

    /// [`QueryState`]s derived from `world` that we use manually and therefore need to keep fresh.
    queries: Queries,

    id: UniverseId,

    /// Where the contents of `self` came from, and where they might be able to be written
    /// back to.
    ///
    /// For universes created by [`Universe::new()`], this is equal to `Arc::new(())`.
    pub whence: Arc<dyn WhenceUniverse>,

    /// Number of [`step()`]s which have occurred since this [`Universe`] was created.
    ///
    /// Note that this value is not serialized; thus, it is reset whenever “a saved game
    /// is loaded”. It should only be used for diagnostics or other non-persistent state.
    ///
    /// When a step is in progress, this is updated before stepping any members.
    ///
    /// TODO: This is not *currently* used for anything and should be removed if it never
    /// is. Its current reason to exist is for some not-yet-merged diagnostic logging.
    /// It may also serve a purpose when I refine the notion of simulation tick rate.
    ///
    /// [`step()`]: Universe::step
    session_step_time: u64,

    spaces_with_work: usize,

    #[cfg(feature = "rerun")]
    rerun_time_destination: crate::rerun_glue::Destination,
}

#[derive(ecs::FromWorld)]
#[macro_rules_attribute::derive(ecs_details::derive_manual_query_bundle!)]
struct Queries {
    all_members_query: ecs::QueryState<(Entity, &'static Membership)>,
    read_members: MemberReadQueryStates,
}

impl Universe {
    /// Constructs an empty [`Universe`].
    ///
    /// [`Universe`] is a very large struct, and it is often manipulated by `async fn`s; therefore,
    /// to avoid surprisingly large stack frame or future sizes, and needless memory copies, it is
    /// returned in a [`Box`]. Feel free to unbox it if appropriate.
    pub fn new() -> Box<Self> {
        let empty_box = Box::new_uninit();
        let id = UniverseId::new();

        let mut world = bevy_ecs::world::World::new();

        // Configure the World state.
        {
            // Register various components and resources which are *not* visible state of the
            // universe, but have data derived from others or are used temporarily.
            world.init_resource::<ecs::Schedules>();
            world.init_resource::<NameMap>();
            world.init_resource::<CurrentStep>();
            world.init_resource::<CurrentCompute>();
            world.register_component::<Membership>();
            Self::register_all_member_components(&mut world);
            InfoCollector::<BlockDefStepInfo>::register(&mut world);
            InfoCollector::<BodyStepInfo>::register(&mut world);

            // Register things that are user-visible state of the universe.
            // When new such resources are added, also mention them in the type documentation when
            // they aren’t just implementation details.
            world.insert_resource(time::Clock::new(time::TickSchedule::per_second(60), 0));
            world.insert_resource(id);

            // Add systems.
            gc::add_gc(&mut world);
            block::add_block_def_systems(&mut world);
            character::add_main_systems(&mut world);
            character::add_eye_systems(&mut world);
            physics::step::add_systems(&mut world);
            space::step::add_space_systems(&mut world);

            // Configure schedules to insist on no ambiguity.
            // This applies only to *existing* schedules, so must be done last.
            world.resource_mut::<ecs::Schedules>().configure_schedules(
                bevy_ecs::schedule::ScheduleBuildSettings {
                    ambiguity_detection: bevy_ecs::schedule::LogLevel::Error,
                    ..Default::default()
                },
            );
        }

        Box::write(
            empty_box,
            Universe {
                queries: Queries::from_world(&mut world),

                world,
                id,
                whence: Arc::new(()),
                session_step_time: 0,
                spaces_with_work: 0,
                #[cfg(feature = "rerun")]
                rerun_time_destination: Default::default(),
            },
        )
    }

    /// Translates a name for an object of type `T` into a [`Handle`] for it.
    ///
    /// Returns [`None`] if no object exists for the name or if its type is not `T`.
    //---
    // TODO: consider changing this to return a `Result` — but we need a suitable error type;
    // `TypeError` can’t handle “missing”.
    pub fn get<T>(&self, name: &Name) -> Option<Handle<T>>
    where
        T: UniverseMember,
    {
        self.get_any(name)?.try_into().ok()
    }

    /// Returns a [`Handle`] for the object in this universe with the given name,
    /// regardless of its type, or [`None`] if there is none.
    ///
    /// This is a dynamically-typed version of [`Universe::get()`].
    pub fn get_any(&self, name: &Name) -> Option<&dyn ErasedHandle> {
        ecs_details::get_handle_by_name(&self.world, name)
    }

    /// Returns the character named `"character"`.
    /// This is currently assumed to be the “player character” for this universe.
    ///
    /// TODO: this is a temporary shortcut to be replaced with something with more nuance.
    pub fn get_default_character(&self) -> Option<Handle<Character>> {
        self.get(&"character".into())
    }

    /// Returns a unique identifier for this particular [`Universe`] (within this memory space).
    ///
    /// It may be used to determine whether a given [`Handle`] belongs to this universe or not.
    pub fn universe_id(&self) -> UniverseId {
        self.id
    }

    /// Returns a [`ReadTicket`] that may be used for reading the members of this universe.
    #[track_caller]
    pub fn read_ticket(&self) -> ReadTicket<'_> {
        ReadTicket::from_universe(self)
    }

    /// Execute the given transaction on the given handle's referent.
    ///
    /// This equivalent to, but more efficient than, creating a single-member
    /// [`UniverseTransaction`],
    ///
    /// # Errors
    ///
    /// Returns an error if
    /// * the transaction's preconditions are not met,
    /// * the transaction encountered an internal error,
    /// * the handle is deleted, not yet inserted, or belongs to the wrong universe.
    #[inline(never)]
    #[expect(private_bounds, reason = "TransactionOnEcs is internal")]
    pub fn execute_1<T>(
        &mut self,
        handle: &Handle<T>,
        transaction: <T as Transactional>::Transaction,
    ) -> Result<(), ExecuteError<<T as Transactional>::Transaction>>
    where
        T::Transaction: TransactionOnEcs,
        T: UniverseMember + Transactional,
    {
        let check =
            check_transaction_in_universe(self.read_ticket(), &self.world, handle, &transaction)?;
        let result = commit_transaction_in_universe(&mut self.world, handle, transaction, check)
            .map_err(ExecuteError::Commit);
        self.update_archetypes();
        result
    }

    /// Advance time for the contents of the universe.
    ///
    /// Time proceeds forward by one period of the universe’s [`Clock`][time::Clock], or zero if
    /// `paused` is true. Paused steps are useful when the universe has been mutated by outside
    /// input, such as character control or editors, to update state derived from those changes,
    /// such as block evaluations.
    ///
    /// You should typically also call [`Universe::compute_outside_step()`] afterward.
    /// If you do not, light data will not be updated.
    #[expect(clippy::missing_panics_doc, reason = "all panics are bugs")]
    pub fn step(&mut self, paused: bool) -> UniverseStepInfo {
        #![expect(clippy::unwrap_used, reason = "TODO")]

        let start_time = time::Instant::now();

        self.world.run_schedule(time::schedule::BeforeStepReset);

        let tick = self.world.resource_mut::<time::Clock>().advance(paused);
        let step_input = StepInput { tick };
        self.world.resource_mut::<CurrentStep>().0 = Some(step_input.clone());

        self.log_rerun_time();

        gc::gc_if_requested(&mut self.world);

        if !tick.paused() {
            self.session_step_time += 1;
        }

        // --- End of setup; now advance time for our contents. ---

        // We run Synchronize between each overall stage of stepping.
        // TODO: Rethink exactly how much of this is needed.
        self.world.run_schedule(time::schedule::Synchronize);

        self.world.run_schedule(time::schedule::BeforeStep);

        // Synchronize in case BeforeStep did anything.
        self.world.run_schedule(time::schedule::Synchronize);

        if !tick.paused() {
            self.world.run_schedule(time::schedule::Step);
        }

        self.world.run_schedule(time::schedule::Synchronize);

        self.world.run_schedule(time::schedule::AfterStep);

        self.world.run_schedule(time::schedule::Synchronize);

        // Update archetypes so read-only queries performed after this step are not stale.
        self.update_archetypes();

        // Post-step state cleanup
        self.world.resource_mut::<CurrentStep>().0 = None;
        //self.world.run_schedule(time::schedule::AfterStepReset); // TODO(ecs): move cleanup from this function into the schedule

        // Gather info
        let computation_time = time::Instant::now().saturating_duration_since(start_time);
        let space_step =
            self.world.run_system_cached(space::step::collect_space_step_info).unwrap();
        self.spaces_with_work = space_step.light.active_spaces;
        UniverseStepInfo {
            computation_time,
            active_members: self.spaces_with_work, // TODO: incomplete
            total_members: space_step.light.total_spaces, // TODO: incomplete
            block_def_step: self
                .world
                .resource_mut::<InfoCollector<BlockDefStepInfo>>()
                .finish_collection(),
            body_step: self.world.resource_mut::<InfoCollector<BodyStepInfo>>().finish_collection(),
            space_step,
        }
    }

    /// Execute computations that are not a strictly required part of [`Universe::step()`].
    ///
    /// `deadline` controls approximately how much time will be spent computing.
    /// It should be set so as to avoid missing outside deadlines such as rendering the next
    /// frame. Simulations not synchronized with real time may use [`time::Deadline::Whenever`].
    pub fn compute_outside_step(&mut self, deadline: time::Deadline) -> ComputeInfo {
        self.world.run_schedule(time::schedule::BeforeComputeReset);

        let compute_input = ComputeInput { deadline };
        self.world.resource_mut::<CurrentCompute>().0 = Some(compute_input.clone());

        // If we would GC, then now’s a good time to do it; step() will also GC but we should
        // take the load off it if we can.
        //
        // The GC is not bounded by the deadline, but if it takes a significant amount of time,
        // we’re out of the intended usage space anyway.
        gc::gc_if_requested(&mut self.world);

        self.world.run_schedule(time::schedule::Compute);

        let light = self
            .world
            .resource_mut::<OutsideStepInfoCollector<LightUpdatesInfo>>()
            .finish_single_session_collection();
        ComputeInfo { light }
    }

    /// Returns the [`time::Clock`] that is used to advance time when [`step()`](Self::step)
    /// is called.
    pub fn clock(&self) -> time::Clock {
        *self.world.resource()
    }

    /// Replaces the universe's [`time::Clock`], used by [`step()`](Self::step).
    ///
    /// Use this to control how many steps there are per second, or reset time to a specific value.
    pub fn set_clock(&mut self, clock: time::Clock) {
        self.world.insert_resource(clock);
    }

    /// Inserts a new object without giving it a specific name, and returns
    /// a handle to it.
    ///
    /// Anonymous members are subject to garbage collection on the next [`Universe::step()`]
    /// or [`Universe::compute_outside_step()`];
    /// the returned handle should be used or converted to a [`StrongHandle`] before then.
    //---
    // TODO: This should logically return `StrongHandle`, but that may be too disruptive.
    // For now, we live with "do something with this handle before the next step".
    #[expect(clippy::missing_panics_doc, reason = "all panics are bugs")]
    #[must_use = "the insertion will be garbage-collected if no handle to it is kept"]
    pub fn insert_anonymous<T>(&mut self, value: T) -> Handle<T>
    where
        T: UniverseMember,
    {
        self.insert(Name::Pending, value)
            .expect("shouldn't happen: insert_anonymous failed")
    }

    /// Inserts a new object with a specific name.
    ///
    /// # Errors
    ///
    /// Returns an error if the name is already in use or if `value` contains handles pointing to
    /// a different universe.
    pub fn insert<T>(&mut self, name: Name, value: T) -> Result<Handle<T>, InsertError>
    where
        T: UniverseMember,
    {
        let handle = Handle::new_pending(name);
        MemberBoilerplate::into_any_pending(handle.clone(), Some(Box::new(value)))
            .insert_pending_into_world(&mut self.world)?;

        // We may have created a new archetype.
        self.update_archetypes();

        Ok(handle)
    }

    /// Returns a `Handle` to a member whose referent may or may not be deserialized yet.
    #[cfg(feature = "save")]
    pub(crate) fn get_or_insert_deserializing<T>(
        &mut self,
        name: Name,
    ) -> Result<Handle<T>, DeserializeHandlesError>
    where
        T: UniverseMember,
    {
        match name {
            Name::Specific(_) | Name::Anonym(_) => {
                if let Some(handle) = self.get(&name) {
                    Ok(handle)
                } else {
                    let handle = Handle::new_deserializing(name, self);
                    self.update_archetypes();
                    Ok(handle)
                }
            }
            Name::Builtin(builtin) => Ok(builtin
                .erased_handle()
                .try_into()
                .unwrap_or_else(|error| unreachable!("builtin handle type mismatch: {error}"))),

            Name::Pending => Err(DeserializeHandlesError {
                name,
                kind: DeserializeHandlesErrorKind::InvalidName,
            }),
        }
    }

    /// As `insert()`, but for assigning values to names that _might_ have gotten
    /// [`Self::get_or_insert_deserializing()`] called on them.
    #[cfg(feature = "save")]
    pub(crate) fn insert_deserialized<T>(
        &mut self,
        name: Name,
        value: Box<T>,
    ) -> Result<(), DeserializeHandlesError>
    where
        T: UniverseMember,
    {
        self.get_or_insert_deserializing(name.clone())?
            .insert_deserialized_value(self, value)
            .map_err(|()| DeserializeHandlesError {
                name,
                kind: DeserializeHandlesErrorKind::MultipleValues,
            })?;
        self.update_archetypes();
        Ok(())
    }

    /// Iterate over all of the objects of type `T`.
    /// Note that this includes anonymous objects.
    ///
    /// ```
    /// use all_is_cubes::block::{Block, BlockDef};
    /// use all_is_cubes::content::make_some_blocks;
    /// use all_is_cubes::universe::{Name, Universe, Handle};
    ///
    /// let mut universe = Universe::new();
    /// let [block_1, block_2] = make_some_blocks();
    /// universe.insert(Name::from("b1"), BlockDef::new(universe.read_ticket(), block_1.clone()));
    /// universe.insert(Name::from("b2"), BlockDef::new(universe.read_ticket(), block_2.clone()));
    ///
    /// let mut found_blocks = universe.iter_by_type()
    ///     .map(|(name, value): (Name, Handle<BlockDef>)| {
    ///         (name, value.read(universe.read_ticket()).unwrap().block().clone())
    ///     })
    ///     .collect::<Vec<_>>();
    /// found_blocks.sort_by_key(|(name, _)| name.to_string());
    /// assert_eq!(
    ///     found_blocks,
    ///     [Name::from("b1"), Name::from("b2")].into_iter()
    ///         .zip([block_1, block_2])
    ///         .collect::<Vec<_>>(),
    /// );
    /// ```
    pub fn iter_by_type<T>(&self) -> impl Iterator<Item = (Name, Handle<T>)>
    where
        T: UniverseMember,
    {
        // TODO(ecs): it would be more efficient to have a query per type instead of filtering.
        self.queries.all_members_query.iter_manual(&self.world).filter_map(
            |(_entity, membership)| {
                Some((
                    membership.name.clone(),
                    membership.handle.downcast_ref::<T>().ok()?.clone(),
                ))
            },
        )
    }

    /// Perform garbage collection: delete all anonymous members which have no handles to them.
    ///
    /// This may happen at any time during operations of the universe; calling this method
    /// merely ensures that it happens now and not earlier.
    pub fn gc(&mut self) {
        self.world.run_schedule(gc::Gc);
        self.update_archetypes();
    }

    /// Validate handles in a universe after deserializing it.
    ///
    /// If this finds a handle which was used but not defined, deserialization will fail.
    #[cfg(feature = "save")]
    pub(crate) fn validate_deserialized_members(&mut self) -> Result<(), DeserializeHandlesError> {
        self.world
            .run_system_cached(ecs_details::validate_deserialized_members_system)
            .err_is_unreachable()
    }

    /// Unchecked access to the ECS world.
    #[cfg(test)]
    pub(crate) fn ecs(&self) -> &ecs::World {
        &self.world
    }

    /// Unchecked access to the ECS world.
    #[cfg(test)]
    pub(crate) fn ecs_mut(&mut self) -> &mut ecs::World {
        &mut self.world
    }

    /// An escape hatch from the [`Transaction`] and [`Handle`] system: allows mutating components
    /// directly, if they permit this type of access.
    #[doc(hidden)]
    #[inline(never)]
    pub fn mutate_component<C, T, Out>(
        &mut self,
        handle: &Handle<T>,
        function: impl FnOnce(&mut C) -> Out,
    ) -> Result<Out, HandleError>
    where
        C: PubliclyMutableComponent<T> + ecs::Component<Mutability = bevy_ecs::component::Mutable>,
        T: UniverseMember,
    {
        let entity = handle.as_entity(self.id)?;
        if let Some(component_mut) = self.world.get_mut::<C>(entity).map(ecs::Mut::into_inner) {
            Ok(function(component_mut))
        } else {
            // This should never happen even with concurrent access, because as_entity() checks
            // all cases that would lead to the entity being absent.
            panic!(
                "{handle:?}.as_entity() succeeded but entity {entity:?} or component is missing"
            );
        }
    }

    /// Obtain a [`space::Mutation`] to modify a [`Space`].
    ///
    /// This is useful for efficient bulk mutations and to call operations that cannot be expressed
    /// as transactions, such as [`space::Mutation::fast_evaluate_light()`].
    ///
    /// # Errors
    ///
    /// Returns an error if the given [`Handle`] does not belong to this universe.
    #[inline(never)]
    pub fn mutate_space<Out: 'static>(
        &mut self,
        handle: &Handle<Space>,
        function: impl FnOnce(&mut space::Mutation<'_, '_>) -> Out,
    ) -> Result<Out, HandleError> {
        #![expect(clippy::missing_panics_doc)]

        // Wrap the `FnOnce` to make it a `FnMut` without output, for dynamic dispatch.
        let mut output: Option<Out> = None;
        let mut function_in: Option<_> = Some(function);
        let mut function_shim =
            |
                query_data: <
                    <space::SpaceTransaction as TransactionOnEcs>::WriteQueryData as QueryData
                >::Item<'_, '_>
            | {
            output = Some(space::Mutation::with_write_query(
                // TODO(ecs): provide non-stub ticket
                ReadTicket::stub(),
                query_data,
                function_in.take().expect("only one function execution"),
            ));
        };

        self.world
            .run_system_cached_with(
                ecs_details::mutate_member_system,
                (handle, &mut function_shim),
            )
            .err_is_unreachable()?;

        self.update_archetypes();
        Ok(output.expect("function output saved"))
    }

    /// Update stored queries to ensure they account for new archetypes.
    ///
    /// This is called by [`Universe::step()`], and also each `&mut self` method that can mutate the
    /// [`ecs::World`] in a way that could possibly add new archetypes (and which isn’t only called
    /// by another method that does the same).
    fn update_archetypes(&mut self) {
        self.queries.update_archetypes(&self.world);
    }

    /// Activate logging this universe's system execution state to a Rerun stream.
    #[cfg(feature = "rerun")]
    pub fn log_ecs_perf_to_rerun(&mut self, destination: rg::Destination) {
        self.world.insert_resource(rg::SystemTimingLogger(destination));
    }

    /// Activate logging this universe's time to a Rerun stream.
    #[cfg(feature = "rerun")]
    pub fn log_time_to_rerun(&mut self, destination: rg::RootDestination) {
        self.rerun_time_destination = rg::Destination {
            stream: destination.stream,
            path: rg::entity_path![],
        };

        // Write current timepoint
        self.log_rerun_time();
    }

    /// Activate logging some member's actions to a Rerun stream.
    ///
    /// What exact information this means depends on the specific member type.
    ///
    /// # Errors
    ///
    /// Returns an error if the given [`Handle`] does not belong to this universe.
    #[cfg(feature = "rerun")]
    pub fn log_member_to_rerun<T: UniverseMember>(
        &mut self,
        handle: &Handle<T>,
        destination: crate::rerun_glue::Destination,
    ) -> Result<(), HandleError> {
        self.world.entity_mut(handle.as_entity(self.id)?).insert(destination);
        self.update_archetypes();
        Ok(())
    }

    #[allow(clippy::unused_self)]
    #[mutants::skip]
    fn log_rerun_time(&self) {
        #[cfg(feature = "rerun")]
        #[expect(clippy::cast_possible_wrap)]
        self.rerun_time_destination
            .stream
            .set_time_sequence("session_step_time", self.session_step_time as i64);
    }
}

impl fmt::Debug for Universe {
    fn fmt(&self, fmt: &mut fmt::Formatter<'_>) -> fmt::Result {
        let Self {
            world,
            queries: _,
            id: _,
            whence,
            session_step_time,
            spaces_with_work,
            #[cfg(feature = "rerun")]
                rerun_time_destination: _,
        } = self;

        let mut ds = fmt.debug_struct("Universe");

        if {
            let whence: &dyn WhenceUniverse = &**whence;
            <dyn Any>::downcast_ref::<()>(whence)
        }
        .is_none()
        {
            ds.field("whence", &whence);
        }
        ds.field("clock", &self.clock());
        ds.field("session_step_time", &session_step_time);
        ds.field("spaces_with_work", &spaces_with_work);

        if false {
            // A more “raw” dump of the ECS world which doesn't depend for correctness on
            // queries having been updated, and can see non-"member" entities.
            // TODO(ecs): Decide whether to keep or discard this.
            let raw_entities: Vec<(Option<Name>, Vec<_>)> = world
                .iter_entities()
                .map(|er| {
                    let components = er
                        .archetype()
                        .components()
                        .iter()
                        .map(|&cid| world.components().get_info(cid).none_is_unreachable().name())
                        .collect();
                    let name = er.get::<Membership>().map(|m| m.name.clone());
                    (name, components)
                })
                .collect();
            ds.field("raw_entities", &raw_entities);
        }

        // Print members, sorted by name.
        for (member_name, handle) in self.world.resource::<NameMap>().iter() {
            let type_name = handle.handle_type();
            ds.field(&format!("{member_name}"), &type_name);
        }

        ds.finish_non_exhaustive()
    }
}

/// Same as [`Universe::new()`].
///
/// Implemented for [`Box<Universe>`][Box] rather than [`Universe`]
/// to minimize the frequency of placing [`Universe`], a very large struct, on the stack.
impl Default for Box<Universe> {
    fn default() -> Self {
        Universe::new()
    }
}

// -------------------------------------------------------------------------------------------------

/// Errors resulting from attempting to insert an object in a [`Universe`].
#[derive(Clone, Debug, Eq, Hash, PartialEq)]
#[non_exhaustive]
pub struct InsertError {
    /// The name given for the insertion.
    pub name: Name,
    /// The problem that was detected.
    pub kind: InsertErrorKind,
}

/// Specific problems with attempting to insert an object in a [`Universe`].
/// A component of [`InsertError`].
//---
// TODO(ecs): Many of these errors should be impossible now that there is always exactly one,
// non-clonable, UniverseTransaction that can insert any given handle, but the code that generates
// these errors is not yet in a position to acknowledge that.
#[derive(Clone, Debug, Eq, Hash, PartialEq)]
#[non_exhaustive]
pub enum InsertErrorKind {
    /// An object already exists with the proposed name.
    AlreadyExists,

    /// The proposed name may not be used.
    ///
    /// In particular, a [`Name::Anonym`] may not be inserted explicitly.
    InvalidName,

    /// A value has not been associated with the handle.
    /// This can occur when using [`UniverseTransaction::insert_without_value()`].
    ValueMissing,

    /// The provided value contains handles to a different universe.
    CrossUniverse,
}

impl core::error::Error for InsertError {}

impl fmt::Display for InsertError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let Self { name, kind } = self;
        match kind {
            InsertErrorKind::AlreadyExists => {
                write!(f, "an object already exists with name {name}")
            }
            InsertErrorKind::InvalidName => {
                write!(f, "the name {name} may not be used in an insert operation")
            }
            InsertErrorKind::ValueMissing => write!(f, "value has not been provided for {name}"),
            InsertErrorKind::CrossUniverse => {
                write!(f, "the object {name} contains handles to another universe")
            }
        }
    }
}

// -------------------------------------------------------------------------------------------------

/// Errors occurring when universe members or handles to them are deserialized.
///
/// This error type is not public because, for now, it is only ever type-erased through `serde`
/// errors.
#[cfg(feature = "save")]
#[derive(Clone, Debug, Eq, Hash, PartialEq)]
#[non_exhaustive]
pub(crate) struct DeserializeHandlesError {
    /// The name of the affected member.
    pub name: Name,

    /// The problem that was detected.
    pub kind: DeserializeHandlesErrorKind,
}

/// Details of [`DeserializeHandlesError`].
#[cfg(feature = "save")]
#[derive(Clone, Debug, Eq, Hash, PartialEq)]
#[non_exhaustive]
pub(crate) enum DeserializeHandlesErrorKind {
    /// The proposed name may not be used.
    InvalidName,

    /// The data being deserialized contained multiple definitions for this name.
    MultipleValues,

    /// The data being deserialized contained a handle to this name but no definition.
    MissingValue,
}

#[cfg(feature = "save")]
impl core::error::Error for DeserializeHandlesError {}

#[cfg(feature = "save")]
impl fmt::Display for DeserializeHandlesError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let Self { name, kind } = self;
        match kind {
            DeserializeHandlesErrorKind::InvalidName => {
                write!(f, "the name {name} may not be used in an insert operation")
            }
            DeserializeHandlesErrorKind::MultipleValues => {
                write!(f, "duplicate definition of object {name}")
            }
            DeserializeHandlesErrorKind::MissingValue => {
                write!(f, "data contains a handle to {name} that was not defined")
            }
        }
    }
}

// -------------------------------------------------------------------------------------------------

/// Performance data returned by [`Universe::step()`].
///
/// The exact contents of this structure
/// are unstable; use only `Debug` formatting to examine its contents unless you have
/// a specific need for one of the values.
#[derive(Clone, Debug, Default, PartialEq, derive_more::AddAssign)]
#[non_exhaustive]
#[allow(clippy::module_name_repetitions)] // TODO: consider renaming to StepInfo
pub struct UniverseStepInfo {
    #[doc(hidden)]
    pub computation_time: time::Duration,
    /// Number of members which needed to do something specific.
    pub(crate) active_members: usize,
    /// Number of members which were processed at all.
    pub(crate) total_members: usize,
    pub(crate) block_def_step: BlockDefStepInfo,
    pub(crate) body_step: BodyStepInfo,
    pub(crate) space_step: SpaceStepInfo,
}
impl Fmt<StatusText> for UniverseStepInfo {
    fn fmt(&self, fmt: &mut fmt::Formatter<'_>, fopt: &StatusText) -> fmt::Result {
        let Self {
            computation_time,
            active_members,
            total_members,
            block_def_step,
            body_step,
            space_step,
        } = self;
        writeln!(
            fmt,
            "Step computation: {t} for {active_members} of {total_members}",
            t = computation_time.refmt(&ConciseDebug),
        )?;
        if fopt.show.contains(ShowStatus::BLOCK) {
            writeln!(fmt, "Block defs: {}", block_def_step.refmt(fopt))?;
        }
        if fopt.show.contains(ShowStatus::CHARACTER) {
            writeln!(fmt, "{}", body_step.refmt(fopt))?;
        }
        if fopt.show.contains(ShowStatus::SPACE) {
            writeln!(fmt, "{}", space_step.refmt(fopt))?;
        }
        Ok(())
    }
}

// -------------------------------------------------------------------------------------------------

/// Performance data returned by [`Universe::compute_outside_step()`].
///
/// The exact contents of this structure
/// are unstable; use only `Debug` formatting to examine its contents unless you have
/// a specific need for one of the values.
#[derive(Clone, Debug, Default, PartialEq, derive_more::AddAssign)]
pub struct ComputeInfo {
    pub(crate) light: LightUpdatesInfo,
}
