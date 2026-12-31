use alloc::format;
use alloc::string::ToString;
use alloc::vec::Vec;

use futures_util::FutureExt as _;
use indoc::indoc;

use crate::block::{self, AIR, Block, BlockDef, BlockDefTransaction, Resolution, TickAction};
use crate::character::{Character, CharacterTransaction};
use crate::content::make_some_blocks;
use crate::inv::{InventoryTransaction, Tool};
use crate::math::{GridAab, Rgba};
use crate::op::Operation;
use crate::space::Space;
use crate::time;
use crate::transaction::{self, Transaction};
use crate::universe::{
    self, Builtin, GoneReason, Handle, HandleError, InsertError, InsertErrorKind, Name, ReadTicket,
    Universe, UniverseTransaction, list_handles,
};
use crate::util::{assert_conditional_send_sync, yield_progress_for_testing};

#[test]
fn thread_safety() {
    assert_conditional_send_sync::<Handle<Character>>();
    assert_conditional_send_sync::<Universe>();
}

#[test]
fn universe_debug_empty() {
    assert_eq!(
        format!("{:?}", Universe::new()),
        "Universe { \
            clock: Clock(0/60 of 1s), \
            session_step_time: 0, \
            spaces_with_work: 0, \
            .. \
        }"
    );
    assert_eq!(
        format!("{:#?}", Universe::new()),
        indoc! {"
            Universe {
                clock: Clock(0/60 of 1s),
                session_step_time: 0,
                spaces_with_work: 0,
                ..
            }\
        "}
    );
}

/// Universe does not print contents of members, on the assumption this would be too verbose.
#[test]
fn universe_debug_elements() {
    let mut u = Universe::new();
    u.insert("foo".into(), Space::empty_positive(1, 2, 3)).unwrap();
    let _anon = u.insert_anonymous(BlockDef::new(u.read_ticket(), AIR));
    assert_eq!(
        format!("{u:?}"),
        "Universe { \
            clock: Clock(0/60 of 1s), \
            session_step_time: 0, \
            spaces_with_work: 0, \
            'foo': Space, \
            [anonymous #0]: BlockDef, \
            .. \
        }"
    );
    assert_eq!(
        format!("{u:#?}"),
        indoc! {"
            Universe {
                clock: Clock(0/60 of 1s),
                session_step_time: 0,
                spaces_with_work: 0,
                'foo': Space,
                [anonymous #0]: BlockDef,
                ..
            }\
        "}
    );
}

#[test]
fn universe_default_whence() {
    let u = Universe::new();
    let whence = &u.whence;
    assert_eq!(whence.document_name(), None);
    assert!(!whence.can_load());
    assert!(!whence.can_save());
    assert_eq!(
        whence
            .load(yield_progress_for_testing())
            .now_or_never()
            .unwrap()
            .unwrap_err()
            .to_string(),
        "this universe cannot be reloaded because it has no source"
    );
    assert_eq!(
        whence
            .save(&u, yield_progress_for_testing())
            .now_or_never()
            .unwrap()
            .unwrap_err()
            .to_string(),
        "this universe cannot be saved because a destination has not been specified"
    );
}

#[test]
fn get_any() {
    let mut u = Universe::new();
    u.insert("test_block".into(), BlockDef::new(u.read_ticket(), AIR)).unwrap();
    let sp = u.insert("test_space".into(), Space::empty_positive(1, 1, 1)).unwrap();
    u.insert(
        "test_char".into(),
        Character::spawn_default(u.read_ticket(), sp).unwrap(),
    )
    .unwrap();

    assert!(u.get_any(&"nonexistent".into()).is_none());

    assert_eq!(
        u.get_any(&"test_block".into()).unwrap().handle_type(),
        universe::Type::BlockDef
    );
    assert_eq!(
        u.get_any(&"test_space".into()).unwrap().handle_type(),
        universe::Type::Space
    );
    assert_eq!(
        u.get_any(&"test_char".into()).unwrap().handle_type(),
        universe::Type::Character
    );
}

#[test]
fn get_builtin_handle() {
    let u = Universe::new();
    let name = Name::Builtin(Builtin::Air);
    let expected_handle = Builtin::air();

    assert_eq!(u.get(&name), Some(expected_handle.clone()));
    assert_eq!(
        u.get_any(&name),
        Some::<&dyn universe::ErasedHandle>(expected_handle)
    );
}

#[test]
fn get_builtin_handle_with_wrong_type() {
    let u = Universe::new();
    let name = Name::Builtin(Builtin::Air);

    assert_eq!(u.get::<Space>(&name), None);
}

#[test]
fn insert_anonymous_makes_distinct_names() {
    let [block_0, block_1] = make_some_blocks();
    let mut u = Universe::new();
    let handle_a = u.insert_anonymous(BlockDef::new(u.read_ticket(), AIR));
    let handle_b = u.insert_anonymous(BlockDef::new(u.read_ticket(), AIR));
    u.execute_1(&handle_a, BlockDefTransaction::overwrite(block_0)).unwrap();
    u.execute_1(&handle_b, BlockDefTransaction::overwrite(block_1)).unwrap();
    assert_ne!(handle_a, handle_b, "not equal");
    assert_ne!(
        handle_a.read(u.read_ticket()).unwrap().block(),
        handle_b.read(u.read_ticket()).unwrap().block(),
        "different values"
    );
}

#[test]
fn insert_duplicate_name_same_type() {
    let mut u = Universe::new();
    u.insert("test_block".into(), BlockDef::new(u.read_ticket(), AIR)).unwrap();
    assert_eq!(
        u.insert("test_block".into(), BlockDef::new(u.read_ticket(), AIR)),
        Err(InsertError {
            name: "test_block".into(),
            kind: InsertErrorKind::AlreadyExists,
        })
    );
}

#[test]
fn insert_duplicate_name_different_type() {
    let mut u = Universe::new();
    u.insert("test_thing".into(), BlockDef::new(u.read_ticket(), AIR)).unwrap();
    assert_eq!(
        u.insert("test_thing".into(), Space::empty_positive(1, 1, 1)),
        Err(InsertError {
            name: "test_thing".into(),
            kind: InsertErrorKind::AlreadyExists,
        })
    );
}

#[test]
fn insert_duplicate_name_via_txn() {
    let mut u = Universe::new();
    u.insert("test_thing".into(), BlockDef::new(u.read_ticket(), AIR)).unwrap();
    let (_, txn) = UniverseTransaction::insert("test_thing".into(), Space::empty_positive(1, 1, 1));
    let error = txn.execute(&mut u, (), &mut transaction::no_outputs).unwrap_err();

    assert_eq!(
        error,
        transaction::ExecuteError::Check(universe::UniverseMismatch::Member(
            transaction::MapMismatch {
                key: "test_thing".into(),
                mismatch: universe::MemberMismatch::Insert(InsertError {
                    name: "test_thing".into(),
                    kind: InsertErrorKind::AlreadyExists,
                })
            }
        ))
    );
}

#[test]
fn insert_builtin_prohibited() {
    assert_eq!(
        Universe::new().insert(
            Name::Builtin(Builtin::Air),
            BlockDef::new(ReadTicket::stub(), AIR)
        ),
        Err(InsertError {
            name: Name::Builtin(Builtin::Air),
            kind: InsertErrorKind::InvalidName,
        })
    );
}

#[test]
fn insert_builtin_prohibited_via_txn() {
    let (_, txn) = UniverseTransaction::insert(
        Name::Builtin(Builtin::Air),
        BlockDef::new(ReadTicket::stub(), AIR),
    );

    assert_eq!(
        txn.execute(&mut Universe::new(), (), &mut drop),
        Err(transaction::ExecuteError::Check(
            universe::UniverseMismatch::Member(transaction::MapMismatch {
                key: Name::Builtin(Builtin::Air),
                mismatch: universe::MemberMismatch::Insert(InsertError {
                    name: Name::Builtin(Builtin::Air),
                    kind: InsertErrorKind::InvalidName
                })
            })
        ))
    );
}

#[test]
fn insert_anonym_prohibited_direct() {
    assert_eq!(
        Universe::new().insert(Name::Anonym(0), BlockDef::new(ReadTicket::stub(), AIR)),
        Err(InsertError {
            name: Name::Anonym(0),
            kind: InsertErrorKind::InvalidName
        })
    );
}

#[test]
fn insert_anonym_prohibited_via_txn() {
    let (_, txn) = UniverseTransaction::insert(Name::Anonym(0), Space::empty_positive(1, 1, 1));

    assert_eq!(
        txn.execute(&mut Universe::new(), (), &mut drop),
        Err(transaction::ExecuteError::Check(
            universe::UniverseMismatch::Member(transaction::MapMismatch {
                key: Name::Anonym(0),
                mismatch: universe::MemberMismatch::Insert(InsertError {
                    name: Name::Anonym(0),
                    kind: InsertErrorKind::InvalidName
                })
            })
        ))
    );
}

#[test]
fn insert_pending_becomes_anonym_direct() {
    let mut u = Universe::new();
    u.insert(Name::Pending, BlockDef::new(u.read_ticket(), AIR)).unwrap();
    assert_eq!(
        Vec::from_iter(u.iter_by_type::<BlockDef>().map(|(name, _)| name)),
        [Name::Anonym(0)]
    );
}

#[test]
fn insert_pending_becomes_anonym_via_txn() {
    let mut u = Universe::new();
    let (_, txn) = UniverseTransaction::insert(Name::Pending, BlockDef::new(u.read_ticket(), AIR));
    txn.execute(&mut u, (), &mut drop).unwrap();
    assert_eq!(
        Vec::from_iter(u.iter_by_type::<BlockDef>().map(|(name, _)| name)),
        [Name::Anonym(0)]
    );
}

#[test]
fn delete_success() {
    let mut u = Universe::new();
    let name: Name = "test_thing".into();
    let blocks: [Block; 2] = make_some_blocks();
    let expected_error = HandleError {
        name: name.clone(),
        handle_universe_id: Some(u.universe_id()),
        kind: universe::HandleErrorKind::Gone {
            reason: GoneReason::Deleted {},
        },
    };

    let handle_1 = u
        .insert(
            name.clone(),
            BlockDef::new(u.read_ticket(), blocks[0].clone()),
        )
        .unwrap();
    let _ = handle_1.read(u.read_ticket()).unwrap();

    UniverseTransaction::delete(handle_1.clone())
        .execute(&mut u, (), &mut drop)
        .unwrap();
    assert_eq!(
        handle_1
            .read(u.read_ticket())
            .expect_err("should be no longer reachable by handle"),
        expected_error,
    );

    // Now insert a new thing under the same name, and it should not be considered the same.
    // (Note: We might make this possible in the future, but it'll be required to be done with
    // the ref in hand, not by name.)
    let handle_2 = u
        .insert(
            name.clone(),
            BlockDef::new(u.read_ticket(), blocks[1].clone()),
        )
        .unwrap();
    assert_eq!(
        handle_1.read(u.read_ticket()).expect_err("should not be resurrected"),
        expected_error
    );
    let _ = handle_2.read(u.read_ticket()).unwrap();
}

/// Anonymous members are strictly garbage collected, and cannot be deleted.
#[test]
fn delete_anonymous_fails() {
    let mut u = Universe::new();
    let anon = u.insert_anonymous(BlockDef::new(u.read_ticket(), AIR));
    UniverseTransaction::delete(anon).execute(&mut u, (), &mut drop).unwrap_err();
}

#[test]
fn delete_twice_fails() {
    let mut u = Universe::new();
    let name: Name = "test_thing".into();
    let [block] = make_some_blocks();
    let handle = u.insert(name.clone(), BlockDef::new(u.read_ticket(), block)).unwrap();

    // Deletion should succeed...
    UniverseTransaction::delete(handle.clone())
        .execute(&mut u, (), &mut drop)
        .unwrap();
    // ...but not trying to delete the same thing again.
    UniverseTransaction::delete(handle).execute(&mut u, (), &mut drop).unwrap_err();
}

#[test]
fn delete_wrong_universe_fails() {
    let mut u1 = Universe::new();
    let mut u2 = Universe::new();
    let name: Name = "test_thing".into();
    let [block] = make_some_blocks();
    let handle = u1.insert(name.clone(), BlockDef::new(ReadTicket::stub(), block)).unwrap();

    let txn = UniverseTransaction::delete(handle);

    txn.execute(&mut u2, (), &mut drop).unwrap_err();
}

#[test]
fn step_time() {
    let mut u = Universe::new();
    assert_eq!(u.session_step_time, 0);
    u.step(false);
    assert_eq!(u.session_step_time, 1);
    u.step(true);
    assert_eq!(u.session_step_time, 1);
}

#[test]
fn compute_without_step_succeeds() {
    let mut u = Universe::new();
    u.compute_outside_step(time::Deadline::Whenever);
}

#[test]
fn set_clock() {
    let mut u = Universe::new();
    let default_schedule = time::TickSchedule::per_second(60);

    assert_eq!(u.clock(), time::Clock::new(default_schedule, 0));
    u.step(false);
    assert_eq!(u.clock(), time::Clock::new(default_schedule, 1));

    let new_schedule = time::TickSchedule::per_second(30);
    u.set_clock(time::Clock::new(new_schedule, 7));
    assert_eq!(u.clock(), time::Clock::new(new_schedule, 7));

    u.step(false);
    assert_eq!(u.clock(), time::Clock::new(new_schedule, 8));
}

/// Test that the [`ReadTicket`] provided by [`Universe::mutate_space()`] is well-behaved.
#[test]
fn mutate_space_ticket() {
    let mut u = Universe::new();
    let space = u.insert_anonymous(Space::empty_positive(1, 1, 1));
    let something_else = u.insert_anonymous(BlockDef::new(u.read_ticket(), AIR));

    u.mutate_space(&space, |m| {
        // TODO: improve coverage (for Miri) by doing some actual writes and reads.
        something_else.read(m.read_ticket()).expect("something else should be readable");
        space.read(m.read_ticket()).expect_err("space should not be readable");
    })
    .unwrap();
}

#[test]
fn gc_explicit() {
    let mut u = Universe::new();
    // keeping this handle does *not* count for GC because it is a weak (normal) handle
    let _handle: Handle<BlockDef> =
        u.insert_anonymous(BlockDef::new(u.read_ticket(), AIR)).into_weak();
    assert_eq!(1, u.iter_by_type::<BlockDef>().count());
    u.gc();
    assert_eq!(0, u.iter_by_type::<BlockDef>().count());
}

#[test]
fn gc_implicit() {
    let mut u = Universe::new();
    // keeping this handle does *not* count for GC because it is a weak (normal) handle
    let _handle: Handle<BlockDef> =
        u.insert_anonymous(BlockDef::new(u.read_ticket(), AIR)).into_weak();
    assert_eq!(1, u.iter_by_type::<BlockDef>().count());
    u.step(false);
    assert_eq!(0, u.iter_by_type::<BlockDef>().count());
}

/// Named members are considered garbage-collection roots and do not get automatically
/// deleted.
#[test]
fn gc_preserves_named() {
    let mut u = Universe::new();
    u.insert("foo".into(), BlockDef::new(u.read_ticket(), AIR)).unwrap();
    assert_eq!(1, u.iter_by_type::<BlockDef>().count());
    u.gc();
    assert_eq!(1, u.iter_by_type::<BlockDef>().count());
    u.get::<BlockDef>(&"foo".into()).unwrap();
}

/// Builtins are not considered erroneous if encountered, despite not being stored in the universe.
#[test]
fn gc_allows_builtins() {
    let mut u = Universe::new();
    u.insert(
        "foo".into(),
        BlockDef::new(
            u.read_ticket(),
            Block::from_primitive(block::Primitive::Indirect(Builtin::air().clone())),
        ),
    )
    .unwrap();
    assert_eq!(1, u.iter_by_type::<BlockDef>().count());
    u.gc();
    assert_eq!(1, u.iter_by_type::<BlockDef>().count());
    u.get::<BlockDef>(&"foo".into()).unwrap();
}

#[test]
fn visit_handles_block_def_no_handle() {
    assert_eq!(list_handles(&BlockDef::new(ReadTicket::stub(), AIR)), []);
}

#[test]
fn visit_handles_block_def_space() {
    let mut u = Universe::new();
    let space_handle = u.insert("s".into(), Space::empty_positive(1, 1, 1)).unwrap();
    let block_def = BlockDef::new(
        u.read_ticket(),
        Block::builder().voxels_handle(Resolution::R1, space_handle).build(),
    );
    assert_eq!(list_handles(&block_def), ["s".into()]);
}

#[test]
fn visit_handles_block_def_indirect() {
    let mut u = Universe::new();
    let b1 = BlockDef::new(u.read_ticket(), AIR);
    let b1_handle = u.insert("destination".into(), b1).unwrap();
    let b2 = BlockDef::new(u.read_ticket(), Block::from(b1_handle));
    assert_eq!(list_handles(&b2), ["destination".into()]);
}

#[test]
fn visit_handles_block_tick_action() {
    let mut u = Universe::new();
    let b1 = u.insert("foo".into(), BlockDef::new(ReadTicket::stub(), AIR)).unwrap();
    let b2 = Block::builder()
        .color(Rgba::WHITE)
        .tick_action(Some(TickAction::from(Operation::Become(Block::from(b1)))))
        .build();
    assert_eq!(list_handles(&b2), ["foo".into()]);
}

#[test]
fn visit_handles_character() {
    let mut u = Universe::new();

    // Character's space
    let space_handle = u.insert("space".into(), Space::empty_positive(1, 1, 1)).unwrap();

    let mut character = Character::spawn_default(u.read_ticket(), space_handle.clone()).unwrap();

    // A block handle in inventory.
    let block_handle = u.insert("block".into(), BlockDef::new(u.read_ticket(), AIR)).unwrap();
    CharacterTransaction::inventory(InventoryTransaction::insert([Tool::Block(Block::from(
        block_handle,
    ))]))
    .execute(&mut character, u.read_ticket(), &mut drop)
    .unwrap();

    assert_eq!(list_handles(&character), ["space".into(), "block".into()]);
}

#[test]
fn visit_handles_space() {
    let mut universe = Universe::new();
    let block_def_handle = universe.insert_anonymous(BlockDef::new(
        universe.read_ticket(),
        block::from_color!(Rgba::WHITE),
    ));
    let space = Space::builder(GridAab::from_lower_size([0, 0, 0], [1, 1, 1]))
        .read_ticket(universe.read_ticket())
        .filled_with(Block::from(block_def_handle.to_weak()))
        .build();

    // TODO: Also add a behavior and a spawn inventory item containing handles and check those
    assert_eq!(list_handles(&space), [block_def_handle.name().clone()]);
}
