// SPDX-FileCopyrightText: [2023] Serokell <hi@serokell.io>
//
// SPDX-License-Identifier: MIT

//! Emulate persistent storage using `thread_local!`.

use mir::ast::*;
use mir::context::{Ctx, TypecheckingCtx};
use mir::gas::Gas;
use mir::parser::Parser;
use std::cell::RefCell;

use typed_arena::Arena;

/// A simple counter contract
static SCRIPT: &str = r#"
    parameter unit;
    storage nat;
    code { CDR; PUSH nat 1; ADD; NIL operation; PAIR }
    "#;

/// Example driver, not production code. The `unwrap`s and the
/// `unreachable!` below are deliberate — they keep the example
/// concise and surface as panics if the example breaks. They are
/// not subject to the panic-removal effort tracked elsewhere in
/// MIR.
#[allow(clippy::unwrap_used)]
fn run_contract(parameter: Micheline) {
    thread_local! {
        // you could define a global static, too, but you would use RwLock
        // instead of RefCell then.
        static STORAGE: RefCell<Vec<u8>> = RefCell::new(vec![0, 0]);
    }
    let parser = Parser::new();
    let contract_micheline = parser.parse_top_level(SCRIPT).unwrap();
    let mut ctx = Ctx::default();
    let contract_typechecked = contract_micheline
        .split_script(ctx.gas())
        .unwrap()
        .typecheck_script(
            ctx.gas(),
            true,
            true,
            mir::context::StatefulAccounts::Enabled,
        )
        .unwrap();
    STORAGE.with(|storage| {
        storage.replace_with(|storage| {
            let storage = Micheline::decode_raw(&parser.arena, storage, ctx.gas())
                .unwrap()
                .unwrap();
            let (_, new_storage) = contract_typechecked
                .interpret(
                    &mut ctx,
                    &parser.arena,
                    parameter,
                    &Entrypoint::default(),
                    &storage,
                    mir::typechecker::AllowForgedLazyStorageId::No,
                )
                .unwrap();
            let TypedValue::Nat(storage_nat) = new_storage.as_ref() else {
                unreachable!()
            };
            println!("{storage_nat}");
            new_storage
                .clone_into_micheline_optimized_legacy(
                    &Arena::new(),
                    &mut Gas::default(),
                    Some(mir::typechecker::type_props::TypeProperty::Storable),
                )
                .unwrap()
                .encode(ctx.gas())
                .unwrap()
                .unwrap()
        });
    });
}

fn main() {
    run_contract(().into()); // prints "1"
    run_contract(().into()); // prints "2"
    run_contract(().into()); // prints "3"
    run_contract(().into()); // prints "4"
}
