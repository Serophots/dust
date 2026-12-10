use dust::{Args, main_in_gbl_ctx};
use dust_ctxt::create_and_enter_global_ctxt;

fn main() {
    utils::init_logging();

    let args = <Args as clap::Parser>::parse();

    if let Err(err) = create_and_enter_global_ctxt(|ctx| main_in_gbl_ctx(args, ctx)) {
        println!("{:?}", err);
    }
}
