// NCCd for Linux — the NELA Computer Club's circles, chat and wiki in one window.
// The d is for donut.
//
// A Signal linked device, as Signal Desktop is, on the same engine as the Mac
// app (../engine, on libsignal), with the club's wiki and code beside it.
//
// Test aids (environment):
//   NCC_DEMO=1            made-up circles, no keyring, no Signal, no files
//   NCC_PLACE=chat:2      (with NCC_DEMO) open a place: home, chat:N, wiki, code, login, link, search:words
//   NCC_SNAPSHOT=x.png    draw the window into a picture after NCC_SNAPSHOT_DELAY seconds (4), and quit
//   NCC_CIRCLES_HOME, NCC_CIRCLES_CONFIG   other folders for the data and the config
//   NCC_LOG_KEY, NCC_ENGINE_KEY            the two keys (64 hex), and the keyring is not asked
//   NCC_LINK=1            not linked: ask Signal for a link code at launch
//   NCC_GATE_TOKEN=…      with a gate.json: an aesthetic.computer access token, used and never kept

mod aclogin;
mod app;
mod demo;
mod draw;
mod engine;
mod paths;
mod store;
mod theme;
mod ui;
mod updater;
mod vault;

use adw::prelude::*;
use gtk::glib;
use std::cell::RefCell;
use std::rc::Rc;

pub const APP_ID: &str = "computer.aesthetic.nccd";

fn main() -> glib::ExitCode {
    let args: Vec<String> = std::env::args().collect();
    if args.iter().any(|a| a == "--version") {
        println!("NCCd {}", updater::this_version());
        return glib::ExitCode::SUCCESS;
    }
    let demo = std::env::var_os("NCC_DEMO").is_some();
    if demo && std::env::var_os("NCC_CIRCLES_HOME").is_none() {
        // The demo never touches the real data.
        let dir = std::env::temp_dir().join(format!("nccd-demo-{}", std::process::id()));
        std::env::set_var("NCC_CIRCLES_HOME", &dir);
        std::env::set_var("NCC_CIRCLES_CONFIG", dir.join("config.json"));
    }
    paths::prepare();

    let gapp = adw::Application::builder()
        .application_id(if demo { "computer.aesthetic.nccd.demo" } else { APP_ID })
        .flags(if demo { gtk::gio::ApplicationFlags::NON_UNIQUE } else { gtk::gio::ApplicationFlags::empty() })
        .build();
    let holder: Rc<RefCell<Option<Rc<app::App>>>> = Rc::new(RefCell::new(None));
    let h = holder.clone();
    gapp.connect_activate(move |gapp| {
        if let Some(app) = h.borrow().as_ref() {
            app.win.present();
            return;
        }
        adw::StyleManager::default().set_color_scheme(adw::ColorScheme::PreferDark);
        gtk::Window::set_default_icon_name(APP_ID);
        let app = ui::build(gapp, demo);
        app.start();
        *h.borrow_mut() = Some(app);
    });
    let h = holder.clone();
    gapp.connect_shutdown(move |_| {
        if let Some(app) = h.borrow().as_ref() {
            app.engine.stop();
        }
    });
    let code = gapp.run_with_args::<&str>(&[]);

    // After an update the new version starts in this one's place.
    let relaunch = holder.borrow().as_ref().map(|a| a.relaunch.get()).unwrap_or(false);
    drop(holder);
    if relaunch {
        use std::os::unix::process::CommandExt;
        let err = std::process::Command::new(updater::INSTALLED).exec();
        eprintln!("nccd: could not start the new version: {err}");
    }
    code
}
