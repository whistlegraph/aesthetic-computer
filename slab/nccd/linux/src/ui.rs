// ui.rs — the window, and how each place is drawn.
//
// Three planes share the window, as on the Mac: the rail (the tabs, down the
// side), the sheet (the open place, on a wash of its colour) and, for the wiki
// and the code, a web view. Every place has its tab from the start; a place
// whose login is not done is faded, and a press on it goes to the logins.

use adw::prelude::*;
use webkit::prelude::*;
use gtk::{gdk, gio, glib, pango};
use std::cell::{Cell, RefCell};
use std::collections::HashMap;
use std::f64::consts::PI;
use std::rc::Rc;
use std::time::Instant;

use crate::app::{Account, App, Place, Row};
use crate::draw;
use crate::paths::{self, Config, State};
use crate::store::{now_ms, Msg, People};
use crate::theme::{self, Colors, Rgb};

fn label(text: &str, classes: &[&str]) -> gtk::Label {
    let l = gtk::Label::new(Some(text));
    l.set_xalign(0.0);
    for c in classes {
        l.add_css_class(c);
    }
    l
}

fn wrapped(text: &str, classes: &[&str]) -> gtk::Label {
    let l = label(text, classes);
    l.set_wrap(true);
    l.set_wrap_mode(pango::WrapMode::WordChar);
    l
}

pub fn build(gapp: &adw::Application, demo: bool) -> Rc<App> {
    let state = State::load();
    let conf = Config::load();
    let colors = Colors::new(adw::StyleManager::default().is_dark());

    // ─── the web views share one session, kept on disk, so a sign-in lasts ───
    let web = paths::web_dir();
    let cache = paths::cache_dir().join("web");
    let session = if demo {
        webkit::NetworkSession::new_ephemeral()
    } else {
        webkit::NetworkSession::new(Some(&web.to_string_lossy()), Some(&cache.to_string_lossy()))
    };
    if !demo {
        if let Some(cookies) = session.cookie_manager() {
            cookies.set_persistent_storage(&web.join("cookies.sqlite").to_string_lossy(), webkit::CookiePersistentStorage::Sqlite);
        }
    }
    let wiki = webkit::WebView::builder().network_session(&session).build();
    let code = webkit::WebView::builder().network_session(&session).build();
    for v in [&wiki, &code] {
        v.set_hexpand(true);
        v.set_vexpand(true);
        v.connect_load_changed(|v, event| {
            if event == webkit::LoadEvent::Finished {
                eprintln!("nccd: loaded {}", v.uri().unwrap_or_default());
            }
        });
        v.connect_load_failed(|_, _, uri, error| {
            eprintln!("nccd: {uri} did not load: {error}");
            false
        });
    }

    // ─── the window ──────────────────────────────────────────────────────────
    let win = adw::ApplicationWindow::new(gapp);
    win.add_css_class("nccd");
    win.set_title(Some("NCCd"));
    win.set_default_size(if state.width > 300 { state.width } else { 1180 }, if state.height > 220 { state.height } else { 780 });
    win.set_size_request(360, 260);

    let title = adw::WindowTitle::new("NCCd", "");
    let header = adw::HeaderBar::new();
    header.set_title_widget(Some(&title));
    let menu = gio::Menu::new();
    menu.append(Some("Signal…"), Some("app.link"));
    menu.append(Some("Unlink Signal…"), Some("app.unlink"));
    let zoom = gio::Menu::new();
    zoom.append(Some("Bigger"), Some("app.zoom-in"));
    zoom.append(Some("Smaller"), Some("app.zoom-out"));
    zoom.append(Some("Actual size"), Some("app.zoom-reset"));
    menu.append_section(None, &zoom);
    let end = gio::Menu::new();
    end.append(Some("About NCCd"), Some("app.about"));
    end.append(Some("Quit"), Some("app.quit"));
    menu.append_section(None, &end);
    let menu_btn = gtk::MenuButton::new();
    menu_btn.set_icon_name("open-menu-symbolic");
    menu_btn.set_menu_model(Some(&menu));
    header.pack_end(&menu_btn);
    let browser_btn = gtk::Button::from_icon_name("web-browser-symbolic");
    browser_btn.set_tooltip_text(Some("Open in the browser"));
    header.pack_end(&browser_btn);

    // the rail
    let rail = gtk::Box::new(gtk::Orientation::Vertical, 0);
    rail.add_css_class("rail");
    rail.set_size_request(186, -1);
    rail.set_hexpand(false); // a row's name expands within the rail, never the rail itself
    let logo = gtk::DrawingArea::new();
    logo.set_content_width((draw::WORD_COLUMNS * 3.0 + 4.0) as i32);
    logo.set_content_height((draw::WORD_ROWS * 3.0 + 6.0) as i32);
    let logo_btn = gtk::Button::new();
    logo_btn.add_css_class("logo");
    logo_btn.set_child(Some(&logo));
    logo_btn.set_halign(gtk::Align::Start);
    logo_btn.set_tooltip_text(Some("the donut"));
    rail.append(&logo_btn);
    let rail_rows = gtk::Box::new(gtk::Orientation::Vertical, 0);
    let rail_scroll = gtk::ScrolledWindow::new();
    rail_scroll.set_policy(gtk::PolicyType::Never, gtk::PolicyType::Automatic);
    rail_scroll.set_child(Some(&rail_rows));
    rail_scroll.set_vexpand(true);
    rail.append(&rail_scroll);
    let foot = gtk::Box::new(gtk::Orientation::Vertical, 0);
    rail.append(&foot);

    // the sheet
    let stack = gtk::Stack::new();
    stack.set_hexpand(true);
    stack.set_transition_type(gtk::StackTransitionType::Crossfade);
    stack.set_transition_duration(120);

    // home: the donut, with the circles' tokens over it
    let donut = gtk::DrawingArea::new();
    donut.set_hexpand(true);
    donut.set_vexpand(true);
    let tokens = gtk::Fixed::new();
    let overlay = gtk::Overlay::new();
    overlay.set_child(Some(&donut));
    overlay.add_overlay(&tokens);
    overlay.set_vexpand(true);
    let home_status = wrapped("", &["faint", "status"]);
    home_status.set_margin_bottom(10);
    let home = gtk::Box::new(gtk::Orientation::Vertical, 0);
    home.append(&overlay);
    home.append(&home_status);
    stack.add_named(&home, Some("home"));

    // a circle: heading, ledger, status, composer
    let chat_title = label("", &["title"]);
    let chat_sub = label("", &["faint"]);
    chat_sub.set_ellipsize(pango::EllipsizeMode::End);
    let head = gtk::Box::new(gtk::Orientation::Horizontal, 10);
    head.add_css_class("sheet-head");
    head.append(&chat_title);
    head.append(&chat_sub);
    let ledger = gtk::ListBox::new();
    ledger.add_css_class("ledger");
    ledger.set_selection_mode(gtk::SelectionMode::None);
    let ledger_scroll = gtk::ScrolledWindow::new();
    ledger_scroll.set_policy(gtk::PolicyType::Never, gtk::PolicyType::Automatic);
    ledger_scroll.set_child(Some(&ledger));
    ledger_scroll.set_vexpand(true);
    let status = wrapped("", &["faint", "status"]);
    status.set_visible(false);
    let composer = gtk::Entry::new();
    composer.set_hexpand(true);
    let send_btn = gtk::Button::from_icon_name("go-up-symbolic");
    send_btn.set_tooltip_text(Some("Send"));
    let compose = gtk::Box::new(gtk::Orientation::Horizontal, 6);
    compose.add_css_class("composer");
    compose.append(&composer);
    compose.append(&send_btn);
    // "@": the members, in a list just over the composer
    let mention_list = gtk::ListBox::new();
    mention_list.add_css_class("mentions");
    mention_list.set_selection_mode(gtk::SelectionMode::None);
    mention_list.set_halign(gtk::Align::Start);
    mention_list.set_margin_start(12);
    let mention_pop = gtk::Revealer::new();
    mention_pop.set_child(Some(&mention_list));
    mention_pop.set_transition_type(gtk::RevealerTransitionType::SlideUp);
    mention_pop.set_transition_duration(90);
    let chat = gtk::Box::new(gtk::Orientation::Vertical, 0);
    chat.append(&head);
    chat.append(&ledger_scroll);
    chat.append(&status);
    chat.append(&mention_pop);
    chat.append(&compose);
    stack.add_named(&chat, Some("chat"));


    stack.add_named(&wiki, Some("wiki"));
    stack.add_named(&code, Some("code"));

    // search
    let search_entry = gtk::SearchEntry::new();
    search_entry.set_margin_top(12);
    search_entry.set_margin_bottom(6);
    search_entry.set_margin_start(12);
    search_entry.set_margin_end(12);
    search_entry.set_placeholder_text(Some("Search the circles and the wiki"));
    let found = gtk::ListBox::new();
    found.add_css_class("found");
    found.set_selection_mode(gtk::SelectionMode::None);
    let found_scroll = gtk::ScrolledWindow::new();
    found_scroll.set_policy(gtk::PolicyType::Never, gtk::PolicyType::Automatic);
    found_scroll.set_child(Some(&found));
    found_scroll.set_vexpand(true);
    let search = gtk::Box::new(gtk::Orientation::Vertical, 0);
    search.append(&search_entry);
    search.append(&found_scroll);
    stack.add_named(&search, Some("search"));

    // the logins: two whole-pane buttons, and the link code under them
    let signal_btn = gtk::Button::new();
    signal_btn.add_css_class("gate");
    signal_btn.add_css_class("signal");
    let signal_small = wrapped("", &[]);
    let sb = gtk::Box::new(gtk::Orientation::Vertical, 8);
    sb.append(&label("Signal", &["big"]));
    sb.append(&signal_small);
    signal_btn.set_child(Some(&sb));
    let ncc_btn = gtk::Button::new();
    ncc_btn.add_css_class("gate");
    ncc_btn.add_css_class("ncc");
    let nb = gtk::Box::new(gtk::Orientation::Vertical, 8);
    nb.append(&label("NCC", &["big"]));
    nb.append(&wrapped("Sign into the club's wiki and code. The club's login page opens in the Wiki tab.", &[]));
    ncc_btn.set_child(Some(&nb));
    let gates = gtk::Box::new(gtk::Orientation::Horizontal, 12);
    gates.set_homogeneous(true);
    gates.append(&signal_btn);
    gates.append(&ncc_btn);
    let qr = gtk::Picture::new();
    qr.set_can_shrink(false);
    qr.add_css_class("qr");
    qr.set_halign(gtk::Align::Center);
    let link_status = wrapped("", &[]);
    link_status.set_justify(gtk::Justification::Center);
    link_status.set_xalign(0.5);
    let cancel = gtk::Button::with_label("Cancel");
    cancel.set_halign(gtk::Align::Center);
    let link_panel = gtk::Box::new(gtk::Orientation::Vertical, 10);
    link_panel.append(&label("Signal on your phone → Settings → Linked devices → scan", &["title"]));
    link_panel.append(&qr);
    link_panel.append(&link_status);
    link_panel.append(&cancel);
    link_panel.set_visible(false);
    link_panel.set_halign(gtk::Align::Center);
    let login = gtk::Box::new(gtk::Orientation::Vertical, 18);
    login.set_margin_top(24);
    login.set_margin_bottom(24);
    login.set_margin_start(24);
    login.set_margin_end(24);
    login.append(&gates);
    login.append(&label("The two logins are separate. Neither is required.", &["faint"]));
    // Signal and the club's login through a gate (config "gate"), for the gate's
    // owner only: an aesthetic.computer login instead of a link of this computer's own.
    let gate_btn = gtk::Button::new();
    gate_btn.add_css_class("gate-alt");
    gate_btn.add_css_class("flat");
    gate_btn.set_halign(gtk::Align::Start);
    gate_btn.set_visible(false);
    login.append(&gate_btn);
    login.append(&link_panel);
    let login_scroll = gtk::ScrolledWindow::new();
    login_scroll.set_policy(gtk::PolicyType::Never, gtk::PolicyType::Automatic);
    login_scroll.set_child(Some(&login));
    stack.add_named(&login_scroll, Some("login"));

    let body = gtk::Box::new(gtk::Orientation::Horizontal, 0);
    body.append(&rail);
    body.append(&stack);
    let view = adw::ToolbarView::new();
    view.add_top_bar(&header);
    view.set_content(Some(&body));
    win.set_content(Some(&view));

    let css = gtk::CssProvider::new();
    if let Some(display) = gdk::Display::default() {
        gtk::style_context_add_provider_for_display(&display, &css, gtk::STYLE_PROVIDER_PRIORITY_APPLICATION);
    }

    let people = People::load(conf.people_ledger.as_deref());
    let account = if demo { None } else { App::read_account() };
    let app = Rc::new(App {
        gapp: gapp.clone(),
        win,
        title,
        browser_btn: browser_btn.clone(),
        logo: logo.clone(),
        rail_rows,
        foot,
        rows: RefCell::new(vec![]),
        stack,
        donut: donut.clone(),
        tokens,
        home_status,
        chat_title,
        chat_sub,
        ledger,
        ledger_scroll,
        status,
        composer: composer.clone(),
        send_btn: send_btn.clone(),
        mention_pop,
        mention_list: mention_list.clone(),
        mention_hits: RefCell::new(vec![]),
        shown_chat: Cell::new(None),
        textures: RefCell::new(HashMap::new()),
        wiki,
        code,
        wiki_loaded: Cell::new(false),
        code_loaded: Cell::new(false),
        search_entry: search_entry.clone(),
        found: found.clone(),
        found_targets: RefCell::new(vec![]),
        signal_small,
        gate_btn: gate_btn.clone(),
        signing_in: RefCell::new(None),
        club_cookies: RefCell::new(Vec::new()),
        link_panel,
        qr,
        link_status,
        css,
        colors: Cell::new(colors),
        conf: RefCell::new(conf),
        state: RefCell::new(state),
        circles: RefCell::new(vec![]),
        people: RefCell::new(people),
        account: RefCell::new(account),
        place: Cell::new(Place::Home),
        wash: RefCell::new(String::new()),
        pending: RefCell::new(HashMap::new()),
        engine: Default::default(),
        engine_key: RefCell::new(None),
        linking: Cell::new(false),
        chosen: RefCell::new(vec![]),
        update: RefCell::new(None),
        demo,
        t0: Instant::now(),
        relaunch: Cell::new(false),
        group_tries: Cell::new(0),
    });

    // ─── what the controls do ────────────────────────────────────────────────
    let a = app.clone();
    logo.set_draw_func(move |_, cr, _w, h| {
        let cell = 3.0 * a.state.borrow().zoom.max(0.6);
        draw::wordmark(cr, &a.colors.get(), 1.0, (h as f64 - draw::WORD_ROWS * cell) / 2.0, cell, a.t0.elapsed().as_secs_f64());
    });
    let a = app.clone();
    logo_btn.connect_clicked(move |_| a.go(Place::Home));
    let a = app.clone();
    donut.set_draw_func(move |_, cr, w, h| {
        let c = a.colors.get();
        let (cx, cy, r) = donut_geometry(w as f64, h as f64);
        draw::donut(cr, &c, cx, cy, r, a.t0.elapsed().as_secs_f64());
    });
    let a = app.clone();
    donut.connect_resize(move |_, _, _| a.layout_tokens_later());
    let a = app.clone();
    browser_btn.connect_clicked(move |_| {
        let view = if a.place.get() == Place::Code { &a.code } else { &a.wiki };
        if let Some(uri) = view.uri() {
            gtk::UriLauncher::new(&uri).launch(Some(&a.win), gio::Cancellable::NONE, |_| {});
        }
    });
    let a = app.clone();
    composer.connect_activate(move |_| {
        if !a.pick_first_mention() {
            a.send()
        }
    });
    let a = app.clone();
    send_btn.connect_clicked(move |_| a.send());
    let a = app.clone();
    composer.connect_changed(move |_| a.update_mentions());
    let keys = gtk::EventControllerKey::new();
    keys.set_propagation_phase(gtk::PropagationPhase::Capture);
    let a = app.clone();
    keys.connect_key_pressed(move |_, key, _, _| {
        if a.mention_pop.reveals_child() {
            if key == gdk::Key::Tab {
                a.pick_first_mention();
                return glib::Propagation::Stop;
            }
            if key == gdk::Key::Escape {
                a.mention_pop.set_reveal_child(false);
                return glib::Propagation::Stop;
            }
        }
        glib::Propagation::Proceed
    });
    composer.add_controller(keys);
    let a = app.clone();
    mention_list.connect_row_activated(move |_, row| {
        let hit = a.mention_hits.borrow().get(row.index() as usize).cloned();
        if let Some((name, uuid)) = hit {
            a.pick_mention(&name, &uuid);
        }
    });
    let a = app.clone();
    search_entry.connect_search_changed(move |_| a.run_search());
    let a = app.clone();
    found.connect_row_activated(move |_, row| {
        let target = a.found_targets.borrow().get(row.index() as usize).copied();
        match target {
            Some(Place::Wiki) => {
                let q = a.search_entry.text().to_string();
                let base = a.conf.borrow().wiki();
                a.wiki.load_uri(&format!("{base}/search?query={}", glib::Uri::escape_string(&q, None, false)));
                a.wiki_loaded.set(true);
                a.go(Place::Wiki);
            }
            Some(p) => a.go(p),
            None => {}
        }
    });
    let a = app.clone();
    signal_btn.connect_clicked(move |_| {
        if a.account.borrow().is_some() {
            a.unlink();
        } else {
            a.start_link();
        }
    });
    let a = app.clone();
    gate_btn.connect_clicked(move |_| a.sign_in_gate());
    let a = app.clone();
    ncc_btn.connect_clicked(move |_| {
        let base = a.conf.borrow().wiki();
        a.wiki.load_uri(&base);
        a.wiki_loaded.set(true);
        a.go(Place::Wiki);
    });
    let a = app.clone();
    cancel.connect_clicked(move |_| a.cancel_link());
    let a = app.clone();
    app.win.connect_is_active_notify(move |w| {
        if w.is_active() {
            if let Place::Circle(i) = a.place.get() {
                a.mark_read(i);
            }
        }
    });
    let a = app.clone();
    app.win.connect_close_request(move |w| {
        let mut state = a.state.borrow_mut();
        state.width = w.default_width();
        state.height = w.default_height();
        state.save();
        drop(state);
        a.engine.stop();
        glib::Propagation::Proceed
    });
    let a = app.clone();
    adw::StyleManager::default().connect_dark_notify(move |sm| {
        a.colors.set(Colors::new(sm.is_dark()));
        a.apply_css();
        a.refresh();
    });
    app
}

// Where the donut sits in the home sheet: a little above the middle, with room
// round it for the circles and a band under it for the commons.
fn donut_geometry(w: f64, h: f64) -> (f64, f64, f64) {
    let r = (w * 0.14).min(h * 0.15).max(24.0);
    (w / 2.0, h * 0.40, r)
}

impl App {
    // ─── the look ────────────────────────────────────────────────────────────

    pub fn place_color(&self, p: Place) -> Rgb {
        let c = self.colors.get();
        match p {
            Place::Home => c.icing,
            Place::Circle(i) => self.circles.borrow().get(i).map(|c| theme::circle_color(&c.conf.title)).unwrap_or(c.icing),
            Place::Wiki => c.wiki,
            Place::Code => c.code,
            Place::Search => c.search,
            Place::Login => c.login,
        }
    }

    pub fn apply_css(&self) {
        let mut places: Vec<Place> = vec![Place::Home, Place::Wiki, Place::Code, Place::Search, Place::Login];
        places.extend((0..self.circles.borrow().len()).map(Place::Circle));
        let list: Vec<(String, Rgb)> = places.iter().map(|p| (p.key(), self.place_color(*p))).collect();
        let css = theme::stylesheet(&self.colors.get(), self.state.borrow().zoom, &list);
        self.css.load_from_string(&css);
        self.logo.queue_draw();
    }

    // ─── the rail ────────────────────────────────────────────────────────────

    pub fn build_rail(self: &Rc<Self>) {
        while let Some(child) = self.rail_rows.first_child() {
            self.rail_rows.remove(&child);
        }
        while let Some(child) = self.foot.first_child() {
            self.foot.remove(&child);
        }
        self.rows.borrow_mut().clear();
        self.apply_css();
        let linked = self.account.borrow().is_some();
        let titles: Vec<(usize, String, bool)> = self.circles.borrow().iter().enumerate().map(|(i, c)| (i, c.conf.title.clone(), c.conf.kind == "circle")).collect();
        // The commons first, then the circles; then the wiki, the code and the search.
        let mut order: Vec<&(usize, String, bool)> = titles.iter().filter(|t| !t.2).collect();
        order.extend(titles.iter().filter(|t| t.2));
        if order.is_empty() {
            // no circles yet: a faded "Chat" that leads to what to do about it
            self.add_row(Place::Circle(usize::MAX), "Chat", "login", true, !linked);
        }
        for (i, title, _) in order {
            self.add_row(Place::Circle(*i), title, &format!("c{i}"), !linked, false);
        }
        let ncc = true; // the wiki shows its own sign-in
        self.add_row(Place::Wiki, "Wiki", "wiki", !ncc, false);
        self.add_row(Place::Code, "Code", "code", !ncc, false);
        self.add_row(Place::Search, "Search", "search", false, false);

        // the foot: the update, and the two logins
        if let Some(u) = self.update.borrow().clone() {
            let b = gtk::Button::with_label(&format!("Update to {}", u.version));
            b.add_css_class("row");
            b.add_css_class("foot");
            b.add_css_class("update");
            let a = self.clone();
            b.connect_clicked(move |_| a.take_update());
            self.foot.append(&b);
        }
        let me = self.account.borrow().clone();
        let gated = self.engine.remote();
        let signal = match &me {
            Some(_) if gated => format!("Signal: via {}", self.gate_name()),
            Some(Account { uuid, .. }) => format!("Signal: {}", self.people.borrow().name(uuid, Some("linked"))),
            None => "Link Signal".to_string(),
        };
        let b = gtk::Button::new();
        b.add_css_class("row");
        b.add_css_class("foot");
        let l = label(&signal, &[]);
        l.set_ellipsize(pango::EllipsizeMode::End);
        b.set_child(Some(&l));
        let a = self.clone();
        b.connect_clicked(move |_| a.go(Place::Login));
        self.foot.append(&b);
        self.signal_small.set_text(&match &me {
            Some(_) if gated => format!("Your Signal, through {} (an aesthetic.computer login). Press to sign out of it.", self.gate_name()),
            Some(_) => format!("{signal}. Press to unlink this computer."),
            None => "Link this computer to your Signal account: the club's announcements, chat and circles.".into(),
        });
        let gate = self.conf.borrow().gate();
        self.gate_btn.set_visible(gate.is_some() && me.is_none() && !gated);
        let owner = self.conf.borrow().gate_owner().unwrap_or_else(|| "Its owner".into());
        self.gate_btn.set_label(&format!("{owner} only: Signal and NCC through {}, with an aesthetic.computer login", self.gate_name()));
        self.update_badges();
    }

    fn add_row(self: &Rc<Self>, place: Place, title: &str, key: &str, off: bool, to_login: bool) {
        let chip = gtk::Box::new(gtk::Orientation::Horizontal, 0);
        chip.add_css_class("chip");
        chip.add_css_class(&format!("chip-{key}"));
        chip.set_valign(gtk::Align::Center);
        let name = label(title, &[]);
        name.set_hexpand(true);
        name.set_ellipsize(pango::EllipsizeMode::End);
        let badge = label("", &["badge"]);
        badge.set_visible(false);
        let content = gtk::Box::new(gtk::Orientation::Horizontal, 8);
        content.append(&chip);
        content.append(&name);
        content.append(&badge);
        let button = gtk::Button::new();
        button.add_css_class("row");
        button.set_child(Some(&content));
        if off {
            button.add_css_class("off");
        }
        let a = self.clone();
        button.connect_clicked(move |_| {
            let linked = a.account.borrow().is_some();
            a.go(match place {
                Place::Circle(usize::MAX) => if linked { Place::Home } else { Place::Login },
                _ if off || to_login => Place::Login,
                _ => place,
            })
        });
        self.rail_rows.append(&button);
        self.rows.borrow_mut().push(Row { place, button, badge });
    }

    pub fn update_badges(&self) {
        for row in self.rows.borrow().iter() {
            let n = match row.place {
                Place::Circle(i) => self.unread(i),
                _ => 0,
            };
            row.badge.set_text(&n.to_string());
            row.badge.set_visible(n > 0);
        }
    }

    // ─── places ──────────────────────────────────────────────────────────────

    pub fn go(self: &Rc<Self>, p: Place) {
        self.place.set(p);
        self.mention_pop.set_reveal_child(false);
        let page = match p {
            Place::Home => "home",
            Place::Circle(_) => "chat",
            Place::Wiki => "wiki",
            Place::Code => "code",
            Place::Search => "search",
            Place::Login => "login",
        };
        match p {
            Place::Wiki if !self.wiki_loaded.replace(true) => self.wiki.load_uri(&self.conf.borrow().wiki()),
            Place::Code if !self.code_loaded.replace(true) => self.code.load_uri(&self.conf.borrow().forge()),
            _ => {}
        }
        self.stack.set_visible_child_name(page);
        self.refresh();
        match p {
            Place::Circle(i) => {
                self.composer.grab_focus();
                self.mark_read(i);
            }
            Place::Search => {
                self.search_entry.grab_focus();
            }
            _ => {}
        }
    }

    // The one place the sheet is decided.
    pub fn refresh(self: &Rc<Self>) {
        let p = self.place.get();
        let key = p.key();
        {
            let mut wash = self.wash.borrow_mut();
            if !wash.is_empty() {
                self.stack.remove_css_class(&wash);
            }
            *wash = format!("wash-{key}");
            self.stack.add_css_class(&wash);
        }
        for row in self.rows.borrow().iter() {
            let open = row.place == p;
            for class in row.button.css_classes() {
                if class.starts_with("wash-") || class == "open" {
                    row.button.remove_css_class(&class);
                }
            }
            if open {
                row.button.add_css_class("open");
                row.button.add_css_class(&format!("wash-{}", row.place.key()));
            }
        }
        self.update_badges();
        let (title, here) = match p {
            Place::Home => ("NCCd: donut".to_string(), String::new()),
            Place::Circle(i) => (format!("NCCd: {}", self.circles.borrow().get(i).map(|c| c.conf.title.clone()).unwrap_or_default()), String::new()),
            Place::Wiki => ("NCCd: wiki".into(), self.conf.borrow().wiki()),
            Place::Code => ("NCCd: code".into(), self.conf.borrow().forge()),
            Place::Search => ("NCCd: search".into(), String::new()),
            Place::Login => ("NCCd: logins".into(), String::new()),
        };
        self.title.set_title(&title);
        self.title.set_subtitle(here.trim_start_matches("https://"));
        self.win.set_title(Some(&title));
        self.browser_btn.set_visible(matches!(p, Place::Wiki | Place::Code));
        match p {
            Place::Home => self.layout_tokens_later(),
            Place::Circle(i) => self.render_chat(i),
            Place::Search => self.run_search(),
            _ => {}
        }
    }

    // ─── home: tokens round the donut ────────────────────────────────────────

    pub fn layout_tokens_later(self: &Rc<Self>) {
        let a = self.clone();
        glib::idle_add_local_once(move || a.layout_tokens());
    }

    fn layout_tokens(self: &Rc<Self>) {
        while let Some(child) = self.tokens.first_child() {
            self.tokens.remove(&child);
        }
        let (w, h) = (self.donut.width() as f64, self.donut.height() as f64);
        if w < 40.0 || h < 40.0 {
            return;
        }
        let (cx, cy, r) = donut_geometry(w, h);
        let people = self.people.borrow();
        let now = now_ms();
        let circles = self.circles.borrow();
        if circles.is_empty() {
            let linked = self.account.borrow().is_some();
            let text = if linked { "The circles come here as Signal syncs." } else { "Link Signal, and the club's circles come round the donut." };
            let b = gtk::Button::with_label(text);
            b.add_css_class("bubble");
            let a = self.clone();
            b.connect_clicked(move |_| a.go(Place::Login));
            self.put_centered(&b, cx, cy + r * 1.55, w);
            return;
        }
        let ring: Vec<usize> = (0..circles.len()).filter(|&i| circles[i].conf.kind == "circle").collect();
        let commons: Vec<usize> = (0..circles.len()).filter(|&i| circles[i].conf.kind != "circle").collect();
        let mut spots: Vec<(usize, f64, f64, bool)> = vec![];
        let (rx, ry) = ((r * 2.7).min(w * 0.38), h * 0.27);
        for (k, &i) in ring.iter().enumerate() {
            let a = -PI / 2.0 + k as f64 * 2.0 * PI / ring.len().max(1) as f64;
            spots.push((i, cx + rx * a.cos(), cy + ry * a.sin(), a.sin() < -0.5));
        }
        for (k, &i) in commons.iter().enumerate() {
            let x = w * (k as f64 + 1.0) / (commons.len() as f64 + 1.0);
            spots.push((i, x, h - 104.0, false));
        }
        for (i, x, y, above) in spots {
            let c = &circles[i];
            let unread = {
                let since = self.state.borrow().read.get(&c.conf.group_id).copied().unwrap_or(0);
                let me = self.account.borrow().as_ref().map(|a| a.uuid.clone()).unwrap_or_default();
                c.log.unread(since, &me)
            };
            let last = c.log.msgs.last();
            let title = if unread > 0 { format!("{}  {unread}", c.conf.title) } else { c.conf.title.clone() };
            let token = gtk::Button::with_label(&title);
            token.add_css_class("token");
            token.add_css_class(&format!("tok-c{i}"));
            if unread > 0 {
                token.add_css_class("unread");
            }
            if last.map(|m| now - m.ts > 7 * 86_400_000).unwrap_or(true) {
                token.add_css_class("quiet");
            }
            let a = self.clone();
            token.connect_clicked(move |_| a.go(Place::Circle(i)));
            let (_, th) = self.put_centered(&token, x, y, w);
            // the newest message floats off its token
            if let Some(m) = last {
                let me = self.account.borrow().as_ref().map(|a| a.uuid.clone()).unwrap_or_default();
                let who = if m.author == me { "me".to_string() } else { people.name(&m.author, m.name.as_deref()) };
                let words = m.body.replace('\u{FFFC}', "").trim().to_string();
                let words = if words.is_empty() { "a picture or a file".to_string() } else { words };
                let text = format!("{who} · {}\n{words}", ago(now - m.ts));
                let l = gtk::Label::new(Some(&text));
                l.set_wrap(true);
                l.set_wrap_mode(pango::WrapMode::WordChar);
                l.set_lines(2);
                l.set_ellipsize(pango::EllipsizeMode::End);
                l.set_width_chars(24);
                l.set_max_width_chars(24);
                l.set_xalign(0.0);
                let b = gtk::Button::new();
                b.set_child(Some(&l));
                b.add_css_class("bubble");
                b.add_css_class(&format!("wash-c{i}"));
                let a = self.clone();
                b.connect_clicked(move |_| a.go(Place::Circle(i)));
                let dy = th / 2.0 + 30.0;
                self.put_centered(&b, x, if above { y - dy } else { y + dy }, w);
            }
        }
    }

    // Puts a widget with its middle at (x, y), inside the sheet. Returns its size.
    fn put_centered(&self, wd: &impl IsA<gtk::Widget>, x: f64, y: f64, w: f64) -> (f64, f64) {
        self.tokens.put(wd, 0.0, 0.0);
        // GtkFixed gives a child its minimum size: place it by that.
        let (min, _) = wd.preferred_size();
        let (ww, hh) = (min.width() as f64, min.height() as f64);
        let left = (x - ww / 2.0).clamp(4.0, (w - ww - 4.0).max(4.0));
        self.tokens.move_(wd, left, (y - hh / 2.0).max(4.0));
        (ww, hh)
    }

    // ─── a circle ────────────────────────────────────────────────────────────

    fn render_chat(self: &Rc<Self>, i: usize) {
        let changed = self.shown_chat.replace(Some(i)) != Some(i);
        let adj = self.ledger_scroll.vadjustment();
        let at_bottom = changed || adj.value() + adj.page_size() >= adj.upper() - 60.0;
        self.ledger.remove_all();
        let circles = self.circles.borrow();
        let Some(c) = circles.get(i) else { return };
        let people = self.people.borrow();
        let me = self.account.borrow().as_ref().map(|a| a.uuid.clone()).unwrap_or_default();
        let roles = c.conf.role_key.as_deref().map(|k| people.roles(k)).unwrap_or_default();
        let mut sub = vec![format!("{} member{}", c.members.len(), if c.members.len() == 1 { "" } else { "s" })];
        if c.members.is_empty() {
            sub.clear();
        }
        sub.push(if c.conf.kind == "circle" { "circle".into() } else { "commons".into() });
        sub.extend(roles.iter().map(|(role, name)| format!("{role}: {name}")));
        self.chat_title.set_text(&c.conf.title);
        self.chat_sub.set_text(&sub.join(" · "));
        let linked = !me.is_empty();
        self.composer.set_sensitive(linked && c.can_send);
        self.send_btn.set_sensitive(linked && c.can_send);
        self.composer.set_placeholder_text(Some(&if !linked {
            "Link Signal to write here".to_string()
        } else if !c.can_send {
            "Only the group's admins write here".to_string()
        } else {
            format!("Write to {}", c.conf.title)
        }));

        let pending = self.pending.borrow().get(&c.conf.group_id).cloned().unwrap_or_default();
        let start = c.log.msgs.len().saturating_sub(300);
        let mut last_day = String::new();
        let mut last_author = String::new();
        let mut last_ts = 0i64;
        let mut any = false;
        for m in c.log.msgs[start..].iter().chain(pending.iter()) {
            any = true;
            let day = local(m.ts, "%A %-e %B");
            if day != last_day {
                let l = label(&day, &["day", "faint"]);
                self.ledger.append(&l);
                if let Some(row) = self.ledger.last_child() {
                    row.set_can_focus(false);
                }
                last_day = day;
                last_author.clear();
            }
            let header = m.author != last_author || m.ts - last_ts > 5 * 60 * 1000;
            let row = self.message_row(m, c.log.reactions.get(&m.ts), &people, &me, header);
            self.ledger.append(&row);
            last_author = m.author.clone();
            last_ts = m.ts;
        }
        if !any {
            self.ledger.append(&label(if linked { "Nothing here yet." } else { "Link Signal to read this circle." }, &["faint", "day"]));
        }
        if at_bottom {
            let a = self.clone();
            glib::idle_add_local_once(move || {
                let adj = a.ledger_scroll.vadjustment();
                adj.set_value(adj.upper() - adj.page_size());
            });
        }
    }

    fn message_row(&self, m: &Msg, reactions: Option<&std::collections::BTreeMap<String, std::collections::BTreeSet<String>>>, people: &People, me: &str, header: bool) -> gtk::Box {
        let c = self.colors.get();
        let b = gtk::Box::new(gtk::Orientation::Vertical, 2);
        let pending = m.kind.as_deref() == Some("pending");
        if pending {
            b.add_css_class("pending");
        }
        if header {
            let person = people.person(&m.author, m.name.as_deref());
            let color = if m.author == me {
                c.me
            } else {
                c.legible(person.color.as_deref().and_then(Rgb::hex).unwrap_or_else(|| theme::circle_color(&person.name)))
            };
            let name = if m.author == me { "me".to_string() } else { person.name };
            let when = if pending { "sending…".to_string() } else { local(m.ts, "%H:%M") };
            let l = label("", &["who"]);
            l.set_markup(&format!(
                "<span foreground=\"{}\">{}</span>  <span weight=\"normal\" alpha=\"60%\">{}</span>",
                color.css(),
                glib::markup_escape_text(&name),
                glib::markup_escape_text(&when)
            ));
            l.set_margin_top(6);
            b.append(&l);
        }
        if let Some(q) = &m.quote {
            let l = wrapped(q, &["quote", "faint"]);
            l.set_lines(2);
            l.set_ellipsize(pango::EllipsizeMode::End);
            b.append(&l);
        }
        let body = m.body.replace('\u{FFFC}', "");
        if !body.trim().is_empty() {
            let l = wrapped("", &[]);
            l.set_markup(&linkify(&body));
            l.set_selectable(true);
            l.set_can_focus(false);
            b.append(&l);
        }
        for (k, path) in m.files.iter().flatten().enumerate() {
            let name = m.file_names.as_ref().and_then(|n| n.get(k)).cloned().unwrap_or_else(|| path.rsplit('/').next().unwrap_or("").to_string());
            b.append(&self.file_widget(path, &name));
        }
        for p in m.previews.iter().flatten() {
            let pb = gtk::Box::new(gtk::Orientation::Vertical, 2);
            pb.add_css_class("preview");
            if !p.title.is_empty() {
                pb.append(&wrapped(&p.title, &["who"]));
            }
            if !p.description.is_empty() {
                let d = wrapped(&p.description, &["faint"]);
                d.set_lines(3);
                d.set_ellipsize(pango::EllipsizeMode::End);
                pb.append(&d);
            }
            let u = label("", &[]);
            u.set_markup(&linkify(&p.url));
            u.set_ellipsize(pango::EllipsizeMode::End);
            pb.append(&u);
            pb.set_halign(gtk::Align::Start);
            b.append(&pb);
        }
        if let Some(rs) = reactions {
            let line: Vec<String> = rs.iter().filter(|(_, who)| !who.is_empty()).map(|(e, who)| if who.len() > 1 { format!("{e} {}", who.len()) } else { e.clone() }).collect();
            if !line.is_empty() {
                b.append(&label(&line.join("  "), &["reacts", "faint"]));
            }
        }
        b
    }

    // A picture shows; any other file is a button that opens it.
    fn file_widget(&self, path: &str, name: &str) -> gtk::Widget {
        let lower = path.to_lowercase();
        let picture = [".png", ".jpg", ".jpeg", ".gif", ".webp", ".bmp"].iter().any(|e| lower.ends_with(e));
        if picture {
            let tex = self.textures.borrow_mut().entry(path.to_string()).or_insert_with(|| gdk::Texture::from_filename(path).ok()).clone();
            if let Some(tex) = tex {
                let (w, h) = (tex.width() as f64, tex.height() as f64);
                let s = (320.0 / w).min(260.0 / h).min(1.0);
                let pic = gtk::Picture::for_paintable(&tex);
                pic.set_size_request((w * s) as i32, (h * s) as i32);
                pic.set_can_shrink(true);
                pic.set_halign(gtk::Align::Start);
                let click = gtk::GestureClick::new();
                let (p, win) = (path.to_string(), self.win.clone());
                click.connect_released(move |_, _, _, _| open_file(&win, &p));
                pic.add_controller(click);
                pic.set_cursor_from_name(Some("pointer"));
                return pic.upcast();
            }
        }
        let b = gtk::Button::with_label(&format!("📎 {name}"));
        b.add_css_class("file");
        b.set_halign(gtk::Align::Start);
        let (p, win) = (path.to_string(), self.win.clone());
        b.connect_clicked(move |_| open_file(&win, &p));
        b.upcast()
    }

    // ─── "@" in the composer ─────────────────────────────────────────────────

    pub fn update_mentions(self: &Rc<Self>) {
        let Place::Circle(i) = self.place.get() else { return };
        let text = self.composer.text().to_string();
        let pos = self.composer.position().max(0) as usize;
        let before: String = text.chars().take(pos).collect();
        let mut hits = vec![];
        if let Some(at) = before.rfind('@') {
            let query = &before[at + 1..];
            let starts = at == 0 || before[..at].ends_with(char::is_whitespace);
            if starts && !query.contains(char::is_whitespace) {
                let q = query.to_lowercase();
                hits = self.mentionable(i).into_iter().filter(|(n, _)| n.to_lowercase().contains(&q)).take(8).collect();
            }
        }
        self.mention_list.remove_all();
        for (name, _) in &hits {
            self.mention_list.append(&label(&format!("@{name}"), &[]));
        }
        let show = !hits.is_empty();
        *self.mention_hits.borrow_mut() = hits;
        self.mention_pop.set_reveal_child(show);
    }

    // true when the list was showing and its first name was taken.
    pub fn pick_first_mention(self: &Rc<Self>) -> bool {
        if !self.mention_pop.reveals_child() {
            return false;
        }
        let first = self.mention_hits.borrow().first().cloned();
        match first {
            Some((name, uuid)) => {
                self.pick_mention(&name, &uuid);
                true
            }
            None => false,
        }
    }

    pub fn pick_mention(self: &Rc<Self>, name: &str, uuid: &str) {
        let text = self.composer.text().to_string();
        let pos = self.composer.position().max(0) as usize;
        let before: String = text.chars().take(pos).collect();
        let after: String = text.chars().skip(pos).collect();
        let Some(at) = before.rfind('@') else { return };
        let head = format!("{}@{name} ", &before[..at]);
        self.composer.set_text(&format!("{head}{after}"));
        self.composer.set_position(head.chars().count() as i32);
        self.chosen.borrow_mut().push((name.to_string(), uuid.to_string()));
        self.mention_pop.set_reveal_child(false);
    }

    // ─── search ──────────────────────────────────────────────────────────────

    pub fn run_search(self: &Rc<Self>) {
        self.found.remove_all();
        let mut targets = vec![];
        let q = self.search_entry.text().trim().to_lowercase();
        if q.is_empty() {
            self.found.append(&wrapped("Searches the circles' messages on this computer, and the wiki.", &["faint"]));
            targets.push(Place::Search);
            *self.found_targets.borrow_mut() = targets;
            return;
        }
        let wiki = label(&format!("Search the wiki for “{}” →", self.search_entry.text().trim()), &["who"]);
        self.found.append(&wiki);
        targets.push(Place::Wiki);
        let people = self.people.borrow();
        let me = self.account.borrow().as_ref().map(|a| a.uuid.clone()).unwrap_or_default();
        let circles = self.circles.borrow();
        let mut hits: Vec<(i64, usize, &Msg)> = vec![];
        for (i, c) in circles.iter().enumerate() {
            for m in &c.log.msgs {
                if m.body.to_lowercase().contains(&q) {
                    hits.push((m.ts, i, m));
                }
            }
        }
        hits.sort_by(|a, b| b.0.cmp(&a.0));
        let count = hits.len();
        for (ts, i, m) in hits.into_iter().take(120) {
            let who = if m.author == me { "me".to_string() } else { people.name(&m.author, m.name.as_deref()) };
            let row = gtk::Box::new(gtk::Orientation::Vertical, 2);
            let head = label("", &[]);
            head.set_markup(&format!(
                "<b>{}</b> · {} · <span alpha=\"60%\">{}</span>",
                glib::markup_escape_text(&circles[i].conf.title),
                glib::markup_escape_text(&who),
                glib::markup_escape_text(&local(ts, "%-e %b %Y %H:%M"))
            ));
            row.append(&head);
            let snippet = wrapped(&excerpt(&m.body, &q), &[]);
            snippet.set_lines(3);
            snippet.set_ellipsize(pango::EllipsizeMode::End);
            row.append(&snippet);
            self.found.append(&row);
            targets.push(Place::Circle(i));
        }
        let note = label(&format!("{count} message{}", if count == 1 { "" } else { "s" }), &["faint"]);
        self.found.append(&note);
        targets.push(Place::Search);
        *self.found_targets.borrow_mut() = targets;
    }

    // ─── the snapshot (a test aid: NCC_SNAPSHOT=<png>) ───────────────────────

    pub fn snapshot(self: &Rc<Self>, path: &str) {
        for (name, view) in [("wiki", &self.wiki), ("code", &self.code)] {
            if let Some(t) = view.title() {
                eprintln!("nccd: the {name} shows “{t}”");
            }
        }
        let (w, h) = (self.win.width(), self.win.height());
        let paintable = gtk::WidgetPaintable::new(Some(&self.win));
        let snap = gtk::Snapshot::new();
        paintable.snapshot(&snap, w as f64, h as f64);
        if let (Some(node), Some(renderer)) = (snap.to_node(), self.win.renderer()) {
            let tex = renderer.render_texture(&node, None);
            match tex.save_to_png(path) {
                Ok(()) => eprintln!("nccd: snapshot {w}x{h} → {path}"),
                Err(e) => eprintln!("nccd: snapshot failed: {e}"),
            }
        }
        self.gapp.quit();
    }
}

fn open_file(win: &adw::ApplicationWindow, path: &str) {
    gtk::FileLauncher::new(Some(&gio::File::for_path(path))).launch(Some(win), gio::Cancellable::NONE, |_| {});
}

fn local(ms: i64, format: &str) -> String {
    glib::DateTime::from_unix_local(ms / 1000).ok().and_then(|d| d.format(format).ok()).map(|s| s.trim().to_string()).unwrap_or_default()
}

pub fn ago(ms: i64) -> String {
    let m = ms / 60_000;
    match m {
        i64::MIN..=0 => "now".into(),
        1..=59 => format!("{m}m"),
        60..=1439 => format!("{}h", m / 60),
        _ => format!("{}d", m / 1440),
    }
}

// The words round a search hit.
fn excerpt(body: &str, q: &str) -> String {
    let flat: String = body.replace('\n', " ").replace('\u{FFFC}', "");
    let lower = flat.to_lowercase();
    let Some(at) = lower.find(q) else { return flat.chars().take(200).collect() };
    let chars_before = lower[..at].chars().count();
    let from = chars_before.saturating_sub(80);
    let text: String = flat.chars().skip(from).take(220).collect();
    if from > 0 {
        format!("…{text}")
    } else {
        text
    }
}

// Text as Pango markup, with its web addresses as links.
pub fn linkify(text: &str) -> String {
    let mut out = String::new();
    let mut rest = text;
    loop {
        let at = [rest.find("https://"), rest.find("http://")].into_iter().flatten().min();
        let Some(at) = at else {
            out.push_str(&glib::markup_escape_text(rest));
            return out;
        };
        out.push_str(&glib::markup_escape_text(&rest[..at]));
        let tail = &rest[at..];
        let mut end = tail.find(|c: char| c.is_whitespace() || c == '<' || c == '>' || c == '"').unwrap_or(tail.len());
        while end > 0 && tail[..end].ends_with(|c: char| ".,;:!?)]}'".contains(c)) {
            end -= tail[..end].chars().last().map(char::len_utf8).unwrap_or(1);
        }
        let url = &tail[..end];
        if url.len() <= "https://".len() {
            out.push_str(&glib::markup_escape_text(url));
        } else {
            let esc = glib::markup_escape_text(url);
            out.push_str(&format!("<a href=\"{esc}\">{esc}</a>"));
        }
        rest = &tail[end..];
    }
}

#[cfg(test)]
mod tests {
    #[test]
    fn links_become_links_and_text_stays_text() {
        let m = super::linkify("see https://wiki.nela.computer/doc/x. & <b>");
        assert!(m.contains("<a href=\"https://wiki.nela.computer/doc/x\">"));
        assert!(m.contains("&amp; &lt;b&gt;"));
        assert!(m.ends_with("&lt;b&gt;"));
    }
    #[test]
    fn times_read_short() {
        assert_eq!(super::ago(30_000), "now");
        assert_eq!(super::ago(5 * 60_000), "5m");
        assert_eq!(super::ago(3 * 3_600_000), "3h");
        assert_eq!(super::ago(2 * 86_400_000), "2d");
    }
}
