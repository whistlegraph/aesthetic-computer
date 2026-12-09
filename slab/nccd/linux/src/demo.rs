// demo.rs — a test aid: NCC_DEMO=1 fills the window with made-up circles.
//
// No keyring, no Signal, no files: everything is in memory, and a message
// "sent" here lands on its own without leaving the computer. The names and
// words are invented; nothing about the club is in this repo.

use gtk::prelude::*;
use std::rc::Rc;

use crate::app::{Account, App, Circle, Place};
use crate::paths::CircleConf;
use crate::store::{now_ms, CircleLog, Msg};

const ME: &str = "00000000-0000-4000-8000-000000000000";
const PEOPLE: [(&str, &str); 6] = [
    ("11111111-1111-4111-8111-111111111111", "Ada"),
    ("22222222-2222-4222-8222-222222222222", "Grace"),
    ("33333333-3333-4333-8333-333333333333", "Linus"),
    ("44444444-4444-4444-8444-444444444444", "Hedy"),
    ("55555555-5555-4555-8555-555555555555", "Alan"),
    ("66666666-6666-4666-8666-666666666666", "Radia"),
];

pub fn load(app: &Rc<App>) {
    crate::vault::set_log_key(None);
    *app.account.borrow_mut() = Some(Account { uuid: ME.into(), number: String::new() });
    for (uuid, name) in PEOPLE {
        app.people.borrow_mut().set(uuid, name);
    }
    let groups: [(&str, &str, &[(&str, i64, &str)]); 6] = [
        ("Announce", "commons", &[(PEOPLE[0].0, 26 * 60, "Tuesday: we meet at 7. Bring a laptop, or come without one."), (PEOPLE[1].0, 90, "The garden key is on the hook by the door.")]),
        ("Chat", "commons", &[
            (PEOPLE[2].0, 300, "anyone have a spare USB-C to ethernet dongle?"),
            (PEOPLE[3].0, 280, "I do, I'll bring it tuesday"),
            (ME, 270, "thanks @Hedy 🙏"),
            (PEOPLE[4].0, 12, "the slides from last week: https://example.org/slides — page 4 has the diagram"),
            (PEOPLE[0].0, 3, "also the soldering iron is back"),
        ]),
        ("Infra", "circle", &[(PEOPLE[5].0, 60 * 30, "the new node is racked. it serves two sites now."), (PEOPLE[2].0, 60 * 29, "nice — what is its uptime so far?"), (PEOPLE[5].0, 60 * 28, "a day and a half, no hiccups")]),
        ("Events", "circle", &[(PEOPLE[1].0, 60 * 50, "flyers for the swap meet are at the print shop")]),
        ("Garden", "circle", &[(PEOPLE[3].0, 60 * 24 * 9, "the tomatoes need a stake")]),
        ("Radio", "circle", &[(PEOPLE[4].0, 45, "we are on air saturday at noon"), (ME, 40, "I can bring the mixer")]),
    ];
    let now = now_ms();
    let mut circles = vec![];
    for (n, (title, kind, msgs)) in groups.iter().enumerate() {
        let gid = format!("demo-group-{n}");
        let mut log = CircleLog::memory(&gid);
        for (k, (who, mins_ago, body)) in msgs.iter().enumerate() {
            log.add(Msg { ts: now - mins_ago * 60_000 - k as i64, author: who.to_string(), body: body.to_string(), ..Default::default() });
        }
        if *title == "Chat" {
            let target = log.msgs[0].ts;
            for who in [PEOPLE[0].0, PEOPLE[4].0] {
                log.add(Msg { ts: now - 1000, author: who.into(), kind: Some("reaction".into()), target: Some(target), emoji: Some("👍".into()), ..Default::default() });
            }
        }
        let conf = CircleConf { group_id: gid, name: format!("Demo {title}"), title: title.to_string(), kind: kind.to_string(), role_key: Some(title.to_string()) };
        circles.push(Circle { conf, log, members: PEOPLE.iter().map(|p| p.0.to_string()).chain([ME.to_string()]).collect(), can_send: *title != "Announce" });
    }
    *app.circles.borrow_mut() = circles;
    // The newest of each circle has been read, except in Chat and Radio.
    for c in app.circles.borrow().iter() {
        if c.conf.title != "Chat" && c.conf.title != "Radio" {
            app.state.borrow_mut().read.insert(c.conf.group_id.clone(), c.log.msgs.last().map(|m| m.ts).unwrap_or(0));
        }
    }
    app.build_rail();
    let place = std::env::var("NCC_PLACE").unwrap_or_default();
    let go = match place.split(':').collect::<Vec<_>>().as_slice() {
        ["chat", n] => Place::Circle(n.parse().unwrap_or(0)),
        ["wiki"] => Place::Wiki,
        ["code"] => Place::Code,
        ["login"] => Place::Login,
        ["link"] => {
            app.start_link();
            Place::Login
        }
        ["search", q] => {
            app.search_entry.set_text(q);
            Place::Search
        }
        _ => Place::Home,
    };
    app.go(go);
    if let Ok(draft) = std::env::var("NCC_DRAFT") {
        app.composer.set_text(&draft);
        app.composer.set_position(-1);
        app.update_mentions();
    }
}
