"""Offline checks for the signed-in Live Producer controls. No desktop access."""
from unittest import TestCase, main
from unittest.mock import patch

import studio_instagram as producer


class Node:
    def __init__(self, role, name="", *children, visible=True):
        self.role, self.name, self.children, self.visible = role, name, children, visible

    def get_child_count(self):
        return len(self.children)

    def get_child_at_index(self, index):
        return self.children[index]

    def get_name(self):
        return self.name

    def get_role_name(self):
        return self.role

    def get_state_set(self):
        return self

    def contains(self, flag):
        return self.visible and flag in (producer.A.StateType.SHOWING, producer.A.StateType.ENABLED)


def message(text="nice turn", *extra, visible=True, picture="ink", role="list item"):
    return Node(role, "", Node("image", picture + "’s profile picture"),
                Node("link", "@ink", Node("static", "ink")), Node("static", text),
                *extra, visible=visible)


class Producer(TestCase):
    def test_only_visible_matching_comments(self):
        for role in ("list item", "article", "comment"):
            self.assertEqual(producer.comment(message(role=role)), {"username":"ink", "text":"nice turn"})
        for row in (message(role="dialog"), message(picture="other"), message(visible=False),
                    message("hi", Node("link", "someone")), message("hi", Node("static", "more")),
                    message(""), message("x" * 501), message("joined"), message("has joined"),
                    message("sent a gift"), message("shared this live"), message("is watching"),
                    message("30s"), message("Reply"), message("View profile")):
            self.assertIsNone(producer.comment(row))

    def test_only_inside_the_live_dialog(self):
        row = message()
        document = Node("document web", "", message("outside"),
                        Node("dialog", "", Node("heading", "Live video"), row,
                             Node("static", "LIVE"), Node("button", "End live video")))
        with patch.object(producer, "document", return_value=document):
            self.assertEqual(producer.live_comments({}), [{"username":"ink", "text":"nice turn"}])
            document.children[1].children[-1].visible = False
            with self.assertRaises(SystemExit):
                producer.live_comments({})
            document.children += (Node("dialog"),)
            with self.assertRaises(SystemExit):
                producer.dialog({})

    def test_renders_twice_but_starts_once_and_requires_preset(self):
        params = {"window":{}, "preset":["fake", "test"]}
        button = Node("button", "Go live")
        root = Node("dialog", "", button, Node("button", "Go live"))
        with patch.object(producer, "dialog", return_value=root), \
                patch.object(producer, "preset_matches", return_value=False) as matches, \
                patch.object(producer, "click") as click:
            with self.assertRaises(SystemExit):
                producer.main("publish", params)
            matches.return_value = True
            button.visible = False
            self.assertFalse(producer.main("ready", params))
            with self.assertRaises(SystemExit):
                producer.main("publish", params)
            click.assert_not_called()
            button.visible = True
            self.assertTrue(producer.main("publish", params))
            click.assert_called_once_with(button)


if __name__ == "__main__":
    main()
