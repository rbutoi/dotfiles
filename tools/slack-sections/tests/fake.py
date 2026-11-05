"""An in-memory Slack that answers the calls slack_sections makes, closely enough to test against."""

import json

from slack_sections.slack import SlackError


class Fake:
    def __init__(self):
        # sidebar order top-first; next pointers derived
        self.sections = [
            dict(id="Lstar", name="", emoji="", type="stars", ch=[]),
            dict(id="Lplat", name="Platform", emoji="star", type="standard", ch=["C0PLAT0001", "C0HELP0001"]),
            dict(id="Lmisc", name="Misc", emoji="", type="standard", ch=["C0RAND0001"]),
            dict(id="Lchan", name="", emoji="", type="channels", ch=[]),
            dict(id="Ldm", name="", emoji="", type="direct_messages", ch=[]),
            dict(id="Lext", name="Slack Connect", emoji="", type="slack_connect", ch=[]),
        ]
        self.convs = {"C0PLAT0001": "platform", "C0HELP0001": "help-platform", "C0RAND0001": "random",
                      "C0BOTS0001": "alerts", "C0FEED0001": "feed", "C0OLD00001": "triage-old"}
        self.muted = {"C0FEED0001"}
        self.desktop: dict[str, str] = {}  # per-channel desktop (and mobile) level, when one is set
        self.ext: set[str] = set()
        self.n = 0
        self.calls = []

    def sec(self, sid):
        return next(s for s in self.sections if s["id"] == sid)

    def call(self, method, **p):
        self.calls.append((method, p))
        if method == "users.channelSections.list":
            out = []
            for i, s in enumerate(self.sections):
                nxt = self.sections[i + 1]["id"] if i + 1 < len(self.sections) else ""
                out.append({"channel_section_id": s["id"], "name": s["name"], "emoji": s["emoji"], "type": s["type"],
                            "next_channel_section_id": nxt, "channel_ids_page": {"channel_ids": list(s["ch"])}})
            out.reverse()  # list order is not sidebar order
            return {"ok": True, "channel_sections": out}
        if method == "users.conversations":
            return {"ok": True, "channels": [{"id": k, "name": v, "is_ext_shared": k in self.ext} for k, v in self.convs.items()]}
        if method == "users.prefs.get":
            channels = {c: {"muted": c in self.muted, **({"desktop": d, "mobile": d} if (d := self.desktop.get(c)) else {})}
                        for c in self.convs if c in self.muted or c in self.desktop}
            return {"ok": True, "prefs": {"all_notifications_prefs": json.dumps(
                {"global": {"global_desktop": "everything"}, "channels": channels})}}
        if method == "users.channelSections.create":
            assert "emoji" in p
            self.n += 1
            sid = f"Lnew{self.n}"
            idx = next(i for i, s in enumerate(self.sections) if s["type"] == "channels")
            self.sections.insert(idx, dict(id=sid, name=p["name"], emoji=p["emoji"], type="standard", ch=[]))
            return {"ok": True, "channel_section_id": sid}
        if method == "users.channelSections.set":
            s = self.sec(p["channel_section_id"])
            s["name"], s["emoji"] = p["name"], p["emoji"]
            if nxt := p.get("next_channel_section_id"):
                self.sections.remove(s)
                self.sections.insert(self.sections.index(self.sec(nxt)), s)
            return {"ok": True}
        if method == "users.channelSections.delete":
            self.sections.remove(self.sec(p["channel_section_id"]))
            return {"ok": True}
        if method == "users.channelSections.channels.bulkUpdate":
            for r in json.loads(p.get("remove", "[]")):
                s = self.sec(r["channel_section_id"])
                s["ch"] = [c for c in s["ch"] if c not in r["channel_ids"]]
            for r in json.loads(p["insert"]):
                s = self.sec(r["channel_section_id"])
                if s["type"] != "standard":
                    raise SlackError(method, "cannot_modify_special_sections")
                s["ch"] += r["channel_ids"]
            return {"ok": True}
        if method == "users.prefs.setNotifications":
            assert p["global"] == "false"
            if p["name"] == "muted":
                (self.muted.add if p["value"] == "true" else self.muted.discard)(p["channel_id"])
            elif p["value"] == "default":
                raise SlackError(method, "internal_error")  # as the real one answers
            elif p["name"] == "desktop":
                self.desktop[p["channel_id"]] = p["value"]
            return {"ok": True}
        if method == "conversations.leave":
            del self.convs[p["channel"]]
            return {"ok": True}
        raise AssertionError(method)

    def assignment(self):
        return {c: s["name"] for s in self.sections if s["type"] == "standard" for c in s["ch"]}

    def order(self):
        return [s["name"] for s in self.sections if s["type"] == "standard"]
