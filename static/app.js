// The open list. Everything an asker wrote is set as text (textContent), never as HTML, and the
// one link shown is an approval's, which the server only accepts as https.
"use strict";

const tokenKey = "krisis-owner-token";
const $ = (id) => document.getElementById(id);

function token() {
  return localStorage.getItem(tokenKey);
}

// Signed in through the identity provider, the session is a cookie the browser sends by itself;
// a token, where there is no sign-in, goes in the header.
async function api(method, path, body) {
  const headers = body === undefined ? {} : { "Content-Type": "application/json" };
  if (token()) headers.Authorization = "Bearer " + token();
  const res = await fetch("/api/" + path, {
    method,
    headers,
    body: body === undefined ? undefined : JSON.stringify(body),
  });
  const data = await res.json().catch(() => ({}));
  // 401: not signed in, or no such token; 403 on the list: a token, but not the owner's. A
  // stored token that no longer works is forgotten, and the request tried once more without it,
  // which a session may answer.
  if (res.status === 401 || (res.status === 403 && path === "decisions")) {
    if (token()) {
      localStorage.removeItem(tokenKey);
      return api(method, path, body);
    }
    showSignin(data.signIn);
    throw new Error("sign in again");
  }
  if (!res.ok) throw new Error(data.error || res.statusText);
  return data;
}

function showError(e) {
  $("error").textContent = e ? String(e.message || e) : "";
  $("error").hidden = !e;
}

// Where the server names a sign-in, a link to it; else the box for a token.
function showSignin(signIn) {
  if (signIn) {
    $("signin-link").href = signIn;
    $("signin-link").hidden = false;
  } else {
    $("signin").hidden = false;
  }
  $("signout").hidden = true;
  $("list").replaceChildren();
  $("count").textContent = "";
}

function age(seconds) {
  const d = Math.max(0, Date.now() / 1000 - seconds);
  if (d < 3600) return Math.round(d / 60) + " min";
  if (d < 86400) return Math.round(d / 3600) + " h";
  return Math.round(d / 86400) + " d";
}

function when(seconds) {
  return new Date(seconds * 1000).toLocaleString();
}

function render(decision) {
  const li = $("item").content.firstElementChild.cloneNode(true);
  li.querySelector(".kind").textContent = decision.kind;
  li.querySelector(".title").textContent = decision.title;
  const meta = [decision.source, age(decision.asked_at) + " ago"];
  if (decision.due !== null) meta.push("due " + when(decision.due));
  li.querySelector(".meta").textContent = meta.join(" · ");
  li.querySelector(".body").textContent = decision.body;

  if (decision.kind === "approval") {
    const a = li.querySelector(".link");
    if (/^https:\/\//.test(decision.link)) {
      a.href = decision.link;
      a.textContent = decision.link;
    }
    li.querySelector(".approval").hidden = false;
    return li;
  }

  const form = li.querySelector(".answer");
  const options = li.querySelector(".options");
  const text = li.querySelector(".text");
  form.hidden = false;
  if (decision.options.length === 0) {
    options.hidden = true;
    text.hidden = false;
    text.required = true;
  } else {
    for (const option of decision.options) {
      const label = document.createElement("label");
      const input = document.createElement("input");
      input.type = "radio";
      input.name = "option-" + decision.id;
      input.value = option;
      input.required = true;
      label.append(input, " ", option);
      options.append(label);
    }
  }
  form.addEventListener("submit", async (event) => {
    event.preventDefault();
    const chosen = form.querySelector("input[type=radio]:checked");
    const answer = decision.options.length === 0 ? text.value : chosen && chosen.value;
    try {
      await api("POST", "decisions/" + decision.id + "/answer",
        { revision: decision.revision, answer });
      showError(null);
    } catch (e) {
      showError(e);
    }
    refresh();
  });
  return li;
}

async function refresh() {
  try {
    const { decisions } = await api("GET", "decisions");
    const open = new Set(
      [...document.querySelectorAll("details[open]")].map((d) => d.dataset.id));
    const items = decisions.map((d) => {
      const li = render(d);
      const details = li.querySelector("details");
      details.dataset.id = d.id;
      details.open = open.has(d.id);
      return li;
    });
    $("list").replaceChildren(...items);
    $("signin-link").hidden = true;
    $("signin").hidden = true;
    // A session can be ended here; a token is ended by forgetting it.
    const me = await api("GET", "me");
    $("signout").hidden = !me.session;
    $("empty").hidden = decisions.length > 0;
    $("count").textContent = decisions.length ? String(decisions.length) : "";
    document.title = decisions.length ? "(" + decisions.length + ") krisis" : "krisis";
  } catch (e) {
    showError(e);
  }
}

$("signin").addEventListener("submit", (event) => {
  event.preventDefault();
  localStorage.setItem(tokenKey, $("token").value);
  $("token").value = "";
  $("signin").hidden = true;
  refresh();
});

$("signout").addEventListener("click", async () => {
  try {
    await api("DELETE", "session");
  } catch (e) {
    // Signed out either way: the page forgets the session below.
  }
  showSignin("/login");
});

// Kept current while shown, except while a decision is open: rebuilding the list would throw
// away an answer being written. Server-sent events replace this later.
function refreshIfIdle() {
  if (!document.hidden && !document.querySelector("details[open]")) refresh();
}

refresh();
setInterval(refreshIfIdle, 15000);
document.addEventListener("visibilitychange", refreshIfIdle);
