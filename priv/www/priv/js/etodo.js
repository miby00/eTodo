(function () {
  "use strict";
  var status = document.getElementById("secret-status");
  function report(message) {
    if (status) {
      status.textContent = message;
    }
  }
  document.querySelectorAll("[data-secret-reveal]").forEach(function (button) {
    button.addEventListener("click", function () {
      var input = document.getElementById(button.dataset.secretReveal);
      input.type = input.type === "password" ? "text" : "password";
    });
  });
  document.querySelectorAll("[data-secret-copy]").forEach(function (button) {
    button.addEventListener("click", function () {
      var input = document.getElementById(button.dataset.secretCopy);
      if (!navigator.clipboard || !navigator.clipboard.writeText) {
        report("Clipboard access is unavailable. Use HTTPS and allow clipboard access.");
        return;
      }
      navigator.clipboard.writeText(input.value).then(function () {
        report("Copied. Clipboard history may retain this secret.");
      }, function () {
        report("Could not copy the secret. Check browser clipboard permissions.");
      });
    });
  });
  document.querySelectorAll("[data-vault-confirm]").forEach(function (button) {
    button.addEventListener("click", function (event) {
      if (!window.confirm(button.dataset.vaultConfirm)) {
        event.preventDefault();
      }
    });
  });
  if (document.body.hasAttribute("data-desktop") ||
      document.querySelector('input[name="username"]')) {
    return;
  }
  var channel = window.BroadcastChannel ? new BroadcastChannel("etodo-vault") : null;
  var unlocked = false;
  var expired = false;
  var expiresAt = 0;
  var countdowns = Array.from(document.querySelectorAll("[data-vault-remaining]"), function (node) {
    return {node: node, until: Date.now() + Number(node.dataset.vaultRemaining) * 1000};
  });
  function updateCountdowns() {
    countdowns.forEach(function (timer) {
      var left = Math.max(0, Math.ceil((timer.until - Date.now()) / 1000));
      timer.node.textContent = "Unlocked - locks in " + Math.floor(left / 60) +
        ":" + String(left % 60).padStart(2, "0");
      if (left === 0) { lockView(); }
    });
  }
  if (countdowns.length) {
    updateCountdowns();
    window.setInterval(updateCountdowns, 1000);
  }
  function containsProtectedContent() {
    return countdowns.length || document.getElementById("task-secret") ||
      document.querySelector('[data-protected-task="true"]');
  }
  function scrub() {
    document.querySelectorAll("input,textarea").forEach(function (input) {
      input.value = "";
    });
    document.body.replaceChildren(document.createTextNode("Protected lists locked."));
  }
  function lockView() {
    if (!expired) {
      expired = true;
      var list = document.getElementById("todo-items");
      var section = document.querySelector("#selected-list h2");
      var name = section ? section.textContent :
        list && countdowns.length ? list.dataset.list : "";
      scrub();
      window.location.replace(name ? "/protected?list=" + encodeURIComponent(name) :
        "/protected");
    }
  }
  window.addEventListener("etodo-vaults-changed", lockView);
  if (channel) {
    channel.onmessage = function () { lockView(); };
    if (document.body.dataset.vaultLocked === "true") {
      channel.postMessage("locked");
    }
  }
  window.addEventListener("pagehide", function () {
    if (unlocked || containsProtectedContent()) {
      scrub();
    }
  });
  function checkExpiry() {
    if (expiresAt && Date.now() >= expiresAt) {
      lockView();
    }
  }
  window.addEventListener("focus", checkExpiry);
  document.addEventListener("visibilitychange", checkExpiry);
  window.addEventListener("pageshow", function (event) {
    if (event.persisted) {
      window.location.reload();
    }
  });
  fetch("/protected/session", { credentials: "same-origin", cache: "no-store" })
    .then(function (response) {
      if (response.ok) {
        return response.json();
      }
      return null;
    })
    .then(function (data) {
      if (data && data.remaining > 0) {
        unlocked = true;
        expiresAt = Date.now() + data.remaining * 1000;
        window.setTimeout(lockView, data.remaining * 1000);
      } else if (containsProtectedContent()) {
        lockView();
      }
    })
    .catch(function () {
      if (containsProtectedContent()) {
        scrub();
        document.body.textContent =
          "Could not verify protected-list access. Reload to continue.";
      }
    });
})();

// After a restart of eTodo the session is gone. Any background request
// answered with 401, or a live update stream that is refused, sends the
// browser to the login page instead of leaving a page that silently stops
// updating.
(function () {
  "use strict";
  if (!window.fetch || window.location.pathname === "/login" ||
      document.body.hasAttribute("data-desktop")) {
    return;
  }
  var leaving = false;
  function signedOut() {
    if (!leaving) {
      leaving = true;
      window.location.assign("/");
    }
  }
  var originalFetch = window.fetch;
  window.fetch = function () {
    return originalFetch.apply(this, arguments).then(function (response) {
      if (response.status === 401) {
        signedOut();
      }
      return response;
    });
  };
  // An EventSource gives up (CLOSED) when it is refused, for example with
  // 401; ask the server whether the session is still valid.
  if (window.EventSource) {
    var OriginalEventSource = window.EventSource;
    var WrappedEventSource = function (url, options) {
      var source = new OriginalEventSource(url, options);
      source.addEventListener("error", function () {
        if (source.readyState === OriginalEventSource.CLOSED) {
          window.fetch("/status.json", {
            credentials: "same-origin",
            cache: "no-store"
          }).catch(function () {});
        }
      });
      return source;
    };
    WrappedEventSource.prototype = OriginalEventSource.prototype;
    WrappedEventSource.CONNECTING = OriginalEventSource.CONNECTING;
    WrappedEventSource.OPEN = OriginalEventSource.OPEN;
    WrappedEventSource.CLOSED = OriginalEventSource.CLOSED;
    window.EventSource = WrappedEventSource;
  }
})();

(function () {
  "use strict";

  function localDateKey(date) {
    return date.getFullYear() + "-" +
      String(date.getMonth() + 1).padStart(2, "0") + "-" +
      String(date.getDate()).padStart(2, "0");
  }

  function datePart(value) {
    var match = /^(\d{4}-\d{2}-\d{2})(?:$|[ T])/.exec(value || "");
    return match ? match[1] : "";
  }

  function decorateDates(root) {
    var now = new Date();
    var today = localDateKey(now);
    var todayTimestamp = Date.UTC(
      now.getFullYear(),
      now.getMonth(),
      now.getDate()
    );

    root.querySelectorAll("[data-due-date]").forEach(function (chip) {
      var due = datePart(chip.getAttribute("data-due-date"));
      if (due) {
        chip.classList.toggle("etodo-chip-overdue", due < today);
        chip.classList.toggle("etodo-chip-due-today", due === today);
      }
    });

    root.querySelectorAll("[data-created-date]").forEach(function (created) {
      var date = datePart(created.getAttribute("data-created-date"));
      var timestamp = Date.parse(date + "T00:00:00Z");
      var age = created.querySelector("[data-created-age]");
      if (!date || !Number.isFinite(timestamp) || !age) {
        return;
      }
      var days = Math.floor((todayTimestamp - timestamp) / 86400000);
      if (days < 0) {
        return;
      }
      var label;
      if (days === 0) {
        label = "today";
      } else if (days === 1) {
        label = "yesterday";
      } else if (days < 30) {
        label = days + " days ago";
      } else if (days < 365) {
        var months = Math.floor(days / 30);
        label = months + (months === 1 ? " month ago" : " months ago");
      } else {
        var years = Math.floor(days / 365);
        label = years + (years === 1 ? " year ago" : " years ago");
      }
      age.textContent = label;
      created.classList.toggle("etodo-created-old", days >= 30);
    });
  }

  decorateDates(document);
  document.addEventListener("etodo-task-added", function (event) {
    decorateDates(event.detail);
  });
})();

(function () {
  "use strict";

  function updateCount() {
    var count = document.getElementById("todo-count");
    if (count) {
      var visible = document.querySelectorAll(
        "#todo-items > li[data-uid]:not([hidden])"
      ).length;
      count.textContent = visible + " shown";
    }
  }

  var listSelect = document.getElementById("todo-list");
  if (listSelect && listSelect.form) {
    listSelect.addEventListener("change", function () {
      listSelect.form.submit();
    });
  }

  var filterBox = document.getElementById("todo-filter");
  if (filterBox) {
    var applyFilter = function () {
      var words = filterBox.value.toLowerCase().split(/\s+/).filter(Boolean);
      document
        .querySelectorAll("#todo-items > li[data-uid]")
        .forEach(function (item) {
          var text = (item.getAttribute("data-search") || "").toLowerCase();
          item.hidden = !words.every(function (word) {
            return text.indexOf(word) !== -1;
          });
        });
      updateCount();
    };
    filterBox.addEventListener("input", applyFilter);
    applyFilter();
  }

  function renderMarkdownPreview(editor) {
    var textarea = editor.querySelector("[data-markdown-text]");
    var preview = editor.querySelector("[data-markdown-preview]");
    var form = editor.closest("form");
    var csrf = form && form.querySelector('input[name="csrf"]');
    if (!textarea || !preview || !form) {
      return;
    }
    if (editor.closest('[data-protected-task="true"]')) {
      preview.textContent = textarea.value;
      return;
    }
    var request = (preview.markdownRequest || 0) + 1;
    preview.markdownRequest = request;
    preview.textContent = "Loading preview…";
    var body = new URLSearchParams();
    body.set("text", textarea.value);
    if (csrf) {
      body.set("csrf", csrf.value);
    }
    fetch("/todo/markdown-preview", {
      method: "POST",
      credentials: "same-origin",
      headers: { "Content-Type": "application/x-www-form-urlencoded" },
      body: body.toString()
    })
      .then(function (response) {
        if (!response.ok) {
          throw new Error("HTTP " + response.status);
        }
        return response.text();
      })
      .then(function (html) {
        if (preview.markdownRequest === request) {
          preview.innerHTML = html;
        }
      })
      .catch(function () {
        if (preview.markdownRequest === request) {
          preview.textContent = "Could not load Markdown preview.";
        }
      });
  }

  document.addEventListener("click", function (event) {
    var button = event.target.closest("[data-markdown-mode]");
    if (!button) {
      return;
    }
    var editor = button.closest("[data-markdown-editor]");
    if (!editor) {
      return;
    }
    var textarea = editor.querySelector("[data-markdown-text]");
    var preview = editor.querySelector("[data-markdown-preview]");
    var showPreview = button.getAttribute("data-markdown-mode") === "preview";
    textarea.hidden = showPreview;
    preview.hidden = !showPreview;
    editor.querySelectorAll("[data-markdown-mode]").forEach(function (mode) {
      var selected = mode === button;
      mode.setAttribute("aria-pressed", selected ? "true" : "false");
      mode.classList.toggle("btn-secondary", selected);
      mode.classList.toggle("btn-outline-secondary", !selected);
    });
    if (showPreview) {
      renderMarkdownPreview(editor);
    }
  });

  document.addEventListener("submit", function (event) {
    var form = event.target;
    if (form.classList && form.classList.contains("etodo-delete-form")) {
      if (!window.confirm("Delete this task permanently?")) {
        event.preventDefault();
        return;
      }
      event.preventDefault();
      var button = document.querySelector(
        'button[form="' + form.id + '"][type=submit]'
      );
      var card = document.getElementById("task-" + form.elements.uid.value);
      button.disabled = true;
      fetch(form.action, {
        method: "POST",
        credentials: "same-origin",
        headers: {
          "Content-Type": "application/x-www-form-urlencoded",
          "X-Etodo-Fetch": "1"
        },
        body: new URLSearchParams(new FormData(form)).toString()
      })
        .then(function (response) {
          if (!response.ok) {
            throw new Error("HTTP " + response.status);
          }
          card.remove();
          document.dispatchEvent(new CustomEvent("etodo-task-removed", {
            detail: form.elements.uid.value
          }));
          var tasks = document.querySelectorAll("#todo-items > li[data-uid]");
          updateCount();
          if (tasks.length === 0) {
            var empty = document.createElement("li");
            empty.className =
              "card border-0 shadow-sm text-center etodo-empty-state";
            var body = document.createElement("div");
            body.className = "card-body p-4 p-md-5";
            var mark = document.createElement("div");
            mark.className = "etodo-empty-mark mb-3";
            mark.textContent = "\u2713";
            var heading = document.createElement("h3");
            heading.className = "h5 fw-semibold";
            heading.textContent = "All clear";
            var message = document.createElement("p");
            message.className = "text-body-secondary mb-0";
            message.textContent = "There are no todos in this list yet.";
            body.append(mark, heading, message);
            empty.append(body);
            document.getElementById("todo-items").append(empty);
          }
        })
        .catch(function () {
          button.disabled = false;
          window.alert("Could not delete the task. Please try again.");
        });
      return;
    }
    if (!form.classList || !form.classList.contains("etodo-done-form")) {
      return;
    }
    event.preventDefault();

    var done = form.elements["done"];
    var wantDone = done.value === "true";
    var button = form.querySelector(".etodo-check");
    var title = form.parentNode.querySelector(".etodo-title");
    button.disabled = true;

    fetch(form.action, {
      method: "POST",
      credentials: "same-origin",
      headers: {
        "Content-Type": "application/x-www-form-urlencoded",
        "X-Etodo-Fetch": "1"
      },
      body: new URLSearchParams(new FormData(form)).toString()
    })
      .then(function (response) {
        if (!response.ok) {
          throw new Error("HTTP " + response.status);
        }
        return response.text();
      })
      .then(function (doneTime) {
        var card = form.closest("li");
        var setField = function (name, text) {
          var cell = card.querySelector('[data-field="' + name + '"]');
          if (cell) {
            cell.textContent = text || "";
            var detail = cell.closest("[data-detail]");
            if (detail) {
              detail.hidden = !text;
            }
            if (name === "status") {
              cell.classList.remove(
                "etodo-chip-status-planning",
                "etodo-chip-status-progress",
                "etodo-chip-status-done",
                "etodo-chip-status-other"
              );
              var statusClass = {
                "Planning": "etodo-chip-status-planning",
                "In progress": "etodo-chip-status-progress",
                "Done": "etodo-chip-status-done"
              }[text] || "etodo-chip-status-other";
              cell.classList.add(statusClass);
            }
          }
        };
        setField("status", wantDone ? "Done" : "Planning");
        setField("done-time", wantDone ? doneTime : "");
        button.classList.toggle("etodo-check-on", wantDone);
        button.setAttribute("aria-checked", wantDone ? "true" : "false");
        var label = wantDone ? "Mark as not done" : "Mark as done";
        button.setAttribute("aria-label", label);
        button.title = label;
        button.textContent = wantDone ? "\u2713" : "";
        title.classList.toggle("etodo-done", wantDone);
        done.value = wantDone ? "false" : "true";
        button.disabled = false;
      })
      .catch(function () {
        // Fall back to a normal form post, which reloads the page.
        form.submit();
      });
  });
})();

(function () {
  var page = document.getElementById("status-page");
  if (!page) {
    return;
  }
  var filled = false;
  var set = function (id, text) {
    document.getElementById(id).textContent = text;
  };
  var pad = function (n) {
    return (n < 10 ? "0" : "") + n;
  };
  var show = function (data) {
    document.body.className =
      "etodo-status etodo-status-" +
      String(data.status).toLowerCase().replace(/[^a-z]+/g, "-") +
      (data.pomodoro_break ? " etodo-status-break" : "");
    set("status-user", data.user);
    var form = document.getElementById("status-form");
    if (form && !filled) {
      filled = true;
      var choice = form.querySelector(
        'input[name="status"][value="' + data.status + '"]',
      );
      if (choice) {
        choice.checked = true;
      }
      document.getElementById("status-message").value = data.status_msg;
    }
    var toggle = document.getElementById("pomodoro-toggle");
    if (toggle && !toggle.disabled) {
      toggle.checked = !!data.team_pomodoro;
    }
    set("status-state", data.status);
    set("status-msg", data.status_msg);
    set("status-timer-desc", data.timer_desc);
    var s = data.timer;
    set(
      "status-timer",
      s > 0
        ? (s >= 3600 ? pad(Math.floor(s / 3600)) + ":" : "") +
            pad(Math.floor(s / 60) % 60) + ":" + pad(s % 60)
        : "",
    );
  };
  var copy = document.getElementById("status-share-copy");
  if (copy) {
    copy.addEventListener("click", function () {
      var url = document.getElementById("status-share-link").href;
      var done = function (text) {
        copy.textContent = text;
        setTimeout(function () {
          copy.textContent = "Copy link";
        }, 2000);
      };
      if (navigator.clipboard) {
        navigator.clipboard.writeText(url).then(
          function () {
            done("Copied");
          },
          function () {
            window.prompt("Copy this link:", url);
          },
        );
      } else {
        window.prompt("Copy this link:", url);
      }
    });
  }
  var toggle = document.getElementById("pomodoro-toggle");
  if (toggle) {
    // The switch saves right away; the next poll shows the new timer.
    toggle.addEventListener("change", function () {
      var form = toggle.form;
      var body = new URLSearchParams();
      body.set("csrf", form.elements.csrf.value);
      body.set("enabled", toggle.checked ? "true" : "false");
      toggle.disabled = true;
      fetch(form.action, {
        method: "POST",
        credentials: "same-origin",
        headers: { "X-Etodo-Fetch": "1" },
        body: body,
      })
        .then(function (response) {
          if (!response.ok) {
            throw new Error("HTTP " + response.status);
          }
        })
        .catch(function () {
          toggle.checked = !toggle.checked;
        })
        .then(function () {
          toggle.disabled = false;
          poll();
        });
    });
  }
  var poll = function () {
    fetch(page.getAttribute("data-url") || "/status.json", {
      credentials: "same-origin",
      cache: "no-store",
    })
      .then(function (response) {
        if (response.status === 401) {
          window.location.href = "/";
        }
        if (!response.ok) {
          throw new Error("HTTP " + response.status);
        }
        return response.json();
      })
      .then(show)
      .catch(function () {
        set("status-state", "Not connected");
      });
  };
  poll();
  setInterval(poll, 1000);
})();

(function () {
  var pickerOf = function (element) {
    return element.closest ? element.closest(".etodo-list-picker") : null;
  };
  var updateSummary = function (picker) {
    var names = [];
    picker
      .querySelectorAll(".etodo-list-option input[type=checkbox]")
      .forEach(function (box) {
        if (box.checked) {
          names.push(box.value);
        }
      });
    picker.querySelector(".etodo-list-summary").textContent =
      "In: " + names.join(", ");
  };
  document.addEventListener("input", function (event) {
    if (!event.target.classList.contains("etodo-list-filter")) {
      return;
    }
    var picker = pickerOf(event.target);
    var words = event.target.value.toLowerCase().split(/\s+/).filter(Boolean);
    picker.querySelectorAll(".etodo-list-option").forEach(function (option) {
      var name = option.textContent.toLowerCase();
      var show = words.every(function (word) {
        return name.indexOf(word) !== -1;
      });
      option.classList.toggle("d-none", !show);
    });
  });
  document.addEventListener("change", function (event) {
    var picker = pickerOf(event.target);
    if (picker && event.target.type === "checkbox") {
      updateSummary(picker);
    }
  });
  document.addEventListener("keydown", function (event) {
    // Enter in the filter box must not submit the form.
    if (event.key === "Enter" && event.target.classList.contains("etodo-list-filter")) {
      event.preventDefault();
    }
  });
})();

(function () {
  "use strict";
  var panels = document.querySelector("main.panels");
  if (!panels) {
    return;
  }
  var tabs = document.querySelectorAll(".kinds a[href^='#']");
  var shown = null;
  var current = function () {
    var index = Math.round(panels.scrollLeft / Math.max(panels.clientWidth, 1));
    return panels.children[Math.min(index, panels.children.length - 1)];
  };
  var markTab = function () {
    var panel = current();
    if (panel && window.location.hash !== "#" + panel.id) {
      history.replaceState(null, "", "#" + panel.id);
    }
    if (panel && panel.id !== shown) {
      shown = panel.id;
      document.dispatchEvent(new CustomEvent("etodo-panel", { detail: shown }));
    }
    tabs.forEach(function (tab) {
      if (panel && tab.getAttribute("href") === "#" + panel.id) {
        tab.setAttribute("aria-current", "page");
      } else {
        tab.removeAttribute("aria-current");
      }
    });
  };
  var initial = document.getElementById(
    window.location.hash.slice(1) || panels.getAttribute("data-selected")
  );
  if (initial && initial.parentElement === panels) {
    panels.scrollLeft = initial.offsetLeft;
  }
  markTab();
  panels.addEventListener("scroll", function () {
    window.requestAnimationFrame(markTab);
  }, { passive: true });
  tabs.forEach(function (tab) {
    tab.addEventListener("click", function (event) {
      var panel = document.getElementById(tab.getAttribute("href").slice(1));
      if (panel) {
        event.preventDefault();
        panels.scrollTo({ left: panel.offsetLeft, behavior: "smooth" });
        history.replaceState(null, "", "#" + panel.id);
      }
    });
  });
})();

(function () {
  "use strict";
  // Page-level swipe: body data-swipe-next/data-swipe-prev hold the targets.
  var body = document.body;
  if (!body || !("ontouchstart" in window)) {
    return;
  }
  var start = null;
  var scrollState = function (element) {
    var found = [];
    for (var node = element; node && node !== body; node = node.parentElement) {
      var overflow = window.getComputedStyle(node).overflowX;
      if ((overflow === "auto" || overflow === "scroll") &&
          node.scrollWidth > node.clientWidth + 1) {
        found.push({
          back: node.scrollLeft > 1,
          forward: node.scrollLeft + node.clientWidth < node.scrollWidth - 1
        });
      }
    }
    return found;
  };
  document.addEventListener("touchstart", function (event) {
    var target = event.target;
    if (event.touches.length !== 1 ||
        target.closest("input, textarea, select, [contenteditable]")) {
      start = null;
      return;
    }
    var touch = event.touches[0];
    start = {
      x: touch.clientX,
      y: touch.clientY,
      time: Date.now(),
      scrollers: scrollState(target)
    };
  }, { passive: true });
  document.addEventListener("touchend", function (event) {
    var swipe = start;
    start = null;
    if (!swipe) {
      return;
    }
    var touch = event.changedTouches[0];
    var dx = touch.clientX - swipe.x;
    var dy = touch.clientY - swipe.y;
    if (Math.abs(dx) < 80 || Math.abs(dx) < 2 * Math.abs(dy) ||
        Date.now() - swipe.time > 800) {
      return;
    }
    var forward = dx < 0;
    // Let horizontally scrollable content (panels, tables) take the swipe first.
    var inner = swipe.scrollers.some(function (state) {
      return forward ? state.forward : state.back;
    });
    var target = body.getAttribute(forward ? "data-swipe-next" : "data-swipe-prev");
    if (!inner && target) {
      window.location.href = target;
    }
  }, { passive: true });
})();

(function () {
  "use strict";
  // Some browsers (notably Safari with a self-signed certificate) never
  // manage to open the stream; stop retrying so the server isn't spammed.
  window.etodoEvents = function (handlers) {
    if (!window.EventSource) {
      if (handlers.fallback) {
        handlers.fallback();
      }
      return null;
    }
    var opened = false;
    var failures = 0;
    var events = new EventSource("/events");
    events.addEventListener("vaults", function () {
      window.dispatchEvent(new Event("etodo-vaults-changed"));
    });
    Object.keys(handlers).forEach(function (name) {
      if (name !== "fallback") {
        events.addEventListener(name, handlers[name]);
      }
    });
    events.addEventListener("open", function () {
      opened = true;
      failures = 0;
    });
    events.addEventListener("error", function () {
      failures += 1;
      if (!opened && failures >= 3) {
        events.close();
        if (handlers.fallback) {
          handlers.fallback();
        }
      }
    });
    return events;
  };
})();

(function () {
  "use strict";
  if (document.body.dataset.protectedPage === "true" && window.etodoEvents) {
    window.etodoEvents({});
  }
})();

(function () {
  "use strict";
  // Viewing the messages page marks everything up to "seen" as read.
  var seenKey = "etodo-messages-seen";
  var onMessages = !!document.querySelector("main.panels");
  var button = document.querySelector("a.etodo-header-button[href^='/messages']");
  if ((!onMessages && !button) || document.body.hasAttribute("data-desktop")) {
    return;
  }
  var baseTitle = document.title;
  var loaded = null;
  var draft = document.querySelector(".composer textarea");
  var typing = function () {
    return !!draft && (draft.value.trim() !== "" || document.activeElement === draft);
  };
  if (draft && !("ontouchstart" in window)) {
    draft.addEventListener("keydown", function (event) {
      if (event.key === "Enter" && !event.shiftKey && !event.isComposing) {
        event.preventDefault();
        if (draft.value.trim() !== "") {
          draft.form.requestSubmit();
        }
      }
    });
  }
  var latestOf = function (data) {
    return Math.max(data.chat.latest, data.reminders.latest, data.system.latest);
  };
  var showBadge = function (count) {
    var badge = button.querySelector(".etodo-badge");
    if (count > 0) {
      if (!badge) {
        badge = document.createElement("span");
        badge.className = "etodo-badge";
        button.appendChild(badge);
      }
      badge.textContent = count > 99 ? "99+" : String(count);
      button.setAttribute("aria-label", "Messages, " + count + " new");
      document.title = "(" + count + ") " + baseTitle;
    } else {
      if (badge) {
        badge.remove();
      }
      button.setAttribute("aria-label", "Messages");
      document.title = baseTitle;
    }
  };
  var poll = function () {
    var stored = window.localStorage.getItem(seenKey);
    var since = stored === null ? 0 : Number(stored);
    fetch("/messages.json?since=" + since, {
      credentials: "same-origin",
      cache: "no-store"
    })
      .then(function (response) {
        if (!response.ok) {
          throw new Error("HTTP " + response.status);
        }
        return response.json();
      })
      .then(function (data) {
        var latest = latestOf(data);
        if (onMessages) {
          window.localStorage.setItem(seenKey, String(latest));
          if (loaded === null) {
            loaded = latest;
          } else if (latest !== loaded && !typing()) {
            window.location.reload();
          }
        } else if (stored === null) {
          // First visit: start counting from now instead of flagging history.
          window.localStorage.setItem(seenKey, String(latest));
        } else {
          showBadge(data.chat["new"] + data.reminders["new"] + data.system["new"]);
        }
      })
      .catch(function () {});
  };
  poll();
  // The server pushes "messages" events; polling is only a safety net.
  window.etodoEvents({
    messages: poll,
    open: poll,
    fallback: function () {
      window.setInterval(poll, 15000);
    }
  });
  document.addEventListener("visibilitychange", function () {
    if (document.visibilityState === "visible") {
      poll();
    }
  });
  window.setInterval(poll, 60000);
})();

(function () {
  "use strict";
  // Messages view of the desktop client. Recipients are chosen in the
  // client; the page sends, previews and reloads its timelines on push.
  if (document.body.getAttribute("data-desktop") !== "messages") {
    return;
  }
  var form = document.querySelector("form.composer");
  var draft = form.elements.value;
  var preview = form.querySelector(".composer-preview");
  var previewButton = form.querySelector("[data-action=preview]");
  var status = form.querySelector(".composer-status");
  var send = form.querySelector("button[type=submit]");
  var typingSent = false;
  var errors = {
    no_recipient: "Pick a recipient in the list to the left.",
    too_long: "The message is too long.",
    unavailable: "eTodo is busy, try again."
  };

  var post = function (action, value) {
    return fetch("/messages/" + action, {
      method: "POST",
      credentials: "same-origin",
      headers: { "Content-Type": "application/x-www-form-urlencoded" },
      body: new URLSearchParams({
        csrf: form.elements.csrf.value,
        value: value || ""
      }).toString()
    }).then(function (response) {
      return response.text().then(function (text) {
        if (!response.ok) {
          throw new Error(text);
        }
        return text;
      });
    });
  };

  var refresh = function () {
    fetch("/messages/fragment" + window.location.search, {
      credentials: "same-origin",
      cache: "no-store"
    })
      .then(function (response) {
        return response.ok ? response.json() : null;
      })
      .then(function (data) {
        if (!data) {
          return;
        }
        ["chat", "reminders", "system"].forEach(function (kind) {
          var scroll = document.querySelector("#" + kind + " .panel-scroll");
          if (scroll && typeof data[kind] === "string") {
            scroll.innerHTML = data[kind];
          }
          var count = document.querySelector(
            '.tab-count[data-kind="' + kind + '"]'
          );
          if (count) {
            var n = data.counts[kind];
            count.textContent = n > 0 ? String(n) : "";
          }
        });
      })
      .catch(function () {});
  };

  window.etodoEvents({
    messages: refresh,
    counts: refresh,
    recipients: function () {
      status.textContent = "";
    },
    fallback: function () {
      window.setInterval(refresh, 15000);
    }
  });

  document.addEventListener("etodo-panel", function (event) {
    post("viewing", event.detail).catch(function () {});
  });

  var insert = function (text) {
    draft.focus();
    draft.setRangeText(text, draft.selectionStart, draft.selectionEnd, "end");
    draft.dispatchEvent(new Event("input"));
  };

  var hidePreview = function () {
    preview.hidden = true;
    preview.textContent = "";
    previewButton.setAttribute("aria-pressed", "false");
  };

  form.querySelector(".composer-tools").addEventListener("click", function (event) {
    var tool = event.target.closest("button");
    if (!tool) {
      return;
    }
    if (tool.hasAttribute("data-insert")) {
      insert(tool.getAttribute("data-insert"));
    } else if (tool.getAttribute("data-action") === "linkfile") {
      post("linkfile")
        .then(function (link) {
          if (link) {
            insert(link);
          }
        })
        .catch(function () {});
    } else if (!preview.hidden) {
      hidePreview();
    } else if (draft.value.trim() !== "") {
      post("preview", draft.value)
        .then(function (html) {
          // Rendered and sanitized by eTodo, like the timelines.
          preview.innerHTML = html;
          preview.hidden = false;
          previewButton.setAttribute("aria-pressed", "true");
        })
        .catch(function () {});
    }
  });

  draft.addEventListener("input", function () {
    status.textContent = "";
    if (!preview.hidden) {
      hidePreview();
    }
    if (!typingSent && draft.value.trim() !== "") {
      typingSent = true;
      post("typing").catch(function () {});
    }
  });

  draft.addEventListener("keydown", function (event) {
    if (event.key === "Enter" && !event.shiftKey && !event.isComposing) {
      event.preventDefault();
      form.requestSubmit();
    }
  });

  form.addEventListener("submit", function (event) {
    event.preventDefault();
    if (draft.value.trim() === "" || send.disabled) {
      return;
    }
    send.disabled = true;
    status.textContent = "";
    post("send", draft.value)
      .then(function () {
        draft.value = "";
        typingSent = false;
        hidePreview();
        refresh();
      })
      .catch(function (error) {
        status.textContent = errors[error.message] || "Could not send the message.";
      })
      .then(function () {
        send.disabled = false;
        draft.focus();
      });
  });
})();

(function () {
  "use strict";
  // Work log, Time log and Schedule reload when logged time or alarms change.
  if (document.body.getAttribute("data-live") !== "reports" || !window.EventSource) {
    return;
  }
  var pending = null;
  var busy = function () {
    var active = document.activeElement;
    return !!active && /^(INPUT|SELECT|TEXTAREA)$/.test(active.tagName);
  };
  var reload = function () {
    pending = null;
    if (busy() || document.visibilityState !== "visible") {
      pending = true;
      return;
    }
    window.location.reload();
  };
  var events = window.etodoEvents({
    reports: function () {
      window.clearTimeout(pending);
      pending = window.setTimeout(reload, 300);
    }
  });
  if (!events) {
    return;
  }
  document.addEventListener("visibilitychange", function () {
    if (pending === true && document.visibilityState === "visible") {
      reload();
    }
  });
  document.addEventListener("focusout", function () {
    if (pending === true) {
      window.setTimeout(reload, 0);
    }
  });
})();

// Some mobile browsers report a viewport height that includes the system
// navigation bar, so the page is sized from the visible viewport instead.
(function () {
  "use strict";

  var root = document.documentElement;

  function setHeight() {
    var viewport = window.visualViewport;
    var height = viewport ? viewport.height : window.innerHeight;
    root.style.setProperty("--app-height", Math.floor(height) + "px");
  }

  setHeight();
  window.addEventListener("resize", setHeight);
  window.addEventListener("orientationchange", setHeight);
  if (window.visualViewport) {
    window.visualViewport.addEventListener("resize", setHeight);
  }
})();

// The status button in the header shows the current status as a colored dot.
(function () {
  "use strict";

  var icon = document.getElementById("status-icon");
  if (!icon) {
    return;
  }

  var dots = { available: "🟢", busy: "🔴", away: "🌴" };

  function update() {
    fetch("/status.json", { credentials: "same-origin", cache: "no-store" })
      .then(function (response) {
        return response.ok ? response.json() : null;
      })
      .then(function (data) {
        if (data) {
          icon.textContent = dots[String(data.status).toLowerCase()] || "⚪";
        }
      })
      .catch(function () {});
  }

  update();
  if (window.EventSource) {
    // The server pushes a status event when the status changes. The stream
    // reconnects by itself, and the status is read again when it does.
    var events = new EventSource("/events");
    events.addEventListener("status", update);
    events.addEventListener("open", update);
  }
  document.addEventListener("visibilitychange", function () {
    if (!document.hidden) {
      update();
    }
  });
})();

// The quick-add bar posts the todo in the background and puts it at the top
// of the list, so the keyboard stays open on a phone and the next todo can be
// typed right away. A page reload shows the list in its normal sort order.
(function () {
  var quick = document.getElementById("quick-add");
  if (!quick || !window.fetch) {
    return;
  }
  var input = document.getElementById("quick-description");
  var button = quick.querySelector("button[type=submit]");
  var status = document.getElementById("quick-add-status");
  var busy = false;

  // Tapping + must not move the focus away from the input, or the phone
  // closes the keyboard.
  button.addEventListener("pointerdown", function (event) {
    event.preventDefault();
  });

  quick.addEventListener("submit", function (event) {
    event.preventDefault();
    var text = input.value.trim();
    if (text === "" || busy) {
      input.focus();
      return;
    }
    busy = true;
    button.disabled = true;
    status.textContent = "";
    fetch(quick.action, {
      method: "POST",
      credentials: "same-origin",
      headers: {
        "Content-Type": "application/x-www-form-urlencoded",
        "X-Etodo-Fetch": "1"
      },
      body: new URLSearchParams(new FormData(quick)).toString()
    })
      .then(function (response) {
        if (!response.ok) {
          throw new Error("HTTP " + response.status);
        }
        return response.text();
      })
      .then(function (html) {
        if (input.value.trim() === text) {
          input.value = "";
        }
        var items = document.getElementById("todo-items");
        var template = document.createElement("template");
        template.innerHTML = html.trim();
        var item = template.content.firstElementChild;
        if (items && item) {
          var empty = items.querySelector(".etodo-empty-state");
          if (empty) {
            empty.remove();
          }
          items.prepend(item);
          document.dispatchEvent(new CustomEvent("etodo-task-added", {
            detail: item
          }));
          // Applies the filter box to the new item and updates the count.
          var filter = document.getElementById("todo-filter");
          if (filter) {
            filter.dispatchEvent(new Event("input"));
          }
        }
      })
      .catch(function () {
        status.textContent = "Could not add the todo. Please try again.";
      })
      .then(function () {
        busy = false;
        button.disabled = false;
        input.focus();
      });
  });
})();

// "More options" is a separate form, so the quick-add bar is hidden while it
// is open. Otherwise Enter or + would create the todo without the options.
// The typed text moves between the quick-add bar and the description.
(function () {
  var details = document.getElementById("new-todo");
  var form = document.getElementById("new-todo-form");
  var description = document.getElementById("new-description");
  var quick = document.getElementById("quick-add");
  var quickInput = document.getElementById("quick-description");
  if (!details || !form || !description) {
    return;
  }
  details.addEventListener("toggle", function () {
    if (details.open) {
      if (quickInput && description.value.trim() === "") {
        description.value = quickInput.value;
      }
      if (quick) {
        quick.hidden = true;
      }
      description.focus();
    } else {
      if (quickInput && description.value.indexOf("\n") === -1) {
        quickInput.value = description.value;
      }
      if (quick) {
        quick.hidden = false;
      }
    }
  });
  description.addEventListener("input", function () {
    description.setCustomValidity("");
  });
  form.addEventListener("submit", function (event) {
    if (description.value.trim() !== "") {
      return;
    }
    event.preventDefault();
    var editor = description.closest("[data-markdown-editor]");
    var textMode = editor && editor.querySelector('[data-markdown-mode="text"]');
    if (description.hidden && textMode) {
      textMode.click();
    }
    description.setCustomValidity("Write a description for the todo.");
    description.reportValidity();
    description.focus();
  });
})();

// A link to #task-<uid> (for example "Open task" in a reminder) opens the
// details of that task.
(function () {
  var hash = window.location.hash;
  if (hash.indexOf("#task-") !== 0) {
    return;
  }
  var card = document.getElementById(hash.slice(1));
  var toggle = card && card.querySelector(".etodo-toggle");
  if (toggle) {
    toggle.checked = true;
    card.scrollIntoView({ block: "start" });
  }
})();

(function () {
  "use strict";
  var list = document.getElementById("todo-items");
  if (!list) {
    return;
  }

  var busy = false;
  var drag = null;
  var orderLoading = false;
  var orderPending = false;
  var orderVersion = 0;
  var orderQuery = new URLSearchParams({
    list: list.getAttribute("data-list"),
    all: list.getAttribute("data-show-all") === "true" ? "1" : "0"
  });
  // A task opened from a link stays visible when the order is refreshed.
  var keptTask = new URLSearchParams(window.location.search).get("task");
  if (keptTask) {
    orderQuery.set("task", keptTask);
  }

  function cards() {
    return Array.prototype.slice.call(
      list.querySelectorAll(":scope > li[data-uid]")
    );
  }

  function visibleCards() {
    return cards().filter(function (card) {
      return !card.hidden;
    });
  }

  function refreshControls() {
    var visible = visibleCards();
    visible.forEach(function (card, index) {
      card.querySelectorAll(".etodo-move-form").forEach(function (form) {
        var button = form.querySelector("[data-move-action]");
        var before = "";
        var disabled = false;
        switch (button.getAttribute("data-move-action")) {
          case "top":
            before = visible.length ? visible[0].getAttribute("data-uid") : "";
            disabled = index === 0;
            break;
          case "up":
            before = index > 0
              ? visible[index - 1].getAttribute("data-uid")
              : "";
            disabled = index === 0;
            break;
          case "down":
            before = index + 2 < visible.length
              ? visible[index + 2].getAttribute("data-uid")
              : "";
            disabled = index === visible.length - 1;
            break;
          case "bottom":
            disabled = index === visible.length - 1;
            break;
        }
        form.elements["before_uid"].value = before;
        button.disabled = disabled || busy;
      });
    });
  }

  function syncOrder() {
    if (!orderPending || orderLoading || busy || drag || document.hidden) {
      return;
    }
    orderPending = false;
    orderLoading = true;
    var version = orderVersion;
    fetch("/todo/order?" + orderQuery.toString(), {
      credentials: "same-origin",
      cache: "no-store"
    })
      .then(function (response) {
        if (!response.ok) {
          throw new Error("HTTP " + response.status);
        }
        return response.json();
      })
      .then(function (order) {
        if (!Array.isArray(order) || !order.every(function (uid) {
          return typeof uid === "string";
        })) {
          throw new Error("Invalid task order");
        }
        // An older snapshot must not overwrite an in-flight local move.
        if (busy || drag || version !== orderVersion) {
          orderPending = true;
          return;
        }
        var existing = new Map();
        cards().forEach(function (card) {
          existing.set(card.getAttribute("data-uid"), card);
        });
        var active = document.activeElement;
        var next = list.firstElementChild;
        order.forEach(function (uid) {
          var card = existing.get(uid);
          if (card) {
            existing.delete(uid);
            if (card !== next) {
              list.insertBefore(card, next);
            }
            next = card.nextElementSibling;
          }
        });
        existing.forEach(function (card) { card.remove(); });
        if (active && list.contains(active) && document.activeElement !== active) {
          active.focus({ preventScroll: true });
        }
        refreshControls();
      })
      .catch(function (error) {
        console.error("Could not refresh task order.", error);
      })
      .then(function () {
        orderLoading = false;
        syncOrder();
      });
  }

  function requestOrder() {
    orderPending = true;
    syncOrder();
  }

  window.etodoEvents({
    todo_order: requestOrder,
    open: requestOrder,
    fallback: function () {
      window.setInterval(requestOrder, 15000);
    }
  });
  document.addEventListener("visibilitychange", function () {
    if (!document.hidden) {
      requestOrder();
    }
  });
  window.setInterval(requestOrder, 60000);

  if (list.getAttribute("data-reorderable") !== "true") {
    return;
  }

  function placeBefore(card, beforeUid) {
    var target = beforeUid && cards().find(function (candidate) {
      return candidate.getAttribute("data-uid") === beforeUid;
    });
    if (target && target !== card) {
      list.insertBefore(card, target);
    } else {
      list.appendChild(card);
    }
  }

  function saveMove(form, card, beforeUid, oldNext) {
    if (busy) {
      return;
    }
    busy = true;
    orderVersion += 1;
    card.classList.add("etodo-reorder-pending");
    form.elements["before_uid"].value = beforeUid;
    var body = new URLSearchParams(new FormData(form)).toString();
    placeBefore(card, beforeUid);
    refreshControls();
    fetch(form.action, {
      method: "POST",
      credentials: "same-origin",
      headers: {
        "Content-Type": "application/x-www-form-urlencoded",
        "X-Etodo-Fetch": "1"
      },
      body: body
    })
      .then(function (response) {
        if (!response.ok) {
          throw new Error("HTTP " + response.status);
        }
      })
      .catch(function () {
        if (oldNext && oldNext.parentNode === list) {
          list.insertBefore(card, oldNext);
        } else {
          list.appendChild(card);
        }
        window.alert("Could not reorder the task. Please try again.");
      })
      .then(function () {
        busy = false;
        card.classList.remove("etodo-reorder-pending");
        refreshControls();
        requestOrder();
      });
  }

  document.addEventListener("submit", function (event) {
    var form = event.target;
    if (!form.classList || !form.classList.contains("etodo-move-form")) {
      return;
    }
    event.preventDefault();
    var card = form.closest("li[data-uid]");
    if (card) {
      saveMove(
        form,
        card,
        form.elements["before_uid"].value,
        card.nextElementSibling
      );
    }
  });

  list.addEventListener("pointerdown", function (event) {
    var handle = event.target.closest(".etodo-drag-handle");
    if (!handle || busy || (event.pointerType === "mouse" && event.button !== 0)) {
      return;
    }
    var card = handle.closest("li[data-uid]");
    if (!card) {
      return;
    }
    orderVersion += 1;
    drag = {
      card: card,
      handle: handle,
      pointerId: event.pointerId,
      oldNext: card.nextElementSibling,
      originalOrder: visibleCards().map(function (item) {
        return item.getAttribute("data-uid");
      }).join(",")
    };
    card.classList.add("etodo-dragging");
    handle.setPointerCapture(event.pointerId);
    event.preventDefault();
  });

  document.addEventListener("pointermove", function (event) {
    if (!drag || event.pointerId !== drag.pointerId) {
      return;
    }
    var target = document.elementFromPoint(event.clientX, event.clientY);
    target = target && target.closest("li[data-uid]");
    if (!target || target === drag.card || target.parentNode !== list ||
        target.hidden) {
      return;
    }
    var after = event.clientY >
      target.getBoundingClientRect().top + target.offsetHeight / 2;
    var before = after ? target.nextElementSibling : target;
    if (before !== drag.card) {
      list.insertBefore(drag.card, before);
      refreshControls();
    }
  });

  function finishDrag(event, cancelled) {
    if (!drag || event.pointerId !== drag.pointerId) {
      return;
    }
    var current = drag;
    drag = null;
    current.card.classList.remove("etodo-dragging");
    if (cancelled) {
      if (current.oldNext && current.oldNext.parentNode === list) {
        list.insertBefore(current.card, current.oldNext);
      } else {
        list.appendChild(current.card);
      }
      refreshControls();
      syncOrder();
      return;
    }
    var newOrder = visibleCards().map(function (item) {
      return item.getAttribute("data-uid");
    }).join(",");
    if (newOrder === current.originalOrder) {
      refreshControls();
      syncOrder();
      return;
    }
    var next = visibleCards()[visibleCards().indexOf(current.card) + 1];
    var form = current.card.querySelector(".etodo-move-form");
    if (form) {
      saveMove(
        form,
        current.card,
        next ? next.getAttribute("data-uid") : "",
        current.oldNext
      );
    }
  }

  document.addEventListener("pointerup", function (event) {
    finishDrag(event, false);
  });
  document.addEventListener("pointercancel", function (event) {
    finishDrag(event, true);
  });

  var filter = document.getElementById("todo-filter");
  if (filter) {
    filter.addEventListener("input", refreshControls);
  }
  new MutationObserver(refreshControls).observe(list, { childList: true });
  refreshControls();
})();
