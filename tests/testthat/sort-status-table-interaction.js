const assert = require("assert").strict;
const fs = require("fs");
const vm = require("vm");

const script = fs.readFileSync(0, "utf8")
  .replace(/^<script>\s*/, "")
  .replace(/\s*<\/script>\s*$/, "");

class Header {
  constructor(cellIndex) {
    this.cellIndex = cellIndex;
    this.attributes = { "aria-sort": "none" };
  }

  getAttribute(name) {
    return this.attributes[name] ?? null;
  }

  setAttribute(name, value) {
    this.attributes[name] = value;
  }
}

class SortButton {
  constructor(header, type) {
    this.header = header;
    this.attributes = { "data-sort-type": type };
    this.listeners = {};
    this.indicator = { textContent: "\u2195" };
  }

  closest() {
    return this.header;
  }

  getAttribute(name) {
    return this.attributes[name] ?? null;
  }

  addEventListener(name, handler) {
    this.listeners[name] = handler;
  }

  querySelector() {
    return this.indicator;
  }

  click() {
    this.listeners.click({ target: { closest: () => null } });
  }
}

const statusColumns = [
  { name: "repo", type: "text" },
  { name: "release", type: "date" },
  { name: "milestone", type: "number" },
  { name: "issues", type: "number" },
  { name: "prs", type: "number" },
  { name: "dev", type: "number" },
  { name: "releases", type: "number" }
];
const statusKeys = [
  ["org/repo10", "2024-01-01", "0.4", "4", "2", "-1", "3"],
  ["org/repo2", "2026-01-01", "0.2", "20", "10", "2", "10"],
  ["org/repo1", "", "", "0", "0", "0", "0"],
  ["org/repo4", "2025-02-01", "0.8", "", "", "", ""]
];
const activityColumns = [
  { name: "user", type: "text" },
  { name: "opened total", type: "number" },
  { name: "reviewed", type: "number" },
  { name: "pending", type: "number" },
  { name: "ratio", type: "number" }
];
const activityKeys = [
  ["user10", "10", "2", "0", "Infinity"],
  ["user2", "2", "10", "10", "2"],
  ["user1", "0", "0", "2", "0"],
  ["user4", "", "", "", ""],
  ["user3", "2", "3", "2", "Infinity"]
];
const qualityColumns = [
  { name: "repo", type: "text" },
  { name: "coverage", type: "number" },
  { name: "tests", type: "number" },
  { name: "qcthat", type: "text" }
];
const qualityKeys = [
  ["org/repo10", "10", "2", "pass"],
  ["org/repo2", "2", "10", "fail"],
  ["org/repo1", "0", "0", ""],
  ["org/repo4", "", "", "pass"],
  ["org/repo3", "2", "2", "warn"]
];

function makeTable(name, columns, keys) {
  const originalRows = keys.map((values, index) => ({
    id: String.fromCharCode(97 + index),
    cells: values.map((value, column) => ({
      getAttribute: attr => attr === "data-sort-value" ? value : null,
      innerHTML: name === "status" && column === 2
        ? `milestone-${index}` : `cell-${index}-${column}`
    }))
  }));
  const footer = { id: `${name}-totals` };
  const tbody = {
    rows: originalRows.slice(),
    appendChild(row) {
      const index = this.rows.indexOf(row);
      if (index !== -1) this.rows.splice(index, 1);
      this.rows.push(row);
    }
  };
  const table = { tBodies: [tbody], tFoot: { rows: [footer] } };
  const headers = columns.map((_, index) => new Header(index));
  const buttons = columns.map((column, index) => new SortButton(headers[index], column.type));
  const wrapper = {
    querySelector: selector => selector === ".status-table" ? table : null,
    querySelectorAll: selector => selector === ".status-table__sort-button" ? buttons : []
  };
  return { name, columns, originalRows, footer, tbody, table, headers, buttons, wrapper };
}

const status = makeTable("status", statusColumns, statusKeys);
const activity = makeTable("activity", activityColumns, activityKeys);
const quality = makeTable("quality", qualityColumns, qualityKeys);
const document = {
  querySelectorAll: selector => selector === ".status-table-wrapper"
    ? [status.wrapper, activity.wrapper, quality.wrapper] : [],
  querySelector: () => null
};
vm.runInNewContext(script, { document });

const ids = fixture => fixture.tbody.rows.map(row => row.id);

status.buttons[0].click();
activity.buttons[1].click();
quality.buttons[1].click();
assert.equal(status.headers[0].getAttribute("aria-sort"), "ascending");
assert.equal(activity.headers[1].getAttribute("aria-sort"), "ascending");
assert.equal(quality.headers[1].getAttribute("aria-sort"), "ascending");
const activityOrder = ids(activity);
const qualityOrder = ids(quality);
status.buttons[0].click();
assert.equal(status.headers[0].getAttribute("aria-sort"), "descending");
assert.equal(activity.headers[1].getAttribute("aria-sort"), "ascending");
assert.equal(quality.headers[1].getAttribute("aria-sort"), "ascending");
assert.deepEqual(ids(activity), activityOrder, "status sorting leaves activity rows alone");
assert.deepEqual(ids(quality), qualityOrder, "status sorting leaves quality rows alone");

const checkSort = (fixture, column, ascending, descending) => {
  const { name, columns, originalRows, tbody, buttons, headers, table, footer } = fixture;
  originalRows.forEach(row => tbody.appendChild(row));
  const label = `${name} ${columns[column].name}`;
  buttons[column].click();
  assert.deepEqual(ids(fixture), ascending, `${label} ascending`);
  assert.equal(headers[column].getAttribute("aria-sort"), "ascending", label);
  headers.forEach((header, index) => {
    if (index !== column) assert.equal(header.getAttribute("aria-sort"), "none", label);
  });
  assert.equal(table.tFoot.rows[0], footer, `${label} ascending footer stays pinned`);
  buttons[column].click();
  assert.deepEqual(ids(fixture), descending, `${label} descending`);
  assert.equal(headers[column].getAttribute("aria-sort"), "descending", label);
  assert.equal(table.tFoot.rows[0], footer, `${label} descending footer stays pinned`);
};

checkSort(status, 0, ["c", "b", "d", "a"], ["a", "d", "b", "c"]);
checkSort(status, 1, ["a", "d", "b", "c"], ["b", "d", "a", "c"]);
checkSort(status, 2, ["b", "a", "d", "c"], ["d", "a", "b", "c"]);
checkSort(status, 3, ["c", "a", "b", "d"], ["b", "a", "c", "d"]);
checkSort(status, 4, ["c", "a", "b", "d"], ["b", "a", "c", "d"]);
checkSort(status, 5, ["a", "c", "b", "d"], ["b", "c", "a", "d"]);
checkSort(status, 6, ["c", "a", "b", "d"], ["b", "a", "c", "d"]);

checkSort(activity, 0, ["c", "b", "e", "d", "a"], ["a", "d", "e", "b", "c"]);
checkSort(activity, 1, ["c", "b", "e", "a", "d"], ["a", "b", "e", "c", "d"]);
checkSort(activity, 2, ["c", "a", "e", "b", "d"], ["b", "e", "a", "c", "d"]);
checkSort(activity, 3, ["a", "c", "e", "b", "d"], ["b", "c", "e", "a", "d"]);
checkSort(activity, 4, ["c", "b", "a", "e", "d"], ["a", "e", "b", "c", "d"]);

checkSort(quality, 0, ["c", "b", "e", "d", "a"], ["a", "d", "e", "b", "c"]);
checkSort(quality, 1, ["c", "b", "e", "a", "d"], ["a", "b", "e", "c", "d"]);
checkSort(quality, 2, ["c", "a", "e", "b", "d"], ["b", "a", "e", "c", "d"]);
checkSort(quality, 3, ["b", "a", "d", "e", "c"], ["e", "a", "d", "b", "c"]);
assert.deepEqual(
  status.originalRows.map(row => row.cells[2].innerHTML).sort(),
  ["milestone-0", "milestone-1", "milestone-2", "milestone-3"],
  "milestone cells stay unchanged when rows move"
);
console.log("Interactive sorting passed for all seven columns and PR Activity and Quality columns");
