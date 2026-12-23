const assert = require("node:assert/strict");
const fs = require("node:fs");
const vm = require("node:vm");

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

const columns = [
  { name: "repo", type: "text" },
  { name: "release", type: "date" },
  { name: "milestone", type: "number" },
  { name: "issues", type: "number" },
  { name: "prs", type: "number" },
  { name: "dev", type: "number" },
  { name: "releases", type: "number" }
];
const keys = [
  ["org/repo10", "2024-01-01", "0.4", "4", "2", "-1", "3"],
  ["org/repo2", "2026-01-01", "0.2", "20", "10", "2", "10"],
  ["org/repo1", "", "", "0", "0", "0", "0"],
  ["org/repo4", "2025-02-01", "0.8", "", "", "", ""]
];
const originalRows = keys.map((values, index) => ({
  id: ["a", "b", "c", "d"][index],
  cells: values.map((value, column) => ({
    getAttribute: name => name === "data-sort-value" ? value : null,
    innerHTML: column === 2 ? `milestone-${index}` : `cell-${index}-${column}`
  }))
}));
const footer = { id: "totals" };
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
const document = {
  querySelectorAll: selector => selector === ".status-table-wrapper" ? [wrapper] : [],
  querySelector: () => null
};
vm.runInNewContext(script, { document });

const ids = () => tbody.rows.map(row => row.id);
const checkSort = (column, ascending, descending) => {
  buttons[column].click();
  assert.deepEqual(ids(), ascending, `${columns[column].name} ascending`);
  assert.equal(headers[column].getAttribute("aria-sort"), "ascending");
  buttons[column].click();
  assert.deepEqual(ids(), descending, `${columns[column].name} descending`);
  assert.equal(headers[column].getAttribute("aria-sort"), "descending");
  assert.equal(table.tFoot.rows[0], footer, "totals footer stays pinned");
};

checkSort(0, ["c", "b", "d", "a"], ["a", "d", "b", "c"]);
checkSort(1, ["a", "d", "b", "c"], ["b", "d", "a", "c"]);
checkSort(2, ["b", "a", "d", "c"], ["d", "a", "b", "c"]);
checkSort(3, ["c", "a", "b", "d"], ["b", "a", "c", "d"]);
checkSort(4, ["c", "a", "b", "d"], ["b", "a", "c", "d"]);
checkSort(5, ["a", "c", "b", "d"], ["b", "c", "a", "d"]);
checkSort(6, ["c", "a", "b", "d"], ["b", "a", "c", "d"]);
assert.deepEqual(
  originalRows.map(row => row.cells[2].innerHTML).sort(),
  ["milestone-0", "milestone-1", "milestone-2", "milestone-3"],
  "milestone cells stay unchanged when rows move"
);
console.log("Interactive sorting passed for all seven columns");
