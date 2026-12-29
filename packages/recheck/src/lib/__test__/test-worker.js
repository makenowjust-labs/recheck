const { readFileSync } = require("fs");

const { Worker } = require("../../inject/main");

const script = readFileSync(`${__dirname}/test-worker-script.js`, "utf-8");

module.exports = function createWorker() {
  return new Worker(script);
};
