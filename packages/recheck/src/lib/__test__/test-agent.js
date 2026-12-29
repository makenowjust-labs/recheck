let count = 0;
let checks = {};

process.stdin.on("data", (data) => {
  const lines = data.toString("utf-8").split("\n").filter(Boolean);
  for (line of lines) {
    const json = JSON.parse(line);
    switch (json.method) {
      case "ping":
        if (process.argv[2] === "ping-error") {
          console.log(
            JSON.stringify({
              jsonrpc: "2.0",
              id: json.id,
              error: { code: -32600, message: `${process.pid}` },
            }),
          );
          break;
        }

        // Tests to ignore unexpected inputs.
        console.log();
        console.log("# A fatal error has been detected");
        console.log(
          JSON.stringify({ jsonrpc: "2.0", id: json.id - 1, result: {} }),
        );

        console.log(
          JSON.stringify({ jsonrpc: "2.0", id: json.id, result: {} }),
        );
        break;
      case "test-request":
        console.log(
          JSON.stringify({
            jsonrpc: "2.0",
            method: "log",
            params: { id: json.id, message: "message" },
          }),
        );
        console.log(
          JSON.stringify({ jsonrpc: "2.0", id: json.id, result: count }),
        );
        break;
      case "test-notify":
        count += 1;
        break;

      // A fake `checker` implementation.
      case "check":
        console.log(
          JSON.stringify({
            jsonrpc: "2.0",
            method: "log",
            params: { id: json.id, message: "message" },
          }),
        );
        checks[json.id] = setTimeout(() => {
          switch (json.params.source) {
            case "test-exit":
              process.exit(3);
            case "test-large":
              // The chunks of the output split some of the characters.
              const string = "あ".repeat(100_000);
              console.log(
                JSON.stringify({
                  jsonrpc: "2.0",
                  id: json.id,
                  result: { status: "vulnerable", attack: { string } },
                }),
              );
              break;
            case "test-error":
              console.log(
                JSON.stringify({
                  jsonrpc: "2.0",
                  id: json.id,
                  error: { code: -32603, message: "error" },
                }),
              );
              break;
            default:
              console.log(
                JSON.stringify({
                  jsonrpc: "2.0",
                  id: json.id,
                  result: { status: "safe" },
                }),
              );
              break;
          }
          delete checks[json.id];
        }, 100);
        break;
      // A fake `repair` implementation, which returns `keep`.
      case "repair":
        console.log(
          JSON.stringify({
            jsonrpc: "2.0",
            id: json.id,
            result: { status: "safe", keep: json.params.keep ?? null },
          }),
        );
        break;
      case "cancel":
        console.log(
          JSON.stringify({
            jsonrpc: "2.0",
            id: json.params.id,
            result: { status: "unknown" },
          }),
        );
        clearTimeout(checks[json.params.id]);
        delete checks[json.params.id];
        break;
    }
  }
});
