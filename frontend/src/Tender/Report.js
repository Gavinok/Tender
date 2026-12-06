// Reports to the server's log the errors the app shows and the ones it
// doesn't catch. A report that can't be sent is dropped: reporting must
// never cause an error of its own.

/* global process */

const REPORT_URL = "/api/client-error";
const MAX_MESSAGE = 500;

/** The commit the app was built from, inlined by Parcel; "dev" when not set */
export const commit = /** @type {{ TENDER_COMMIT?: string }} */ (process.env).TENDER_COMMIT ?? "dev";

/** The last report sent, so the same one twice in a row is skipped */
const sent = { last: "" };

/**
 * @param {string} body The JSON of a report
 * @returns {Promise<void>}
 */
const post = async (body) => {
  if (body === sent.last) {
    return;
  }
  sent.last = body;
  try {
    // keepalive lets it finish even as the page goes away; the answer is ignored
    await fetch(REPORT_URL, {
      method: "POST",
      headers: { "Content-Type": "application/json" },
      body,
      keepalive: true,
    });
  } catch {
    // Nothing to do: reporting an error about reporting would only repeat it
  }
};

/**
 * @param {string} body The JSON of a report
 * @returns {() => void}
 */
export const sendReport = (body) => () => {
  void post(body);
};

/**
 * @param {unknown} reason What was thrown, or the promise was rejected with
 * @returns {string}
 */
const messageOf = (reason) => {
  let text = "";
  try {
    text = reason instanceof Error ? reason.message : String(reason);
  } catch {
    // String() throws for objects without a usable toString, e.g. Object.create(null)
  }
  return text.slice(0, MAX_MESSAGE) || "Unknown error";
};

/**
 * @param {unknown} reason
 * @returns {void}
 */
const uncaught = (reason) => {
  void post(JSON.stringify({ kind: "uncaught", message: messageOf(reason), screen: "unknown", commit }));
};

/** @returns {void} */
export const reportUncaught = () => {
  window.addEventListener("error", (event) => {
    uncaught(event.error ?? event.message);
  });
  window.addEventListener("unhandledrejection", (event) => {
    uncaught(event.reason);
  });
};
