import test from "node:test";
import assert from "node:assert/strict";
import {
  buildPatchPayload,
  clear,
  createInitialPatchStates,
  keep,
  set,
} from "../generated/patch.ts";
import {
  createPatchFormController,
  type InertiaSubmitAdapter,
} from "./usePatchForm.ts";

const KEYS = ["title", "slug", "subtitle", "body"] as const;

type PostPatch = {
  title: string;
  slug: string;
  subtitle: string;
  body: string;
};

type PostFixed = {
  version: number;
};

test("buildPatchPayload omits Keep keys, sets Clear to null, and encodes Set values", () => {
  const states = createInitialPatchStates<PostPatch>(KEYS);
  states.subtitle = clear();
  states.body = set("Updated body");

  const payload = buildPatchPayload<PostPatch, PostFixed>(KEYS, states, {
    version: 1,
  });

  assert.equal(Object.prototype.hasOwnProperty.call(payload, "title"), false);
  assert.equal(Object.prototype.hasOwnProperty.call(payload, "slug"), false);
  assert.equal(Object.prototype.hasOwnProperty.call(payload, "subtitle"), true);
  assert.equal(payload.subtitle, null);
  assert.equal(payload.body, "Updated body");
  assert.equal(payload.version, 1);
});

test("createPatchFormController tracks hasChanges, keepField, and keepAll", () => {
  const ctrl = createPatchFormController<PostPatch, PostFixed>(KEYS, {
    version: 3,
  });
  assert.equal(ctrl.hasChanges(), false);

  ctrl.setField("title", "New Title");
  assert.equal(ctrl.hasChanges(), true);
  assert.deepEqual(ctrl.toPayload(), { title: "New Title", version: 3 });

  ctrl.keepField("title");
  assert.equal(ctrl.hasChanges(), false);
  assert.equal(
    Object.prototype.hasOwnProperty.call(ctrl.toPayload(), "title"),
    false,
  );

  ctrl.clearField("subtitle");
  ctrl.setField("body", "Draft body");
  assert.equal(ctrl.hasChanges(), true);
  assert.deepEqual(ctrl.toPayload(), {
    subtitle: null,
    body: "Draft body",
    version: 3,
  });

  ctrl.keepAll();
  assert.equal(ctrl.hasChanges(), false);
  assert.deepEqual(ctrl.toPayload(), { version: 3 });
});

test("synchronous rebaseVersion + submit sends updated version without stale closure state", () => {
  const ctrl = createPatchFormController<PostPatch, PostFixed>(KEYS, {
    version: 2,
  });
  ctrl.setField("body", "Edited before conflict");
  ctrl.clearField("subtitle");

  let lastTransform:
    | ((data: Record<string, unknown>) => Record<string, unknown>)
    | null = null;
  let capturedMethod: string | null = null;
  let capturedUrl: string | null = null;
  let capturedErrorBag: string | undefined;
  let submittedPayload: Record<string, unknown> | null = null;

  const adapter: InertiaSubmitAdapter = {
    transform(cb) {
      lastTransform = cb as (
        data: Record<string, unknown>,
      ) => Record<string, unknown>;
    },
    submit(method, url, options) {
      capturedMethod = method;
      capturedUrl = url;
      capturedErrorBag = options?.errorBag;
      assert.ok(lastTransform, "transform must be registered before submit");
      submittedPayload = lastTransform({});
    },
  };

  // Rebase and submit synchronously inside one handler turn.
  ctrl.rebaseVersion(5);
  ctrl.submit(adapter, "patch", "/posts/pst_01", { errorBag: "postEdit" });

  assert.equal(capturedMethod, "patch");
  assert.equal(capturedUrl, "/posts/pst_01");
  assert.equal(capturedErrorBag, "postEdit");
  assert.ok(submittedPayload !== null);
  assert.equal(
    Object.prototype.hasOwnProperty.call(submittedPayload, "title"),
    false,
  );
  assert.equal(submittedPayload.subtitle, null);
  assert.equal(submittedPayload.body, "Edited before conflict");
  assert.equal(submittedPayload.version, 5);
});

test("reloadFromServer updates version and resets all patch states to keep", () => {
  const ctrl = createPatchFormController<PostPatch, PostFixed>(KEYS, {
    version: 1,
  });
  ctrl.setField("title", "Unsaved title");
  ctrl.clearField("subtitle");
  assert.equal(ctrl.hasChanges(), true);

  ctrl.reloadFromServer(4);
  assert.equal(ctrl.hasChanges(), false);
  assert.deepEqual(ctrl.getFixed(), { version: 4 });
  for (const k of KEYS) {
    assert.deepEqual(ctrl.getStates()[k], keep());
  }
  assert.deepEqual(ctrl.toPayload(), { version: 4 });
});
