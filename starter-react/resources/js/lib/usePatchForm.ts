import { useCallback, useMemo, useRef, useState } from "react";
import { useForm } from "@inertiajs/react";
import {
  buildPatchPayload,
  clear,
  createInitialPatchStates,
  keep,
  set,
  type PatchFieldValue,
  type PatchPayload,
  type PatchStateMap,
  type PatchSubmitOptions,
} from "../generated/patch.ts";

export type PatchFormScalar = string | number | boolean | bigint | null;

export interface InertiaSubmitAdapter {
  transform(
    callback: (
      data: Record<string, PatchFormScalar>,
    ) => object,
  ): void;
  submit(
    method: "patch" | "put" | "post" | "delete",
    url: string,
    options?: {
      errorBag?: string;
      preserveScroll?: boolean;
      preserveState?: boolean;
      onSuccess?: () => void;
      onError?: (errors: Record<string, string>) => void;
      onFinish?: () => void;
    },
  ): void;
}

export interface ReactPatchForm<
  TPatch extends Record<string, unknown>,
  TFixed extends Record<string, unknown>,
> {
  readonly states: PatchStateMap<TPatch>;
  readonly fixed: TFixed;
  readonly hasChanges: boolean;
  readonly processing: boolean;
  readonly recentlySuccessful: boolean;
  readonly errors: Record<string, string>;
  setField<K extends keyof TPatch>(key: K, value: PatchFieldValue<TPatch[K]>): void;
  clearField<K extends keyof TPatch>(key: K): void;
  keepField<K extends keyof TPatch>(key: K): void;
  keepAll(): void;
  rebaseVersion(nextVersion: number): void;
  reloadFromServer(nextVersion: number): void;
  toPayload(): PatchPayload<TPatch, TFixed>;
  submit(
    method: "patch" | "put" | "post" | "delete",
    url: string,
    options?: PatchSubmitOptions,
  ): void;
}

export interface PatchFormController<
  TPatch extends Record<string, unknown>,
  TFixed extends Record<string, unknown>,
> {
  getStates(): PatchStateMap<TPatch>;
  getFixed(): TFixed;
  hasChanges(): boolean;
  setField<K extends keyof TPatch>(key: K, value: PatchFieldValue<TPatch[K]>): PatchStateMap<TPatch>;
  clearField<K extends keyof TPatch>(key: K): PatchStateMap<TPatch>;
  keepField<K extends keyof TPatch>(key: K): PatchStateMap<TPatch>;
  keepAll(): PatchStateMap<TPatch>;
  rebaseVersion(nextVersion: number): TFixed;
  reloadFromServer(nextVersion: number): { states: PatchStateMap<TPatch>; fixed: TFixed };
  toPayload(): PatchPayload<TPatch, TFixed>;
  submit(
    adapter: InertiaSubmitAdapter,
    method: "patch" | "put" | "post" | "delete",
    url: string,
    options?: PatchSubmitOptions,
  ): void;
}

export function createPatchFormController<
  TPatch extends Record<string, unknown>,
  TFixed extends Record<string, unknown>,
>(
  patchKeys: readonly (keyof TPatch)[],
  initialFixed: TFixed,
): PatchFormController<TPatch, TFixed> {
  let states: PatchStateMap<TPatch> = createInitialPatchStates<TPatch>(patchKeys);
  let fixed: TFixed = { ...initialFixed };

  const toPayload = (): PatchPayload<TPatch, TFixed> =>
    buildPatchPayload(patchKeys, states, fixed);

  return {
    getStates: () => states,
    getFixed: () => fixed,
    hasChanges: () => patchKeys.some((key) => states[key].kind !== "keep"),
    setField<K extends keyof TPatch>(key: K, value: PatchFieldValue<TPatch[K]>) {
      states = { ...states, [key]: set(value) };
      return states;
    },
    clearField<K extends keyof TPatch>(key: K) {
      states = { ...states, [key]: clear() };
      return states;
    },
    keepField<K extends keyof TPatch>(key: K) {
      states = { ...states, [key]: keep() };
      return states;
    },
    keepAll() {
      states = createInitialPatchStates<TPatch>(patchKeys);
      return states;
    },
    rebaseVersion(nextVersion: number) {
      fixed = { ...fixed, version: nextVersion } as TFixed;
      return fixed;
    },
    reloadFromServer(nextVersion: number) {
      fixed = { ...fixed, version: nextVersion } as TFixed;
      states = createInitialPatchStates<TPatch>(patchKeys);
      return { states, fixed };
    },
    toPayload,
    submit(adapter, method, url, options = {}) {
      adapter.transform(() => toPayload());
      adapter.submit(method, url, {
        errorBag: options.errorBag,
        preserveScroll: options.preserveScroll ?? true,
        preserveState: options.preserveState ?? true,
        onSuccess: () => {
          options.onSuccess?.();
        },
        onError: (errs) => {
          options.onError?.(errs as Record<string, string>);
        },
        onFinish: () => {
          options.onFinish?.();
        },
      });
    },
  };
}

export function usePatchForm<
  TPatch extends Record<string, unknown>,
  TFixed extends Record<string, unknown>,
>(
  patchKeys: readonly (keyof TPatch)[],
  initialFixed: TFixed,
): ReactPatchForm<TPatch, TFixed> {
  const controllerRef = useRef<PatchFormController<TPatch, TFixed> | null>(null);
  if (controllerRef.current === null) {
    controllerRef.current = createPatchFormController<TPatch, TFixed>(
      patchKeys,
      initialFixed,
    );
  }
  const controller = controllerRef.current;

  const [states, setStates] = useState<PatchStateMap<TPatch>>(() =>
    controller.getStates(),
  );
  const [fixed, setFixed] = useState<TFixed>(() => controller.getFixed());

  const inertiaForm = useForm<Record<string, PatchFormScalar>>({});

  const setField = useCallback(
    <K extends keyof TPatch>(key: K, value: PatchFieldValue<TPatch[K]>) => {
      setStates(controller.setField(key, value));
    },
    [controller],
  );

  const clearField = useCallback(
    <K extends keyof TPatch>(key: K) => {
      setStates(controller.clearField(key));
    },
    [controller],
  );

  const keepField = useCallback(
    <K extends keyof TPatch>(key: K) => {
      setStates(controller.keepField(key));
    },
    [controller],
  );

  const keepAll = useCallback(() => {
    setStates(controller.keepAll());
  }, [controller]);

  const rebaseVersion = useCallback(
    (nextVersion: number) => {
      setFixed(controller.rebaseVersion(nextVersion));
    },
    [controller],
  );

  const reloadFromServer = useCallback(
    (nextVersion: number) => {
      const next = controller.reloadFromServer(nextVersion);
      setFixed(next.fixed);
      setStates(next.states);
    },
    [controller],
  );

  const toPayload = useCallback(
    (): PatchPayload<TPatch, TFixed> => controller.toPayload(),
    [controller],
  );

  const submit = useCallback(
    (
      method: "patch" | "put" | "post" | "delete",
      url: string,
      options: PatchSubmitOptions = {},
    ) => {
      controller.submit(inertiaForm, method, url, options);
    },
    [controller, inertiaForm],
  );

  const hasChanges = useMemo(
    () => patchKeys.some((key) => states[key].kind !== "keep"),
    [patchKeys, states],
  );

  return {
    states,
    fixed,
    hasChanges,
    processing: inertiaForm.processing,
    recentlySuccessful: inertiaForm.recentlySuccessful,
    errors: inertiaForm.errors as Record<string, string>,
    setField,
    clearField,
    keepField,
    keepAll,
    rebaseVersion,
    reloadFromServer,
    toPayload,
    submit,
  };
}
