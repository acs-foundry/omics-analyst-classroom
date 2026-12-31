import { createContext, useContext } from "react";
import type { ProfileInfo } from "./api";

export const DEFAULT_PROFILE: ProfileInfo = {
  active: false,
  id: null,
  title: "Omics Analyst",
};

export const ProfileContext = createContext<ProfileInfo>(DEFAULT_PROFILE);

export function useProfile(): ProfileInfo {
  return useContext(ProfileContext);
}

export function paramMax(profile: ProfileInfo, moduleId: string, key: string, fallback?: number): number | undefined {
  const lim = profile.active ? profile.param_limits?.[moduleId]?.[key]?.max : undefined;
  if (typeof lim !== "number") return fallback;
  return typeof fallback === "number" ? Math.min(fallback, lim) : lim;
}

export function paramDefault(profile: ProfileInfo, moduleId: string, key: string, fallback: number): number {
  if (!profile.active) return fallback;
  const rule = profile.param_limits?.[moduleId]?.[key];
  if (!rule) return fallback;
  if (typeof rule.default === "number") return rule.default;
  if (typeof rule.max === "number") return Math.min(fallback, rule.max);
  return fallback;
}
