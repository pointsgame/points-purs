export const formatDateTime = millis =>
  new Date(millis).toLocaleString(undefined, { dateStyle: "medium", timeStyle: "short" });
