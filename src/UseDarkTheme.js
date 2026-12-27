const query = window.matchMedia("(prefers-color-scheme: dark)");
export const isDark = () => query.matches;
export const onChange = callback => () => {
  const listener = () => callback();
  query.addEventListener("change", listener);
  return () => query.removeEventListener("change", listener);
};
