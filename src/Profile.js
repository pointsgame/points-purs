// The browser's variant of the language is preferred because of regional formats.
export const formatDateTime = locale => millis => {
  const tag = navigator.languages.find(tag => tag.split("-")[0] === locale) ?? locale;
  const date = new Date(millis);
  // Chromium can't format dates in Belarusian and would use the language of the
  // browser. The short Russian format is the same and consists only of digits.
  return Intl.DateTimeFormat.supportedLocalesOf(tag).length > 0
    ? date.toLocaleString(tag, { dateStyle: "medium", timeStyle: "short" })
    : date.toLocaleString("ru", { dateStyle: "short", timeStyle: "short" });
};
