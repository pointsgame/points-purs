export const browserLocales = () => navigator.languages;
export const setDocumentLocale = locale => () => {
  document.documentElement.lang = locale;
};
