export const poll = (f) => setInterval(f, 1000);
export const read = (u) => {
  try { return u.name; } catch { return null; }
};
