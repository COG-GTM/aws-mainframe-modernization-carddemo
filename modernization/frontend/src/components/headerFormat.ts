/** COTTL01Y CCDA-TITLE01 / CCDA-TITLE02, trimmed. */
export const TITLE01 = 'AWS Mainframe Modernization';
export const TITLE02 = 'CardDemo';

function pad(n: number) {
  return String(n).padStart(2, '0');
}

/** POPULATE-HEADER-INFO (in every online program): CURDATE mm/dd/yy and CURTIME hh:mm:ss. */
export function formatHeaderDate(d: Date) {
  return `${pad(d.getMonth() + 1)}/${pad(d.getDate())}/${pad(d.getFullYear() % 100)}`;
}

export function formatHeaderTime(d: Date) {
  return `${pad(d.getHours())}:${pad(d.getMinutes())}:${pad(d.getSeconds())}`;
}
