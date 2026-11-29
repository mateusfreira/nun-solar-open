// Island for the Dashboard page. register(on, emit): on(kind, fn) handles a message from Elm,
// emit({kind, ...}) answers it.
//
// dashboard.watchWidth → reports the inner width of a chart card ({kind: 'dashboard.width', width})
// whenever the page content resizes, so the Elm charts draw at their real pixel size
// (what Recharts' ResponsiveContainer measures in the original).
export default function register(on, emit) {
  let observer = null;
  let last = 0;

  const chartPadding = () => (window.innerWidth <= 480 ? 10 : window.innerWidth <= 768 ? 14 : 20);

  const measure = () => {
    const card = document.querySelector('.main-content .chart-container');
    let width;
    if (card) {
      const cs = getComputedStyle(card);
      width = card.clientWidth - parseFloat(cs.paddingLeft) - parseFloat(cs.paddingRight);
    } else {
      const main = document.querySelector('.main-content');
      if (!main) return;
      const cs = getComputedStyle(main);
      width = main.clientWidth - parseFloat(cs.paddingLeft) - parseFloat(cs.paddingRight) - 2 - 2 * chartPadding();
    }
    width = Math.floor(width);
    if (width > 0 && width !== last) {
      last = width;
      emit({ kind: 'dashboard.width', width });
    }
  };

  on('dashboard.watchWidth', () => {
    last = 0;
    const attach = (tries) => {
      const main = document.querySelector('.main-content');
      if (!main) {
        if (tries > 0) setTimeout(() => attach(tries - 1), 50);
        return;
      }
      if (observer) observer.disconnect();
      observer = typeof ResizeObserver === 'function' ? new ResizeObserver(() => measure()) : null;
      if (observer) observer.observe(main);
      measure();
      // Cards mount once their data arrives: measure again when they exist.
      setTimeout(measure, 300);
      setTimeout(measure, 1500);
    };
    requestAnimationFrame(() => attach(40));
  });

  window.addEventListener('resize', () => { if (observer) measure(); });
}
