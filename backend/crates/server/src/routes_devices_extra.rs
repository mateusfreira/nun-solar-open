//! Devices / onboarding extras: discovery (/api/discovery/*), /api/tuya-bridge, /api/server-power*, /api/device-watchdog*.
//! Handlers take `Extension<Arc<App>>` (the instance the request belongs to),
//! like crate::routes. Module-owned tables: `app.store.with_conn(...)`;
//! module-owned state: `app.ext.get::<MyState>()`.

use axum::Router;

pub fn router<S: Clone + Send + Sync + 'static>() -> Router<S> {
    Router::new()
}
