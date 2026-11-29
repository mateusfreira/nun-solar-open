//! Settings extras: /api/telegram/status, /api/telegram/send, Nest OAuth (/api/nest/*).
//! Handlers take `Extension<Arc<App>>` (the instance the request belongs to),
//! like crate::routes. Module-owned tables: `app.store.with_conn(...)`;
//! module-owned state: `app.ext.get::<MyState>()`.

use axum::Router;

pub fn router<S: Clone + Send + Sync + 'static>() -> Router<S> {
    Router::new()
}
