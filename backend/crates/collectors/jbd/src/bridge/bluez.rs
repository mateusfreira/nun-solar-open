//! [`BleBackend`] over the host's BlueZ, with `bluer` (feature `ble`, Linux).
//!
//! NOTE: written against bluer 0.17's API but not compiled in this repo's CI
//! on macOS (bluer needs libdbus). Build it on the Linux host with
//! `cargo build -p nunsolar-jbd --features ble --bin jbd-bridge`.
//!
//! In a container it needs /run/dbus mounted (read-only is enough) and, on
//! hosts where AppArmor mediates D-Bus, `security_opt: apparmor=unconfined`.

use std::collections::HashMap;
use std::str::FromStr;
use std::sync::{Arc, Mutex};

use bluer::gatt::remote::{Characteristic, CharacteristicWriteRequest};
use bluer::gatt::WriteOp;
use bluer::{Address, DiscoveryFilter, DiscoveryTransport};
use futures_util::future::BoxFuture;
use futures_util::StreamExt;
use tokio::sync::mpsc::{self, UnboundedReceiver};
use tokio::task::JoinHandle;

use super::ble::{BleAdapter, BleBackend, BleDevice};
use crate::protocol::{JBD_NOTIFY_UUID, JBD_WRITE_UUID};

pub struct BluezBackend {
    session: bluer::Session,
    discovery: Mutex<Option<JoinHandle<()>>>,
    links: Mutex<HashMap<String, (Characteristic, JoinHandle<()>)>>,
}

impl BluezBackend {
    pub async fn open() -> anyhow::Result<Arc<dyn BleBackend>> {
        let session = bluer::Session::new().await?;
        Ok(Arc::new(BluezBackend { session, discovery: Mutex::new(None), links: Mutex::new(HashMap::new()) }))
    }

    /// A powered adapter if there is one, else the first.
    async fn pick(&self) -> anyhow::Result<Option<bluer::Adapter>> {
        let mut first = None;
        for name in self.session.adapter_names().await? {
            let a = self.session.adapter(&name)?;
            if a.is_powered().await.unwrap_or(false) {
                return Ok(Some(a));
            }
            first.get_or_insert(a);
        }
        Ok(first)
    }

    async fn adapter_or_fail(&self) -> anyhow::Result<bluer::Adapter> {
        self.pick().await?.ok_or_else(|| anyhow::anyhow!("This server has no Bluetooth adapter."))
    }

    async fn device(&self, address: &str) -> anyhow::Result<bluer::Device> {
        let a = self.adapter_or_fail().await?;
        Ok(a.device(Address::from_str(address)?)?)
    }
}

impl BleBackend for BluezBackend {
    fn is_closed(&self) -> bool {
        false
    }

    fn adapter(&self) -> BoxFuture<'_, anyhow::Result<Option<BleAdapter>>> {
        Box::pin(async move {
            let Some(a) = self.pick().await? else { return Ok(None) };
            Ok(Some(BleAdapter { address: a.address().await.ok().map(|x| x.to_string()), powered: a.is_powered().await.unwrap_or(false) }))
        })
    }

    fn start_discovery(&self) -> BoxFuture<'_, anyhow::Result<()>> {
        Box::pin(async move {
            let a = self.adapter_or_fail().await?;
            // A filter is only an optimisation.
            let _ = a.set_discovery_filter(DiscoveryFilter { transport: DiscoveryTransport::Le, ..Default::default() }).await;
            let mut events = a.discover_devices().await?;
            // Discovery lasts as long as the event stream lives; drain it in the background.
            let task = tokio::spawn(async move { while events.next().await.is_some() {} });
            if let Some(old) = self.discovery.lock().unwrap().replace(task) {
                old.abort();
            }
            Ok(())
        })
    }

    fn stop_discovery(&self) -> BoxFuture<'_, ()> {
        Box::pin(async move {
            if let Some(t) = self.discovery.lock().unwrap().take() {
                t.abort();
            }
        })
    }

    fn devices(&self) -> BoxFuture<'_, anyhow::Result<Vec<BleDevice>>> {
        Box::pin(async move {
            let a = self.adapter_or_fail().await?;
            let mut out = vec![];
            for addr in a.device_addresses().await? {
                let Ok(d) = a.device(addr) else { continue };
                out.push(BleDevice {
                    address: addr.to_string().to_uppercase(),
                    name: d.name().await.ok().flatten().or(d.alias().await.ok()),
                    rssi: d.rssi().await.ok().flatten().map(i32::from),
                    uuids: d.uuids().await.ok().flatten().map(|u| u.iter().map(|x| x.to_string()).collect()).unwrap_or_default(),
                    connected: d.is_connected().await.unwrap_or(false),
                });
            }
            Ok(out)
        })
    }

    fn connect<'a>(&'a self, address: &'a str) -> BoxFuture<'a, anyhow::Result<()>> {
        Box::pin(async move { Ok(self.device(address).await?.connect().await?) })
    }

    fn disconnect<'a>(&'a self, address: &'a str) -> BoxFuture<'a, anyhow::Result<()>> {
        Box::pin(async move {
            if let Some((_, t)) = self.links.lock().unwrap().remove(address) {
                t.abort();
            }
            Ok(self.device(address).await?.disconnect().await?)
        })
    }

    fn services_resolved<'a>(&'a self, address: &'a str) -> BoxFuture<'a, anyhow::Result<bool>> {
        Box::pin(async move { Ok(self.device(address).await?.is_services_resolved().await?) })
    }

    fn open_jbd<'a>(&'a self, address: &'a str) -> BoxFuture<'a, anyhow::Result<Option<UnboundedReceiver<Vec<u8>>>>> {
        Box::pin(async move {
            let d = self.device(address).await?;
            let (mut notify, mut write) = (None, None);
            for s in d.services().await? {
                for c in s.characteristics().await? {
                    let uuid = c.uuid().await?.to_string();
                    if uuid == JBD_NOTIFY_UUID {
                        notify = Some(c);
                    } else if uuid == JBD_WRITE_UUID {
                        write = Some(c);
                    }
                }
            }
            let (Some(notify), Some(write)) = (notify, write) else { return Ok(None) };
            let mut stream = Box::pin(notify.notify().await?);
            let (tx, rx) = mpsc::unbounded_channel();
            let task = tokio::spawn(async move {
                while let Some(v) = stream.next().await {
                    if tx.send(v).is_err() {
                        break;
                    }
                }
            });
            if let Some((_, old)) = self.links.lock().unwrap().insert(address.to_string(), (write, task)) {
                old.abort();
            }
            Ok(Some(rx))
        })
    }

    fn write<'a>(&'a self, address: &'a str, bytes: &'a [u8]) -> BoxFuture<'a, anyhow::Result<()>> {
        Box::pin(async move {
            let c = self.links.lock().unwrap().get(address).map(|(c, _)| c.clone()).ok_or_else(|| anyhow::anyhow!("not connected"))?;
            let req = CharacteristicWriteRequest { op_type: WriteOp::Command, ..Default::default() };
            Ok(c.write_ext(bytes, &req).await?)
        })
    }

    fn close_jbd<'a>(&'a self, address: &'a str) -> BoxFuture<'a, ()> {
        Box::pin(async move {
            // Dropping the notification stream ends the notifications.
            if let Some((_, t)) = self.links.lock().unwrap().remove(address) {
                t.abort();
            }
        })
    }
}
