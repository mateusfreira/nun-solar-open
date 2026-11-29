//! Felicity Solar inverters: FSolar cloud (plant energy flow + per-inverter
//! snapshots), Modbus TCP / RTU-over-TCP, and Solarman V5 Wi-Fi loggers.

pub mod cloud;
pub mod cloud_collector;
pub mod modbus;
pub mod onboarding;
pub mod registers;
mod rsa;
pub mod solarman;

use std::collections::BTreeMap;
use std::time::Duration;

use nunsolar_collector_common::{now_ms, poll_secs, send, Device, Reading, Sink};
use serde_json::Value;

pub use cloud::FelicityCloudClient;
pub use cloud_collector::CloudCollector;
use modbus::{Framing, ModbusClient, RegisterSource};
use solarman::SolarmanV5Client;

#[derive(Debug, Clone, PartialEq)]
pub enum Transport {
    ModbusTcp { host: String, port: u16, unit: u8 },
    RtuOverTcp { host: String, port: u16, unit: u8 },
    Solarman { host: String, port: u16, logger_serial: u32, slave_id: u8 },
}

/// How one device is read, decided from its row and the settings.
#[derive(Debug, Clone, PartialEq)]
pub enum Plan {
    Cloud { user_name: String, password: String, token: Option<String>, plant_id: String, poll: Duration, timezone: String },
    Local { transport: Transport, poll: Duration },
}

fn num_field(d: &Device, k: &str) -> Option<u64> {
    match d.connection_info.get(k)? {
        Value::Number(n) => n.as_u64(),
        Value::String(s) => s.trim().parse().ok(),
        _ => None,
    }
}

/// Same selection as the original collector factory; Err is why it cannot be read.
pub fn plan(d: &Device, settings: &BTreeMap<String, String>, timezone: &str) -> Result<Plan, String> {
    let s = |k: &str| d.conn_str(k).filter(|v| !v.is_empty()).map(str::to_string);
    let slave = num_field(d, "slaveId").unwrap_or(1) as u8;
    match d.connection_type() {
        "fsolar_cloud" => {
            let token = settings.get("felicity_cloud_token").filter(|t| !t.is_empty()).cloned();
            let (user, pass) = (s("cloudUserName"), s("cloudPassword"));
            if token.is_none() && (user.is_none() || pass.is_none()) {
                return Err("The FSolar account email and password are not stored on this device.".into());
            }
            let plant_id = s("cloudStationId").ok_or("No FSolar plant is set on this device.")?;
            Ok(Plan::Cloud {
                user_name: user.unwrap_or_default(),
                password: pass.unwrap_or_default(),
                token,
                plant_id,
                poll: poll_secs(settings, "felicity_cloud_poll_interval", 60),
                timezone: timezone.to_string(),
            })
        }
        "solarman_v5" => {
            let host = s("host").ok_or("The Solarman logger address is missing on this device.")?;
            let serial = num_field(d, "loggerSerial").ok_or("The Solarman logger serial number is missing on this device.")?;
            Ok(Plan::Local {
                transport: Transport::Solarman {
                    host,
                    port: num_field(d, "port").unwrap_or(8899) as u16,
                    logger_serial: serial as u32,
                    slave_id: slave,
                },
                poll: poll_secs(settings, "felicity_poll_interval", 5),
            })
        }
        "modbus_tcp" => {
            let host = s("host").ok_or("The inverter's Modbus address is missing on this device.")?;
            Ok(Plan::Local {
                transport: Transport::ModbusTcp { host, port: num_field(d, "port").unwrap_or(502) as u16, unit: slave },
                poll: poll_secs(settings, "felicity_poll_interval", 5),
            })
        }
        "modbus_rtu" => match s("host") {
            // RTU frames through a serial-to-TCP bridge.
            Some(host) => Ok(Plan::Local {
                transport: Transport::RtuOverTcp { host, port: num_field(d, "port").unwrap_or(502) as u16, unit: slave },
                poll: poll_secs(settings, "felicity_poll_interval", 5),
            }),
            None => Err("Serial-port Modbus is not supported on this server: put the inverter behind a Modbus TCP / RTU-over-TCP bridge and set its host.".into()),
        },
        other => Err(format!("Unknown Felicity connection type \"{other}\".")),
    }
}

enum Source {
    Modbus(ModbusClient),
    Solarman(SolarmanV5Client),
}

impl RegisterSource for Source {
    async fn read_input_registers(&mut self, start: u16, quantity: u16) -> anyhow::Result<Vec<u16>> {
        match self {
            Source::Modbus(c) => c.read_input_registers(start, quantity).await,
            Source::Solarman(c) => c.read_input_registers(start, quantity).await,
        }
    }
}

async fn open(t: &Transport) -> anyhow::Result<Source> {
    Ok(match t {
        Transport::ModbusTcp { host, port, unit } => Source::Modbus(ModbusClient::connect(host, *port, *unit, Framing::Tcp).await?),
        Transport::RtuOverTcp { host, port, unit } => Source::Modbus(ModbusClient::connect(host, *port, *unit, Framing::RtuOverTcp).await?),
        Transport::Solarman { host, port, logger_serial, slave_id } => {
            Source::Solarman(SolarmanV5Client::connect(host, *port, *logger_serial, *slave_id).await?)
        }
    })
}

/// One Modbus poll: the register block mapped to readings.
pub async fn poll_registers<S: RegisterSource>(src: &mut S) -> anyhow::Result<Vec<Reading>> {
    let data = src.read_input_registers(0, registers::registers_to_read()).await?;
    registers::modbus_readings(&data)
}

/// Runs the collector until aborted (or until it fails and must be restarted).
pub async fn run(plan: Plan, device_id: String, sink: Sink) -> anyhow::Result<()> {
    match plan {
        Plan::Cloud { user_name, password, token, plant_id, poll, timezone } => {
            let client = FelicityCloudClient::new(&user_name, &password, token);
            CloudCollector::new(client, &device_id, &plant_id, poll, &timezone).run(sink).await
        }
        Plan::Local { transport, poll } => {
            let mut src = open(&transport).await?;
            tracing::info!(device = %device_id, "Felicity collector started");
            loop {
                match poll_registers(&mut src).await {
                    Ok(readings) => send(&sink, &device_id, now_ms(), readings)?,
                    Err(e) => {
                        tracing::error!(device = %device_id, "Felicity poll failed: {e:#}");
                        // Reconnect; if that fails too the manager restarts us with backoff.
                        src = open(&transport).await?;
                        tracing::info!(device = %device_id, "Felicity reconnected");
                    }
                }
                tokio::time::sleep(poll).await;
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use serde_json::json;

    fn dev(ci: Value) -> Device {
        serde_json::from_value(json!({"id":"d","name":"Inv","type":"felicity_inverter","enabled":true,"connectionInfo": ci})).unwrap()
    }

    fn settings(pairs: &[(&str, &str)]) -> BTreeMap<String, String> {
        pairs.iter().map(|(k, v)| (k.to_string(), v.to_string())).collect()
    }

    #[test]
    fn cloud_plan_needs_a_sign_in_or_token_and_a_plant() {
        let none = settings(&[]);
        let e = plan(&dev(json!({"type":"fsolar_cloud","slaveId":1,"cloudStationId":"1"})), &none, "UTC").unwrap_err();
        assert!(e.contains("email and password"));
        let e = plan(&dev(json!({"type":"fsolar_cloud","slaveId":1,"cloudUserName":"a","cloudPassword":"b"})), &none, "UTC").unwrap_err();
        assert!(e.contains("No FSolar plant"));
        let p = plan(&dev(json!({"type":"fsolar_cloud","slaveId":1,"cloudStationId":"1"})), &settings(&[("felicity_cloud_token", "tok"), ("felicity_cloud_poll_interval", "90")]), "America/Sao_Paulo").unwrap();
        assert_eq!(
            p,
            Plan::Cloud { user_name: String::new(), password: String::new(), token: Some("tok".into()), plant_id: "1".into(), poll: Duration::from_secs(90), timezone: "America/Sao_Paulo".into() }
        );
        let Plan::Cloud { poll, .. } = plan(&dev(json!({"type":"fsolar_cloud","cloudUserName":"a","cloudPassword":"b","cloudStationId":"1"})), &none, "UTC").unwrap() else { panic!() };
        assert_eq!(poll, Duration::from_secs(60));
    }

    #[test]
    fn local_plans() {
        let s = settings(&[]);
        assert_eq!(
            plan(&dev(json!({"type":"solarman_v5","host":"10.0.0.5","loggerSerial":2712345678u32,"slaveId":1})), &s, "UTC").unwrap(),
            Plan::Local { transport: Transport::Solarman { host: "10.0.0.5".into(), port: 8899, logger_serial: 2712345678, slave_id: 1 }, poll: Duration::from_secs(5) }
        );
        assert_eq!(
            plan(&dev(json!({"type":"modbus_tcp","host":"h","slaveId":3})), &settings(&[("felicity_poll_interval", "10")]), "UTC").unwrap(),
            Plan::Local { transport: Transport::ModbusTcp { host: "h".into(), port: 502, unit: 3 }, poll: Duration::from_secs(10) }
        );
        assert!(plan(&dev(json!({"type":"modbus_rtu","serialPort":"/dev/ttyUSB0","slaveId":1})), &s, "UTC").is_err());
        assert!(matches!(plan(&dev(json!({"type":"modbus_rtu","host":"bridge","port":4196,"slaveId":1})), &s, "UTC").unwrap(),
            Plan::Local { transport: Transport::RtuOverTcp { port: 4196, .. }, .. }));
    }

    struct Fixed(Vec<u16>);
    impl RegisterSource for Fixed {
        async fn read_input_registers(&mut self, start: u16, quantity: u16) -> anyhow::Result<Vec<u16>> {
            assert_eq!((start, quantity), (0, 14));
            Ok(self.0.clone())
        }
    }

    #[tokio::test]
    async fn modbus_poll_reads_the_whole_block() {
        let rs = poll_registers(&mut Fixed(vec![2300, 500, 2200, 500, 1000, 800, 45, 3800, 520, 15, 85, 35, 50, 3200])).await.unwrap();
        assert_eq!(rs.len(), 15);
        assert_eq!(rs.last().unwrap().metric_name, "pv_power");
    }
}
