use core::fmt::Display;

use embedded_hal_async::i2c::I2c as _;
use log::{debug, error, info, warn};

use dpu_hal::i2c::I2c;

const SFP_ADDRESS: u8 = 0x50;
const CDR_FIELD: u8 = 0x62;

pub async fn detect_module(i2c: &mut I2c) -> bool {
    // Perform I2C bus scan
    if i2c.poll(0x50).await {
        info!("Found SFP module!");
        true
    } else {
        warn!("No I2C response from SFP module");
        false
    }
}

struct HexDump<'a>(&'a [u8]);
impl<'a> Display for HexDump<'a> {
    fn fmt(&self, f: &mut core::fmt::Formatter<'_>) -> core::fmt::Result {
        for (i, chunk) in self.0.chunks(16).enumerate() {
            write!(f, "{:04x}  ", 16 * i)?;
            for byte in chunk {
                write!(f, " {byte:02x}")?;
            }
            write!(f, "\n")?;
        }
        Ok(())
    }
}

pub async fn dump_module(i2c: &mut I2c) {
    let mut data = [0; 256];
    if let Err(e) = i2c.write_read(SFP_ADDRESS, &[0x0], &mut data).await {
        error!("Error while reading SFP module: {e:?}");
    } else {
        debug!("SFP module content:\n{}", HexDump(&data));
    }
}

pub async fn configure_cdr(i2c: &mut I2c, enable: bool) {
    let mut data = [0; 1];
    if let Err(e) = i2c.write_read(SFP_ADDRESS, &[CDR_FIELD], &mut data).await {
        error!("Error while reading SFP module's CDR status: {e:?}");
        return;
    }
    let wanted = if enable { 0xff } else { 0 };
    if data[0] == wanted {
        debug!("SFP module's CDR status is already correct");
        return;
    }
    if let Err(e) = i2c.write(SFP_ADDRESS, &[CDR_FIELD, wanted]).await {
        error!("Configuring SFP module's CDR failed: {e:?}!");
    } else {
        if let Err(e) = i2c.write_read(SFP_ADDRESS, &[CDR_FIELD], &mut data).await {
            error!("Reading SFP module's new CDR value failed: {e:?}!");
        } else {
            info!("Configured SFP module's CDR!");
        }
    }
}
