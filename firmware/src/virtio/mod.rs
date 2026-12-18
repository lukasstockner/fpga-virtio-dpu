pub mod features {
    #[allow(unused)]
    pub const INDIRECT_DESC: u64 = 1 << 28;
    pub const EVENT_IDX: u64 = 1 << 29;
    pub const VERSION_1: u64 = 1 << 32;
    pub const ACCESS_PLATFORM: u64 = 1 << 33;
    pub const RING_PACKED: u64 = 1 << 34;
    pub const IN_ORDER: u64 = 1 << 35;
    pub const ORDER_PLATFORM: u64 = 1 << 36;
    pub const SR_IOV: u64 = 1 << 37;
    pub const NOTIFICATION_DATA: u64 = 1 << 38;
    pub const NOTIF_CONFIG_DATA: u64 = 1 << 39;
    pub const RING_RESET: u64 = 1 << 40;
    pub const ADMIN_VQ: u64 = 1 << 41;
    pub const SUSPEND: u64 = 1 << 43;
}

pub const FEATURES: u64 = features::VERSION_1
    | features::ACCESS_PLATFORM
    | features::RING_PACKED
    | features::IN_ORDER
    | features::ORDER_PLATFORM
    | features::SR_IOV
    | features::NOTIFICATION_DATA;

pub const MANDATORY_FEATURES: u64 = features::VERSION_1 | features::RING_PACKED;

pub mod blk;
