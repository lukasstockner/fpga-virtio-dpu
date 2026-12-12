#![allow(non_snake_case)]

#[bitpiece::bitpiece(3, all)]
#[derive(Debug)]
pub struct Attributes {
    no_snoop: bool,
    relaxed_ordering: bool,
    id_based_ordering: bool,
}

pub mod CQ {
    use crate::pcie::RawSnifferRecord;

    #[bitpiece::bitpiece(64, all)]
    #[derive(Debug)]
    pub struct Descriptor0 {
        pub address_type: bitpiece::B2,
        pub address_dw: bitpiece::B62,
    }
    impl From<&RawSnifferRecord> for Descriptor0 {
        fn from(pkt: &RawSnifferRecord) -> Self {
            assert_eq!(pkt.last_kind_keep.kind().get(), 0);
            Descriptor0::from_bits(u64::from_le_bytes(pkt.data[0..8].try_into().unwrap()))
        }
    }

    #[bitpiece::bitpiece(32, all)]
    #[derive(Debug)]
    pub struct Descriptor1 {
        pub dword_count: bitpiece::B11,
        pub req_type: bitpiece::B4,
        pub reserved1: bool,
        pub requester: bitpiece::B16,
    }
    impl From<&RawSnifferRecord> for Descriptor1 {
        fn from(pkt: &RawSnifferRecord) -> Self {
            assert_eq!(pkt.last_kind_keep.kind().get(), 0);
            Descriptor1::from_bits(u32::from_le_bytes(pkt.data[8..12].try_into().unwrap()))
        }
    }

    #[bitpiece::bitpiece(32, all)]
    #[derive(Debug)]
    pub struct Descriptor2 {
        pub tag: bitpiece::B8,
        pub function: bitpiece::B8,
        pub bar: bitpiece::B3,
        pub bar_aperture: bitpiece::B6,
        pub tc: bitpiece::B3,
        pub attrs: super::Attributes,
        pub reserved2: bool,
    }
    impl From<&RawSnifferRecord> for Descriptor2 {
        fn from(pkt: &RawSnifferRecord) -> Self {
            assert_eq!(pkt.last_kind_keep.kind().get(), 0);
            Descriptor2::from_bits(u32::from_le_bytes(pkt.data[12..16].try_into().unwrap()))
        }
    }

    #[bitpiece::bitpiece(53, all)]
    #[derive(Debug)]
    pub struct User {
        pub first_be: bitpiece::B4,
        pub last_be: bitpiece::B4,
        pub byte_en: bitpiece::B32,
        pub sop: bool,
        pub discontinue: bool,
        pub tph_present: bool,
        pub tph_type: bitpiece::B2,
        pub tph_st_tag: bitpiece::B8,
    }
    impl From<&RawSnifferRecord> for User {
        fn from(pkt: &RawSnifferRecord) -> Self {
            assert_eq!(pkt.last_kind_keep.kind().get(), 0);
            User::from_bits(u64::from_le_bytes(pkt.user[0..8].try_into().unwrap()))
        }
    }
}

pub mod CC {
    use crate::pcie::RawSnifferRecord;

    #[bitpiece::bitpiece(32, all)]
    #[derive(Debug)]
    pub struct Descriptor0 {
        pub lower_addr: bitpiece::B7,
        pub reserved1: bool,
        pub address_type: bitpiece::B2,
        pub reserved2: bitpiece::B6,
        pub byte_count: bitpiece::B13,
        pub locked_read: bool,
        pub reserved3: bitpiece::B2,
    }
    impl From<&RawSnifferRecord> for Descriptor0 {
        fn from(pkt: &RawSnifferRecord) -> Self {
            assert_eq!(pkt.last_kind_keep.kind().get(), 1);
            Descriptor0::from_bits(u32::from_le_bytes(pkt.data[0..4].try_into().unwrap()))
        }
    }

    #[bitpiece::bitpiece(32, all)]
    #[derive(Debug)]
    pub struct Descriptor1 {
        pub dword_count: bitpiece::B11,
        pub status: bitpiece::B3,
        pub poisoned: bool,
        pub reserved4: bool,
        pub requester: bitpiece::B16,
    }
    impl From<&RawSnifferRecord> for Descriptor1 {
        fn from(pkt: &RawSnifferRecord) -> Self {
            assert_eq!(pkt.last_kind_keep.kind().get(), 1);
            Descriptor1::from_bits(u32::from_le_bytes(pkt.data[4..8].try_into().unwrap()))
        }
    }

    #[bitpiece::bitpiece(32, all)]
    #[derive(Debug)]
    pub struct Descriptor2 {
        pub tag: bitpiece::B8,
        pub completer_func: bitpiece::B8,
        pub completer_bus: bitpiece::B8,
        pub completer_id_enable: bool,
        pub tc: bitpiece::B3,
        pub attrs: super::Attributes,
        pub force_ecrc: bool,
    }
    impl From<&RawSnifferRecord> for Descriptor2 {
        fn from(pkt: &RawSnifferRecord) -> Self {
            assert_eq!(pkt.last_kind_keep.kind().get(), 1);
            Descriptor2::from_bits(u32::from_le_bytes(pkt.data[8..12].try_into().unwrap()))
        }
    }
}

pub mod RQ {
    use crate::pcie::RawSnifferRecord;

    #[bitpiece::bitpiece(64, all)]
    #[derive(Debug)]
    pub struct Descriptor0 {
        pub address_type: bitpiece::B2,
        pub address_dw: bitpiece::B62,
    }
    impl From<&RawSnifferRecord> for Descriptor0 {
        fn from(pkt: &RawSnifferRecord) -> Self {
            assert_eq!(pkt.last_kind_keep.kind().get(), 2);
            Descriptor0::from_bits(u64::from_le_bytes(pkt.data[0..8].try_into().unwrap()))
        }
    }

    #[bitpiece::bitpiece(32, all)]
    #[derive(Debug)]
    pub struct Descriptor1 {
        pub dword_count: bitpiece::B11,
        pub req_type: bitpiece::B4,
        pub poisoned: bool,
        pub requester: bitpiece::B16,
    }
    impl From<&RawSnifferRecord> for Descriptor1 {
        fn from(pkt: &RawSnifferRecord) -> Self {
            assert_eq!(pkt.last_kind_keep.kind().get(), 2);
            Descriptor1::from_bits(u32::from_le_bytes(pkt.data[8..12].try_into().unwrap()))
        }
    }

    #[bitpiece::bitpiece(32, all)]
    #[derive(Debug)]
    pub struct Descriptor2 {
        pub tag: bitpiece::B8,
        pub completer: bitpiece::B16,
        pub requester_id_enable: bool,
        pub tc: bitpiece::B3,
        pub attrs: super::Attributes,
        pub force_ecrc: bool,
    }
    impl From<&RawSnifferRecord> for Descriptor2 {
        fn from(pkt: &RawSnifferRecord) -> Self {
            assert_eq!(pkt.last_kind_keep.kind().get(), 2);
            Descriptor2::from_bits(u32::from_le_bytes(pkt.data[12..16].try_into().unwrap()))
        }
    }

    #[bitpiece::bitpiece(62, all)]
    #[derive(Debug)]
    pub struct User {
        pub first_be: bitpiece::B4,
        pub last_be: bitpiece::B4,
        pub addr_offset: bitpiece::B3,
        pub discontinue: bool,
        pub tph_present: bool,
        pub tph_type: bitpiece::B2,
        pub tph_indirect_tag_en: bool,
        pub tph_st_tag: bitpiece::B8,
        pub seq_num_lo: bitpiece::B4,
        pub parity: bitpiece::B32,
        pub seq_num_hi: bitpiece::B2,
    }
    impl From<&RawSnifferRecord> for User {
        fn from(pkt: &RawSnifferRecord) -> Self {
            assert_eq!(pkt.last_kind_keep.kind().get(), 2);
            User::from_bits(u64::from_le_bytes(pkt.user[0..8].try_into().unwrap()))
        }
    }
}

pub mod RC {
    use crate::pcie::RawSnifferRecord;

    #[bitpiece::bitpiece(32, all)]
    #[derive(Debug)]
    pub struct Descriptor0 {
        pub lower_addr: bitpiece::B12,
        pub error_code: bitpiece::B4,
        pub byte_count: bitpiece::B13,
        pub locked_read: bool,
        pub request_completed: bool,
        pub reserved: bool,
    }
    impl From<&RawSnifferRecord> for Descriptor0 {
        fn from(pkt: &RawSnifferRecord) -> Self {
            assert_eq!(pkt.last_kind_keep.kind().get(), 3);
            Descriptor0::from_bits(u32::from_le_bytes(pkt.data[0..4].try_into().unwrap()))
        }
    }

    #[bitpiece::bitpiece(32, all)]
    #[derive(Debug)]
    pub struct Descriptor1 {
        pub dword_count: bitpiece::B11,
        pub status: bitpiece::B3,
        pub poisoned: bool,
        pub reserved: bool,
        pub requester: bitpiece::B16,
    }
    impl From<&RawSnifferRecord> for Descriptor1 {
        fn from(pkt: &RawSnifferRecord) -> Self {
            assert_eq!(pkt.last_kind_keep.kind().get(), 3);
            Descriptor1::from_bits(u32::from_le_bytes(pkt.data[4..8].try_into().unwrap()))
        }
    }

    #[bitpiece::bitpiece(32, all)]
    #[derive(Debug)]
    pub struct Descriptor2 {
        pub tag: bitpiece::B8,
        pub completer: bitpiece::B16,
        pub reserved_0: bool,
        pub tc: bitpiece::B3,
        pub attrs: super::Attributes,
        pub reserved_1: bool,
    }
    impl From<&RawSnifferRecord> for Descriptor2 {
        fn from(pkt: &RawSnifferRecord) -> Self {
            assert_eq!(pkt.last_kind_keep.kind().get(), 3);
            Descriptor2::from_bits(u32::from_le_bytes(pkt.data[8..12].try_into().unwrap()))
        }
    }

    #[bitpiece::bitpiece(43, all)]
    #[derive(Debug)]
    pub struct User {
        pub byte_en: bitpiece::B32,
        pub is_sof_0: bool,
        pub is_sof_1: bool,
        pub is_eof_0: bitpiece::B4,
        pub is_eof_1: bitpiece::B4,
        pub discontinue: bool,
        // Disabled since it exceeds bitpiece's limit
        // parity: bitpiece::B32,
    }
    impl From<&RawSnifferRecord> for User {
        fn from(pkt: &RawSnifferRecord) -> Self {
            assert_eq!(pkt.last_kind_keep.kind().get(), 3);
            User::from_bits(u64::from_le_bytes(pkt.user[0..8].try_into().unwrap()))
        }
    }
}
