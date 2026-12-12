use super::{
    RawSnifferRecord,
    raw_bits::{CC, CQ, RC, RQ},
};

#[derive(Debug)]
pub struct CQDescriptor {
    pub a: CQ::Descriptor0Fields,
    pub b: CQ::Descriptor1Fields,
    pub c: CQ::Descriptor2Fields,
    pub user: CQ::UserFields,
}

impl From<&RawSnifferRecord> for CQDescriptor {
    fn from(pkt: &RawSnifferRecord) -> Self {
        Self {
            a: CQ::Descriptor0::from(pkt).to_fields(),
            b: CQ::Descriptor1::from(pkt).to_fields(),
            c: CQ::Descriptor2::from(pkt).to_fields(),
            user: CQ::User::from(pkt).to_fields(),
        }
    }
}

#[derive(Debug)]
pub struct CCDescriptor {
    pub a: CC::Descriptor0Fields,
    pub b: CC::Descriptor1Fields,
    pub c: CC::Descriptor2Fields,
}

impl From<&RawSnifferRecord> for CCDescriptor {
    fn from(pkt: &RawSnifferRecord) -> Self {
        Self {
            a: CC::Descriptor0::from(pkt).to_fields(),
            b: CC::Descriptor1::from(pkt).to_fields(),
            c: CC::Descriptor2::from(pkt).to_fields(),
        }
    }
}

#[derive(Debug)]
pub struct RQDescriptor {
    pub a: RQ::Descriptor0Fields,
    pub b: RQ::Descriptor1Fields,
    pub c: RQ::Descriptor2Fields,
    pub user: RQ::UserFields,
}

impl From<&RawSnifferRecord> for RQDescriptor {
    fn from(pkt: &RawSnifferRecord) -> Self {
        Self {
            a: RQ::Descriptor0::from(pkt).to_fields(),
            b: RQ::Descriptor1::from(pkt).to_fields(),
            c: RQ::Descriptor2::from(pkt).to_fields(),
            user: RQ::User::from(pkt).to_fields(),
        }
    }
}

#[derive(Debug)]
pub struct RCDescriptor {
    pub a: RC::Descriptor0Fields,
    pub b: RC::Descriptor1Fields,
    pub c: RC::Descriptor2Fields,
    pub user: RC::UserFields,
}

impl From<&RawSnifferRecord> for RCDescriptor {
    fn from(pkt: &RawSnifferRecord) -> Self {
        Self {
            a: RC::Descriptor0::from(pkt).to_fields(),
            b: RC::Descriptor1::from(pkt).to_fields(),
            c: RC::Descriptor2::from(pkt).to_fields(),
            user: RC::User::from(pkt).to_fields(),
        }
    }
}

#[derive(Debug)]
pub enum Descriptor {
    CQ(CQDescriptor),
    CC(CCDescriptor),
    RQ(RQDescriptor),
    RC(RCDescriptor),
}

impl Descriptor {
    pub fn from_start_packet(pkt: &RawSnifferRecord) -> Self {
        match pkt.last_kind_keep.kind().get() {
            0 => Descriptor::CQ(CQDescriptor::from(pkt)),
            1 => Descriptor::CC(CCDescriptor::from(pkt)),
            2 => Descriptor::RQ(RQDescriptor::from(pkt)),
            3 => Descriptor::RC(RCDescriptor::from(pkt)),
            _ => panic!("Unknown type"),
        }
    }
}
