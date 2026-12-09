#![allow(dead_code)]
use redb::TableDefinition;

pub type SHA512Digest = [u8; 64];

#[repr(u8)]
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord)]
pub enum MetaKeys {
  Version = 0,
}
pub const VERSION: u32 = 0;

pub const META: TableDefinition<u8, u32> = TableDefinition::new("meta");
pub const INDEX: TableDefinition<&SHA512Digest, u32> = TableDefinition::new("index");
