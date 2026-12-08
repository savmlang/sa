use std::{fmt::Display, process::exit};

use crate::logger;

pub trait ErrorLogger {
  type Out;

  fn else_emit_error<T: Display>(self, err: T) -> Self::Out;

  fn else_ice<T: Display>(self, err: T) -> Self::Out;
}

impl ErrorLogger for bool {
  type Out = ();

  fn else_emit_error<M: Display>(self, err: M) -> Self::Out {
    if !self {
      logger::err(err);
      exit(1);
    }
  }

  fn else_ice<T: Display>(self, err: T) -> Self::Out {
    if !self {
      logger::ice(err);
      exit(1);
    }
  }
}

impl<T> ErrorLogger for Option<T> {
  type Out = T;

  fn else_emit_error<E: Display>(self, err: E) -> Self::Out {
    self.unwrap_or_else(|| {
      logger::err(err);
      exit(1);
    })
  }

  fn else_ice<M: Display>(self, err: M) -> Self::Out {
    self.unwrap_or_else(|| {
      logger::ice(err);
      exit(1);
    })
  }
}

impl<T, E: Display> ErrorLogger for Result<T, E> {
  type Out = T;

  fn else_emit_error<M: Display>(self, err: M) -> Self::Out {
    self.unwrap_or_else(|e| {
      logger::err(err);
      logger::debug(e);
      exit(1);
    })
  }

  fn else_ice<M: Display>(self, err: M) -> Self::Out {
    self.unwrap_or_else(|e| {
      logger::debug(e);
      logger::ice(err);

      exit(1);
    })
  }
}
