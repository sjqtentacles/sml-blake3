signature BLAKE3 = sig
  (* Raised by hashKeyed / hashKeyedHex when the key is not 32 bytes. *)
  exception InvalidKeyLength
  (* Raised by hashLen / hashLenHex when the output length is negative. *)
  exception InvalidLength

  val hash          : string -> string
  val hashHex       : string -> string
  val hashKeyed     : string -> string -> string
  val hashKeyedHex  : string -> string -> string
  val deriveKey     : string -> string -> string
  val deriveKeyHex  : string -> string -> string
  val hashLen       : int -> string -> string
  val hashLenHex    : int -> string -> string
end
