let read_whole_chan chan =
  let len = in_channel_length chan in
  let result = Bytes.create len in
  really_input chan result 0 len;
  Bytes.to_string result

let read_whole_file filename =
  let chan = open_in filename in
  read_whole_chan chan

let inc_hashtbl (tbl : ('a, int) Hashtbl.t) (x : 'a) (inc : int) :
    ('a, int) Hashtbl.t =
  if Hashtbl.mem tbl x then begin
    let old_value = Hashtbl.find tbl x in
    Hashtbl.replace tbl x (old_value + inc)
  end
  else Hashtbl.add tbl x inc;
  tbl
