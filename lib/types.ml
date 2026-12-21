type side = Buy | Sell
type order = { id : int; side : side; price : int; mutable qty : int }
type trade = { maker_id : int; taker_id : int; price : int; qty : int }
