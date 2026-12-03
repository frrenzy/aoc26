module CounterMake (K : Map.OrderedType) = struct
  include Map.Make (K)

  let count_of_list ls =
    let changer = function None -> Some 1 | Some x -> Some (x + 1) in
    let folder map k = update k changer map in
    List.fold_left folder empty ls
end
