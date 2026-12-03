let mut a = ArrayList.new();
&mut a |> ArrayList.push_back(123);
&mut a |> ArrayList.push_back(1);
&mut a |> ArrayList.push_back(3);
&mut a |> ArrayList.push_back(2);
&mut a |> ArrayList.sort;
debug.println(&a |> ArrayList.length);
debug.println(&a |> ArrayList.at(0));
debug.println(a);
