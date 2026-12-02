let mut a = ArrayList.new[Int]();
&mut a |> ArrayList.push_back[Int](123);
&mut a |> ArrayList.push_back[Int](1);
&mut a |> ArrayList.push_back[Int](3);
&mut a |> ArrayList.push_back[Int](2);
&mut a |> ArrayList.sort[Int];
debug.println(&a |> ArrayList.length[Int]);
debug.println(&a |> ArrayList.at[Int](0));
debug.println(a);
