// unit: millimetres
scale_factor = 1.5;
translate_offset = [0, 0, 0];
bbox_size = undef;
cut_z_min = undef;
cut_z_max = undef;
cut_extent = 1000;
translate([0, 0, 0]) scale(1.5) import("\"mesh/clean.stl\"");

