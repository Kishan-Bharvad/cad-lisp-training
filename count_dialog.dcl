count_dialog : dialog {
    label = "Block Count";
  // :boxed_column {
    : row {
        : radio_button {
            key = "to_csv";
            label = "CSV";
        }
        : radio_button {
            key = "to_table";
            label = "Table";
            // action = "close_dialog_and_save();";  
        }
    }

    : spacer { width = 0; height = 5; }  // Add some spacing

    : row {
        : button {
            key = "save";
            label = "Save";
            is_default = true;
        }
        : button {
            key = "cancel";
            is_cancel = true;
            label = "Cancel";
            is_default = false;
        }
    }
  // }
}
