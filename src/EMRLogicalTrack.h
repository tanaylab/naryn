#ifndef EMRLOGICALTRACK_H_INCLUDED
#define EMRLOGICALTRACK_H_INCLUDED

#include <unordered_set>
#include <vector>
#include <cstdint>

#include "EMR.h"
#include "naryn.h"

class EMRLogicalTrack {
    public:
        string source;
        vector<int> values;

        EMRLogicalTrack() {}

        EMRLogicalTrack(const string& _source, const vector<int>& _values)
            : source(_source), values(_values) {}

        EMRLogicalTrack(const string& _source)
            : source(_source) { }                

        uint64_t num_values() const { return values.size(); }

        bool has_values() const { return !values.empty(); }

        // The values as they are in the records of the source, which are floats. A large value is rounded there.
        unordered_set<double> record_values() const {
            unordered_set<double> res;
            for (int value : values)
                res.insert((float)value);
            return res;
        }

        const char* get_source() const {
            return source.c_str();
        }

        bool serialize(const char* filename);

        // Returns false if the file does not exist. The source of ltrack is empty if the format of
        // the file is invalid.
        static bool unserialize(const char* filename, EMRLogicalTrack &ltrack);

        SEXP vtrack() const;
};

#endif 